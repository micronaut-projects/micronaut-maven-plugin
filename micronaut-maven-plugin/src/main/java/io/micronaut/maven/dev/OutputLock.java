/*
 * Copyright 2017-2026 original authors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package io.micronaut.maven.dev;

import org.apache.maven.project.MavenProject;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.channels.FileChannel;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Semaphore;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Consumer;

/**
 * The lock of a project's class outputs that Micronaut Core's development launcher takes, {@code io.micronaut.dev.compile.OutputLock}:
 * {@code mn:dev} and {@code mn:test} run at once on one project both write {@code target/classes}, and the launcher
 * of each compiles, and reads the outputs, holding a {@link FileChannel#lock() file lock} on
 * {@code target/classes.micronaut-dev.lock}, the first of the application's class outputs with
 * {@value #SUFFIX} appended. A compilation Maven runs for either goal, the lifecycle forked before the launch and each
 * build-tool mode compilation, takes the same lock, so that neither process sees the other's compilation half done.
 *
 * <p>Within this JVM the lock is a semaphore per file, since the JVM holds a file lock for the process: two holds in
 * one Maven host, such as mvnd, wait for each other instead of failing.</p>
 *
 * @author graemerocher
 * @since 5.2.0
 */
public final class OutputLock {

    /**
     * The suffix of the lock file beside a class output, as the launcher names it.
     */
    public static final String SUFFIX = ".micronaut-dev.lock";

    private static final Map<Path, Semaphore> PERMITS = new ConcurrentHashMap<>();

    private OutputLock() {
    }

    /**
     * The lock files a compilation of a project takes: that of the application's output, {@code target/classes},
     * which the launcher locks whenever it compiles the application, and, when the tests are compiled too, that of
     * {@code target/test-classes}, which the launcher of {@code mn:test} locks when it compiles no application
     * source.
     *
     * @param project the project
     * @param tests whether the compilation writes the test output too
     * @return the lock files
     */
    public static List<Path> files(MavenProject project, boolean tests) {
        List<Path> files = new ArrayList<>();
        files.add(file(Path.of(project.getBuild().getOutputDirectory())));
        if (tests) {
            files.add(file(Path.of(project.getBuild().getTestOutputDirectory())));
        }
        return files;
    }

    /**
     * The lock file of a class output, as the launcher resolves it.
     *
     * @param output the class output
     * @return the file beside it
     */
    public static Path file(Path output) {
        Path normalized = output.toAbsolutePath().normalize();
        Path name = normalized.getFileName();
        return normalized.resolveSibling((name == null ? "" : name.toString()) + SUFFIX);
    }

    /**
     * Takes the locks, in the order of their paths so that two processes taking several do not deadlock, waiting for
     * another process or thread that holds one.
     *
     * @param files the lock files, created when missing
     * @param waiting told once when another holder makes the call wait
     * @return the hold, to close
     * @throws UncheckedIOException if a lock file cannot be locked
     */
    public static Hold lock(Collection<Path> files, Consumer<String> waiting) {
        TreeSet<Path> ordered = new TreeSet<>();
        for (Path file : files) {
            ordered.add(file.toAbsolutePath().normalize());
        }
        AtomicBoolean told = new AtomicBoolean();
        Consumer<Path> waitingFor = file -> {
            if (told.compareAndSet(false, true)) {
                waiting.accept("Another development process of the project is writing its class output: waiting for it (" + file + ")");
            }
        };
        List<Held> held = new ArrayList<>(ordered.size());
        try {
            for (Path file : ordered) {
                held.add(lockFile(file, waitingFor));
            }
        } catch (IOException | RuntimeException e) {
            release(held);
            if (e instanceof IOException io) {
                throw new UncheckedIOException("Cannot lock " + ordered, io);
            }
            throw (RuntimeException) e;
        }
        AtomicBoolean closed = new AtomicBoolean();
        return () -> {
            if (closed.compareAndSet(false, true)) {
                release(held);
            }
        };
    }

    private static Held lockFile(Path file, Consumer<Path> waiting) throws IOException {
        Semaphore permit = PERMITS.computeIfAbsent(file, path -> new Semaphore(1));
        if (!permit.tryAcquire()) {
            waiting.accept(file);
            try {
                permit.acquire();
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                throw new IOException("Interrupted waiting for " + file, e);
            }
        }
        try {
            return new Held(lockCurrentFile(file, waiting), permit);
        } catch (IOException | RuntimeException e) {
            permit.release();
            throw e;
        }
    }

    /**
     * Locks the file the path names, as the launcher does: a build's clean deletes the lock file beside the output and
     * another process creates it again, and the lock of the deleted file excludes nobody, so once the lock is taken the
     * path must still name the locked file, or the file it names now is locked instead.
     */
    private static FileChannel lockCurrentFile(Path file, Consumer<Path> waiting) throws IOException {
        return lockCurrentFile(file, waiting, path -> FileChannel.open(path, StandardOpenOption.CREATE, StandardOpenOption.WRITE));
    }

    static FileChannel lockCurrentFile(Path file, Consumer<Path> waiting, Opener opener) throws IOException {
        Path parent = file.getParent();
        while (true) {
            if (parent != null) {
                Files.createDirectories(parent);
            }
            BasicFileAttributes before = attributes(file);
            FileChannel channel = open(file, opener);
            // null when its directory was deleted while it was opened
            if (channel != null) {
                boolean locked;
                try {
                    locked = lockIfCurrent(file, channel, before, waiting);
                } catch (IOException | RuntimeException e) {
                    channel.close();
                    throw e;
                }
                if (locked) {
                    return channel;
                }
                channel.close();
            }
        }
    }

    private static FileChannel open(Path file, Opener opener) throws IOException {
        try {
            return opener.open(file);
        } catch (NoSuchFileException e) {
            return null;
        }
    }

    /**
     * Locks the channel when it holds the file the path names, before and after the lock is taken.
     */
    private static boolean lockIfCurrent(Path file, FileChannel channel, BasicFileAttributes before, Consumer<Path> waiting) throws IOException {
        BasicFileAttributes opened = attributes(file);
        // a file this call created has no earlier identity to compare, so another pass opens it knowing one: it may
        // already have been replaced, and then the channel holds a deleted file
        if (opened == null || before == null || !sameFile(before, opened)) {
            return false;
        }
        if (channel.tryLock() == null) {
            waiting.accept(file);
            channel.lock();
        }
        BasicFileAttributes current = attributes(file);
        return current != null && sameFile(opened, current);
    }

    private static BasicFileAttributes attributes(Path file) throws IOException {
        try {
            return Files.readAttributes(file, BasicFileAttributes.class);
        } catch (NoSuchFileException e) {
            return null;
        }
    }

    private static boolean sameFile(BasicFileAttributes first, BasicFileAttributes second) {
        Object key = first.fileKey();
        if (key != null) {
            return key.equals(second.fileKey());
        }
        // no file key, as on Windows: a file created again at the path has a later creation time
        return first.creationTime().equals(second.creationTime());
    }

    private static void release(List<Held> held) {
        // the reverse of the order taken
        for (int i = held.size() - 1; i >= 0; i--) {
            held.get(i).release();
        }
    }

    /**
     * What opens a lock file, creating it when missing.
     */
    @FunctionalInterface
    interface Opener {
        FileChannel open(Path file) throws IOException;
    }

    /**
     * A hold of the locks, released when closed, once.
     */
    @FunctionalInterface
    public interface Hold extends AutoCloseable {
        @Override
        void close();
    }

    private record Held(FileChannel channel, Semaphore permit) {
        void release() {
            try {
                // closing the channel releases its lock
                channel.close();
            } catch (IOException e) {
                // the process exiting releases it
            } finally {
                permit.release();
            }
        }
    }
}
