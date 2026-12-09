package io.micronaut.maven.dev;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Semaphore;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class BuildToolWatcherTest {

    private static final long QUIET_PERIOD_MILLIS = 200;
    private static final long TIMEOUT_NANOS = TimeUnit.SECONDS.toNanos(30);

    @TempDir
    Path sources;

    @Test
    void closingTheWatcherStopsTheWatchAndCancelsAPendingCompilation() throws Exception {
        Semaphore compilations = new Semaphore(0);
        BuildToolWatcher watcher = BuildToolWatcher.start(List.of(sources), QUIET_PERIOD_MILLIS, compilations::release);
        try {
            // the watch is live: a change compiles once the burst is quiet
            long deadline = System.nanoTime() + TIMEOUT_NANOS;
            boolean compiled = false;
            while (!compiled && System.nanoTime() < deadline) {
                touch("Change.java");
                compiled = compilations.tryAcquire(QUIET_PERIOD_MILLIS * 3, TimeUnit.MILLISECONDS);
            }
            assertTrue(compiled, "a change compiles");
        } finally {
            watcher.close();
        }
        assertTrue(watcher.isClosed());
        assertTrue(watcher.isStopped(), "the watch and the compilation threads stop with the goal");

        compilations.drainPermits();
        touch("AfterTheGoal.java");
        assertFalse(compilations.tryAcquire(QUIET_PERIOD_MILLIS * 10, TimeUnit.MILLISECONDS), "a change after the goal finished compiles nothing");
    }

    @Test
    void aCompilationPendingWhenTheGoalFinishesDoesNotRun() throws Exception {
        Semaphore compilations = new Semaphore(0);
        // a quiet period long enough that the compilation is still pending when the watcher closes
        BuildToolWatcher watcher = BuildToolWatcher.start(List.of(sources), TimeUnit.SECONDS.toMillis(2), compilations::release);
        try {
            // the watch is live, and the compilation pending, once a change was observed: well within the quiet period
            long deadline = System.nanoTime() + TIMEOUT_NANOS;
            boolean observed = false;
            while (!observed && System.nanoTime() < deadline) {
                touch("Pending.java");
                observed = watcher.awaitChange(QUIET_PERIOD_MILLIS * 3);
            }
            assertTrue(observed, "the change is observed");
        } finally {
            watcher.close();
        }
        assertTrue(watcher.isStopped());
        assertFalse(compilations.tryAcquire(3, TimeUnit.SECONDS), "the pending compilation is cancelled");
    }

    @Test
    void anInterruptOfTheClosingThreadWaitsForTheRunningCompilationAndIsRestored() throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        AtomicBoolean finished = new AtomicBoolean();
        BuildToolWatcher watcher = BuildToolWatcher.start(List.of(sources), QUIET_PERIOD_MILLIS, () -> {
            started.countDown();
            try {
                release.await();
            } catch (InterruptedException _) {
                Thread.currentThread().interrupt();
            }
            finished.set(true);
        });
        long deadline = System.nanoTime() + TIMEOUT_NANOS;
        while (started.getCount() > 0 && System.nanoTime() < deadline) {
            touch("Running.java");
            started.await(QUIET_PERIOD_MILLIS * 3, TimeUnit.MILLISECONDS);
        }
        assertTrue(started.getCount() == 0, "a compilation runs");

        AtomicBoolean finishedWhenClosed = new AtomicBoolean();
        AtomicBoolean interruptRestored = new AtomicBoolean();
        Thread closing = new Thread(() -> {
            watcher.close();
            finishedWhenClosed.set(finished.get());
            interruptRestored.set(Thread.currentThread().isInterrupted());
        });
        closing.start();
        // the closing thread waits for the compilation, and an interrupt does not end that wait
        Thread.sleep(QUIET_PERIOD_MILLIS);
        closing.interrupt();
        Thread.sleep(QUIET_PERIOD_MILLIS);
        assertTrue(closing.isAlive(), "close() still waits for the running compilation");
        release.countDown();
        closing.join(TimeUnit.NANOSECONDS.toMillis(TIMEOUT_NANOS));

        assertFalse(closing.isAlive());
        assertTrue(finishedWhenClosed.get(), "close() returned after the compilation finished");
        assertTrue(interruptRestored.get(), "the interrupt is restored once the work stopped");
        assertTrue(watcher.isStopped());
    }

    @Test
    void closingTwiceIsANoOp() throws Exception {
        BuildToolWatcher watcher = BuildToolWatcher.start(List.of(sources), QUIET_PERIOD_MILLIS, () -> { });
        watcher.close();
        watcher.close();
        assertTrue(watcher.isClosed());
        assertTrue(watcher.isStopped());
        assertFalse(watcher.awaitChange(0), "no change was observed");
    }

    private void touch(String name) {
        try {
            Files.writeString(sources.resolve(name), "class " + name.replace(".java", "") + " { long at = " + System.nanoTime() + "L; }");
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }
}
