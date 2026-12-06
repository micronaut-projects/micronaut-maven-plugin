package io.micronaut.maven.dev;

import org.apache.maven.execution.DefaultMavenExecutionRequest;
import org.apache.maven.execution.ExecutionEvent;
import org.apache.maven.execution.ExecutionListener;
import org.apache.maven.execution.MavenExecutionRequest;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.descriptor.MojoDescriptor;
import org.apache.maven.plugin.descriptor.PluginDescriptor;
import org.apache.maven.project.MavenProject;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.lang.reflect.Method;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ForkedCompilationLockTest {

    @TempDir
    Path directory;

    @Test
    void theGoalsOfDevelopmentAndTestModeAreRecognised() {
        assertTrue(ForkedCompilationLock.isDevelopmentGoal("mn:dev"));
        assertTrue(ForkedCompilationLock.isDevelopmentGoal("mn:test"));
        assertTrue(ForkedCompilationLock.isDevelopmentGoal("io.micronaut.maven:micronaut-maven-plugin:5.1.0:test"));
        assertTrue(ForkedCompilationLock.isDevelopmentGoal("mn:dev@local"));
        assertTrue(ForkedCompilationLock.isDevelopmentGoal("io.micronaut.maven:micronaut-maven-plugin:test@continuous"));
        assertFalse(ForkedCompilationLock.isDevelopmentGoal("mn:run@local"));
        // the phase, not the goal
        assertFalse(ForkedCompilationLock.isDevelopmentGoal("test"));
        assertFalse(ForkedCompilationLock.isDevelopmentGoal("compile"));
        assertFalse(ForkedCompilationLock.isDevelopmentGoal("mn:run"));
    }

    @Test
    void theListenerIsWrappedOnlyForADevelopmentGoal() {
        ExecutionListener original = mock(ExecutionListener.class);
        MavenSession build = session(List.of("clean", "test"), original, List.of());
        new ForkedCompilationLock().afterProjectsRead(build);
        assertSame(original, build.getRequest().getExecutionListener());

        MavenSession dev = session(List.of("mn:dev"), original, List.of());
        new ForkedCompilationLock().afterProjectsRead(dev);
        assertInstanceOf(ForkedCompilationLock.Listener.class, dev.getRequest().getExecutionListener());
        // once
        ExecutionListener wrapped = dev.getRequest().getExecutionListener();
        new ForkedCompilationLock().afterProjectsRead(dev);
        assertSame(wrapped, dev.getRequest().getExecutionListener());
    }

    @Test
    void theDefaultGoalOfTheProjectTheBuildStartedFromCountsWhenTheCommandLineNamesNone() {
        ExecutionListener original = mock(ExecutionListener.class);
        MavenProject app = project("app", true);
        app.getBuild().setDefaultGoal("clean mn:dev");
        MavenSession session = session(List.of(), original, List.of(app));
        when(session.getTopLevelProject()).thenReturn(app);

        new ForkedCompilationLock().afterProjectsRead(session);

        assertInstanceOf(ForkedCompilationLock.Listener.class, session.getRequest().getExecutionListener());

        app.getBuild().setDefaultGoal("install");
        MavenSession install = session(List.of(), original, List.of(app));
        when(install.getTopLevelProject()).thenReturn(app);
        new ForkedCompilationLock().afterProjectsRead(install);
        assertSame(original, install.getRequest().getExecutionListener());
    }

    @Test
    void aBoundGoalWhoseForkStartsWithinTheCommandLinesFailsBeforeTakingTheLock() throws Exception {
        MavenProject app = project("app", true);
        ExecutionListener original = mock(ExecutionListener.class);
        MavenSession session = session(List.of("mn:dev"), original, List.of(app));
        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(original);
        MojoExecution dev = execution("io.micronaut.maven", "micronaut-maven-plugin", "dev");
        listener.forkStarted(event(session, dev));
        // mn:test bound to compile, which the fork of mn:dev runs
        MojoExecution bound = execution("io.micronaut.maven", "micronaut-maven-plugin", "test");
        bound.setLifecyclePhase("compile");
        ExecutionEvent boundEvent = event(session, bound);

        IllegalStateException failure = assertThrows(IllegalStateException.class, () -> listener.forkStarted(boundEvent));

        assertEquals("mn:test cannot be bound to a lifecycle phase, as it is here to compile: remove the execution and run it from the command line, mvn mn:test", failure.getMessage());
        verify(original, never()).forkStarted(boundEvent);
        listener.forkSucceeded(event(session, dev));
        // nothing left held
        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("app/target/classes.micronaut-dev.lock"), directory.resolve("app/target/test-classes.micronaut-dev.lock")));
    }

    @Test
    void theForkOfTheTestGoalHoldsTheLocksOfTheApplicationsProjectUntilItEnds() throws Exception {
        MavenProject app = project("app", true);
        MavenProject library = project("library", false);
        ExecutionListener original = mock(ExecutionListener.class);
        MavenSession session = session(List.of("mn:test"), original, List.of(library, app));
        MojoExecution execution = execution("io.micronaut.maven", "micronaut-maven-plugin", "test");

        // the fork compiles every project of the build, the library the application reloads included
        assertEquals(Set.of(directory.resolve("app/target/classes.micronaut-dev.lock"), directory.resolve("app/target/test-classes.micronaut-dev.lock"),
                directory.resolve("library/target/classes.micronaut-dev.lock"), directory.resolve("library/target/test-classes.micronaut-dev.lock")),
            ForkedCompilationLock.lockFiles(session, execution));

        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(original);
        ExecutionEvent event = event(session, execution);
        listener.forkStarted(event);
        verify(original).forkStarted(event);

        Path lockFile = directory.resolve("app/target/classes.micronaut-dev.lock");
        CountDownLatch waiting = new CountDownLatch(1);
        CountDownLatch locked = new CountDownLatch(1);
        Thread launcher = new Thread(() -> {
            try (OutputLock.Hold hold = OutputLock.lock(List.of(lockFile), message -> waiting.countDown())) {
                locked.countDown();
            }
        });
        launcher.start();
        assertTrue(waiting.await(30, TimeUnit.SECONDS));
        assertEquals(1, locked.getCount());

        listener.forkSucceeded(event);
        verify(original).forkSucceeded(event);
        assertTrue(locked.await(5, TimeUnit.SECONDS));
        launcher.join(5000);
    }

    @Test
    void anotherPluginsForkLocksNothing() {
        MavenProject app = project("app", true);
        MavenSession session = session(List.of("mn:dev"), null, List.of(app));
        MojoExecution execution = execution("org.apache.maven.plugins", "maven-javadoc-plugin", "test");
        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(null);

        listener.forkStarted(event(session, execution));

        // not held: taken at once
        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("app/target/classes.micronaut-dev.lock")));
        listener.sessionEnded(event(session, execution));
    }

    @Test
    void theEndOfTheSessionReleasesAForkThatNeverEnded() {
        MavenProject app = project("app", true);
        MavenSession session = session(List.of("mn:dev"), null, List.of(app));
        MojoExecution execution = execution("io.micronaut.maven", "micronaut-maven-plugin", "dev");
        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(null);

        listener.forkStarted(event(session, execution));
        listener.sessionEnded(event(session, null));

        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("app/target/classes.micronaut-dev.lock")));
    }

    @Test
    void noGoalAndNoDefaultGoalMeanNoDevelopmentGoal() {
        MavenSession none = session(null, null, List.of());
        assertEquals(List.of(), ForkedCompilationLock.goals(none));

        MavenProject app = project("app", true);
        app.getBuild().setDefaultGoal("  ");
        MavenSession blank = session(List.of(), null, List.of(app));
        when(blank.getTopLevelProject()).thenReturn(app);
        assertEquals(List.of(), ForkedCompilationLock.goals(blank));

        assertFalse(ForkedCompilationLock.isDevelopmentExecution(null));
        assertFalse(ForkedCompilationLock.isDevelopmentExecution(execution("io.micronaut.maven", "micronaut-maven-plugin", "run")));
    }

    @Test
    void aForkStartedAgainReplacesItsHoldAndABuildOfNoProjectLocksNothing() {
        MavenProject app = project("app", true);
        MavenProject library = project("library", false);
        MojoExecution execution = execution("io.micronaut.maven", "micronaut-maven-plugin", "dev");
        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(null);

        listener.forkStarted(event(session(List.of("mn:dev"), null, List.of(app)), execution));
        listener.forkStarted(event(session(List.of("mn:dev"), null, List.of(library)), execution));
        // the first hold is released once the second is taken
        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("app/target/classes.micronaut-dev.lock")));
        MavenSession session = session(List.of("mn:dev"), null, List.of(library));
        listener.mojoStarted(event(session, null));
        listener.mojoFailed(event(session, execution));
        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("library/target/classes.micronaut-dev.lock")));

        MavenSession empty = session(List.of("mn:dev"), null, List.of());
        listener.forkStarted(event(empty, execution));
        listener.forkFailed(event(empty, execution));
        assertDoesNotThrow(() -> takeAtOnce(directory.resolve("app/target/classes.micronaut-dev.lock")));
    }

    @Test
    void everyEventReachesTheListenerOfTheBuild() throws Exception {
        MavenSession session = session(List.of("mn:dev"), null, List.of());
        ExecutionEvent event = event(session, execution("org.apache.maven.plugins", "maven-compiler-plugin", "compile"));
        ExecutionListener original = mock(ExecutionListener.class);
        ForkedCompilationLock.Listener listener = new ForkedCompilationLock.Listener(original);
        ForkedCompilationLock.Listener alone = new ForkedCompilationLock.Listener(null);

        for (Method method : ExecutionListener.class.getMethods()) {
            method.invoke(listener, event);
            method.invoke(alone, event);
            method.invoke(verify(original, times(1)), event);
        }
    }

    private static void takeAtOnce(Path... files) {
        OutputLock.lock(List.of(files), message -> {
            throw new AssertionError("waited");
        }).close();
    }

    private MavenProject project(String artifactId, boolean withPlugin) {
        MavenProject project = new MavenProject();
        project.setGroupId("example");
        project.setArtifactId(artifactId);
        project.getBuild().setDirectory(directory.resolve(artifactId + "/target").toString());
        project.getBuild().setOutputDirectory(directory.resolve(artifactId + "/target/classes").toString());
        project.getBuild().setTestOutputDirectory(directory.resolve(artifactId + "/target/test-classes").toString());
        if (withPlugin) {
            Plugin plugin = new Plugin();
            plugin.setGroupId("io.micronaut.maven");
            plugin.setArtifactId("micronaut-maven-plugin");
            project.getBuild().addPlugin(plugin);
        }
        return project;
    }

    private static MavenSession session(List<String> goals, ExecutionListener listener, List<MavenProject> projects) {
        MavenExecutionRequest request = new DefaultMavenExecutionRequest();
        request.setGoals(goals);
        request.setExecutionListener(listener);
        MavenSession session = mock(MavenSession.class);
        when(session.getRequest()).thenReturn(request);
        when(session.getGoals()).thenReturn(goals);
        when(session.getProjects()).thenReturn(projects);
        return session;
    }

    private static MojoExecution execution(String groupId, String artifactId, String goal) {
        PluginDescriptor plugin = new PluginDescriptor();
        plugin.setGroupId(groupId);
        plugin.setArtifactId(artifactId);
        MojoDescriptor descriptor = new MojoDescriptor();
        descriptor.setPluginDescriptor(plugin);
        descriptor.setGoal(goal);
        return new MojoExecution(descriptor);
    }

    private static ExecutionEvent event(MavenSession session, MojoExecution execution) {
        ExecutionEvent event = mock(ExecutionEvent.class);
        when(event.getSession()).thenReturn(session);
        when(event.getMojoExecution()).thenReturn(execution);
        return event;
    }
}
