package io.micronaut.maven;

import io.micronaut.maven.dev.DevManifest;
import io.micronaut.maven.services.CompilerService;
import io.micronaut.maven.services.ExecutorService;
import org.apache.maven.artifact.handler.DefaultArtifactHandler;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.model.DependencyManagement;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.project.MavenProject;
import org.apache.maven.toolchain.ToolchainManager;
import org.codehaus.plexus.component.configurator.ComponentConfigurator;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.RepositorySystemSession;
import org.eclipse.aether.artifact.Artifact;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.graph.Dependency;
import org.eclipse.aether.util.artifact.JavaScopes;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.File;
import java.io.Reader;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The manifest {@code mn:test} writes for an application whose tests depend on the test-jar of a reactor project.
 */
class TestMojoManifestTest {

    @TempDir
    Path directory;

    private MavenSession mavenSession;
    private CompilerService compilerService;
    private MavenProject app;
    private MavenProject library;
    private TestMojo mojo;

    @BeforeEach
    void setUp() throws Exception {
        mavenSession = mock(MavenSession.class);
        MavenSession runnableSession = mock(MavenSession.class);
        when(mavenSession.clone()).thenReturn(runnableSession);
        when(mavenSession.getUserProperties()).thenReturn(new Properties());
        when(mavenSession.getRepositorySession()).thenReturn(mock(RepositorySystemSession.class));
        when(runnableSession.getSystemProperties()).thenReturn(new Properties());
        when(runnableSession.getUserProperties()).thenReturn(new Properties());
        compilerService = mock(CompilerService.class);
        app = project("app", true);
        library = project("library", false);
        when(runnableSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app, library));
        when(mavenSession.getProjects()).thenReturn(List.of(app, library));
        mojo = new TestMojo(mavenSession, mock(ToolchainManager.class), compilerService, mock(ExecutorService.class),
            mock(RepositorySystem.class), mock(ComponentConfigurator.class));
        set(DevMojo.class, "mojoExecution", mock(MojoExecution.class));
        set(DevMojo.class, "strategy", "auto");
        set(DevMojo.class, "compile", "embedded");
        set(DevMojo.class, "incremental", true);
        set(DevMojo.class, "liveReload", true);
        set(DevMojo.class, "liveReloadPort", 35729);
        set(DevMojo.class, "liveReloadInjectScript", true);
        set(TestMojo.class, "runner", "junit-platform");
        set(TestMojo.class, "selection", "affected");
        set(TestMojo.class, "initialRun", true);
        set(TestMojo.class, "reportPath", "/tests/");
    }

    @Test
    void theTestsOfTheApplicationAndOfTheTestJarItDependsOnAreCompiledAndReloaded() throws Exception {
        Path appTests = Files.createDirectories(directory.resolve("app/src/test/java"));
        Path appGroovyTests = Files.createDirectories(directory.resolve("app/src/test/groovy"));
        app.addTestCompileSourceRoot(appTests.toString());
        // the library's tests are all generated under its build directory
        Path libraryTests = Files.createDirectories(directory.resolve("library/target/generated-test-sources/stubs"));
        library.addTestCompileSourceRoot(libraryTests.toString());
        app.setArtifacts(new LinkedHashSet<>(Set.of(
            artifact("library", "jar", null),
            artifact("library", "test-jar", "tests"))));
        File engine = Files.createFile(directory.resolve("junit-platform-engine.jar")).toFile();
        File other = Files.createFile(directory.resolve("other.jar")).toFile();
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME, JavaScopes.TEST)).thenReturn(List.of(
            dependency(new DefaultArtifact("example", "library", "", "jar", "1.0"), directory.resolve("library.jar").toFile()),
            dependency(new DefaultArtifact("example", "library", "tests", "jar", "1.0"), directory.resolve("library-tests.jar").toFile()),
            dependency(new DefaultArtifact("org.junit.platform", "junit-platform-engine", "", "jar", "1.12.0"), engine),
            dependency(new DefaultArtifact("example", "other", "", "jar", "1.0"), other)));
        set(DevMojo.class, "manifestOnly", true);
        set(TestMojo.class, "filter", "OnlyThis, ,AndThat");
        set(TestMojo.class, "test", "AndThat,!SlowTest,Other#adds");
        set(TestMojo.class, "reportsDirectory", "custom-reports");
        set(TestMojo.class, "configurationParameters", Map.of("junit.jupiter.execution.parallel.enabled", "true"));

        mojo.execute();

        Path manifestDirectory = directory.resolve("app/target/micronaut-dev/test");
        Properties manifest = new Properties();
        try (Reader reader = Files.newBufferedReader(manifestDirectory.resolve(DevManifest.FILE_NAME))) {
            manifest.load(reader);
        }
        assertEquals("test", manifest.getProperty("micronaut.dev.mode"));
        assertEquals(String.join(File.pathSeparator, appTests.toString(), libraryTests.toString()), manifest.getProperty("micronaut.dev.test.sources.java"));
        assertEquals(appGroovyTests.toString(), manifest.getProperty("micronaut.dev.test.sources.groovy"));
        assertEquals(app.getBuild().getTestOutputDirectory(), manifest.getProperty("micronaut.dev.test.compile.groovy.output"));
        List<String> reloadable = List.of(manifest.getProperty("micronaut.dev.reloadable").split(File.pathSeparator));
        assertEquals(app.getBuild().getTestOutputDirectory(), reloadable.get(0));
        assertEquals(library.getBuild().getTestOutputDirectory(), reloadable.get(reloadable.size() - 1));
        assertEquals("OnlyThis,AndThat,Other.adds", manifest.getProperty("micronaut.dev.test.filter"));
        assertEquals(directory.resolve("app/custom-reports").toString(), manifest.getProperty("micronaut.dev.test.reports"));
        assertEquals(directory.resolve("app/target/micronaut-dev/test-report").toString(), manifest.getProperty("micronaut.dev.test.html-report"));
        assertEquals("true", manifest.getProperty("micronaut.dev.test.parameters.junit.jupiter.execution.parallel.enabled"));
        // the reactor projects' outputs stand for their artifacts, the test-jar's included
        assertEquals(List.of(app.getBuild().getOutputDirectory(), library.getBuild().getOutputDirectory(), library.getBuild().getTestOutputDirectory(),
                engine.getPath(), other.getPath()),
            Files.readAllLines(manifestDirectory.resolve("test-compile.argfile")));
        assertEquals(List.of(), Files.readAllLines(manifestDirectory.resolve("test-processors.argfile")));

        // the library's test sources are watched with its main ones, those generated under its build directory aside,
        // and those of a project the tests do not use are not
        assertTrue(mojo.watchedRoots(library).contains(directory.resolve("library/src/test/groovy").toString()));
        assertFalse(mojo.watchedRoots(library).contains(libraryTests.toString()));
        MavenProject unrelated = project("unrelated", false);
        unrelated.addTestCompileSourceRoot(directory.resolve("unrelated/src/test/java").toString());
        assertFalse(mojo.watchedRoots(unrelated).contains(directory.resolve("unrelated/src/test/java").toString()));
        assertEquals("The tests did not pass (status 1): see the reports in " + directory.resolve("app/custom-reports"), mojo.exitFailure(1));
    }

    @Test
    void theLauncherOfTheJUnitPlatformIsAddedAtTheVersionOfItsEngineAsManagedOrNotAtAll() throws Exception {
        set(DevMojo.class, "runnableProject", app);
        set(TestMojo.class, "htmlReport", true);
        set(DevMojo.class, "runtimeDependencies", List.of(
            dependency(new DefaultArtifact("org.junit.platform", "junit-platform-engine", "", "jar", "1.12.0"), null)));
        assertEquals("1.12.0", launcher().getVersion());
        assertTrue(mojo.launcherArtifacts().stream().anyMatch(artifact -> "micronaut-dev-test-report".equals(artifact.getArtifactId())));

        set(DevMojo.class, "runtimeDependencies", List.of());
        app.getModel().setDependencyManagement(new DependencyManagement());
        org.apache.maven.model.Dependency managed = new org.apache.maven.model.Dependency();
        managed.setGroupId("org.junit.platform");
        managed.setArtifactId("junit-platform-launcher");
        managed.setVersion("1.12.1");
        app.getDependencyManagement().addDependency(managed);
        // the dependency management names the version
        assertEquals("", launcher().getVersion());

        set(DevMojo.class, "runtimeDependencies", List.of(
            dependency(new DefaultArtifact("org.junit.platform", "junit-platform-launcher", "", "jar", "1.12.0"), null)));
        assertTrue(mojo.launcherArtifacts().stream().noneMatch(artifact -> "junit-platform-launcher".equals(artifact.getArtifactId())));
    }

    @Test
    void aTestJarOfAReactorProjectWithItsOwnClassifierLeavesTheRuntimeClasspath() throws Exception {
        set(DevMojo.class, "runnableProject", app);
        // the library's test-jar, published with a classifier of its own
        app.setArtifacts(new LinkedHashSet<>(Set.of(
            artifact("library", "jar", null),
            artifact("library", "test-jar", "fixtures"))));
        File fixtures = Files.createFile(directory.resolve("library-fixtures.jar")).toFile();
        File sources = Files.createFile(directory.resolve("library-sources.jar")).toFile();
        File other = Files.createFile(directory.resolve("other.jar")).toFile();
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME, JavaScopes.TEST)).thenReturn(List.of(
            dependency(new DefaultArtifact("example", "library", "fixtures", "jar", "1.0"), fixtures),
            dependency(new DefaultArtifact("example", "library", "sources", "jar", "1.0"), sources),
            dependency(new DefaultArtifact("example", "other", "", "jar", "1.0"), other)));

        // its test output stands for it; another classified JAR of the library stays
        assertEquals(List.of(sources, other), DevMojo.files(mojo.runtimeDependencies()));
    }

    private Artifact launcher() {
        return mojo.launcherArtifacts().stream()
            .filter(artifact -> "junit-platform-launcher".equals(artifact.getArtifactId()))
            .findFirst()
            .orElseThrow();
    }

    private MavenProject project(String artifactId, boolean withPlugin) throws Exception {
        Path basedir = Files.createDirectories(directory.resolve(artifactId));
        MavenProject project = new MavenProject();
        project.setGroupId("example");
        project.setArtifactId(artifactId);
        project.setVersion("1.0");
        project.setFile(basedir.resolve("pom.xml").toFile());
        project.getBuild().setDirectory(basedir.resolve("target").toString());
        project.getBuild().setOutputDirectory(basedir.resolve("target/classes").toString());
        project.getBuild().setTestOutputDirectory(basedir.resolve("target/test-classes").toString());
        if (withPlugin) {
            Plugin plugin = new Plugin();
            plugin.setGroupId("io.micronaut.maven");
            plugin.setArtifactId("micronaut-maven-plugin");
            project.getBuild().addPlugin(plugin);
        }
        return project;
    }

    private static org.apache.maven.artifact.Artifact artifact(String artifactId, String type, String classifier) {
        return new org.apache.maven.artifact.DefaultArtifact("example", artifactId, "1.0", JavaScopes.TEST, type, classifier, new DefaultArtifactHandler(type));
    }

    private static Dependency dependency(Artifact artifact, File file) {
        return new Dependency(file == null ? artifact : artifact.setFile(file), JavaScopes.TEST);
    }

    private void set(Class<?> type, String name, Object value) throws Exception {
        Field field = type.getDeclaredField(name);
        field.setAccessible(true);
        field.set(mojo, value);
    }
}
