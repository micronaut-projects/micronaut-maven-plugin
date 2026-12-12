package io.micronaut.maven;

import io.micronaut.maven.dev.BuildToolWatcher;
import io.micronaut.maven.dev.DevManifest;
import io.micronaut.maven.services.CompilerService;
import io.micronaut.maven.services.DependencyResolutionService;
import io.micronaut.maven.services.ExecutorService;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.execution.ProjectDependencyGraph;
import org.apache.maven.model.DependencyManagement;
import org.apache.maven.model.Plugin;
import org.apache.maven.model.PluginExecution;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.descriptor.MojoDescriptor;
import org.apache.maven.plugin.descriptor.PluginDescriptor;
import org.apache.maven.project.MavenProject;
import org.apache.maven.shared.invoker.InvocationResult;
import org.apache.maven.toolchain.ToolchainManager;
import org.codehaus.plexus.classworlds.ClassWorld;
import org.codehaus.plexus.component.configurator.BasicComponentConfigurator;
import org.codehaus.plexus.component.configurator.ComponentConfigurator;
import org.codehaus.plexus.configuration.PlexusConfiguration;
import org.codehaus.plexus.configuration.xml.XmlPlexusConfiguration;
import org.codehaus.plexus.util.xml.Xpp3Dom;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.RepositorySystemSession;
import org.eclipse.aether.artifact.Artifact;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.graph.Dependency;
import org.eclipse.aether.resolution.ArtifactRequest;
import org.eclipse.aether.resolution.ArtifactResult;
import org.eclipse.aether.resolution.DependencyRequest;
import org.eclipse.aether.resolution.DependencyResult;
import org.eclipse.aether.util.artifact.JavaScopes;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;

import java.io.File;
import java.io.Reader;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;

import static io.micronaut.maven.core.MojoUtils.THIS_PLUGIN;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class DevMojoTest {

    @TempDir
    Path directory;

    private MavenSession mavenSession;
    private MavenSession runnableSession;
    private CompilerService compilerService;
    private ExecutorService executorService;
    private RepositorySystem repositorySystem;
    private ComponentConfigurator configurator;
    private MojoExecution mojoExecution;
    private MavenProject app;
    private DevMojo mojo;

    @BeforeEach
    void setUp() throws Exception {
        mavenSession = mock(MavenSession.class);
        runnableSession = mock(MavenSession.class);
        when(mavenSession.clone()).thenReturn(runnableSession);
        when(mavenSession.getUserProperties()).thenReturn(new Properties());
        when(mavenSession.getRepositorySession()).thenReturn(mock(RepositorySystemSession.class));
        when(runnableSession.getSystemProperties()).thenReturn(new Properties());
        when(runnableSession.getUserProperties()).thenReturn(new Properties());
        ToolchainManager toolchainManager = mock(ToolchainManager.class);
        compilerService = mock(CompilerService.class);
        executorService = mock(ExecutorService.class);
        repositorySystem = mock(RepositorySystem.class);
        configurator = mock(ComponentConfigurator.class);
        mojoExecution = mock(MojoExecution.class);
        app = project(directory.resolve("app"), "app", true);
        when(runnableSession.getCurrentProject()).thenReturn(app);
        mojo = new DevMojo(mavenSession, toolchainManager, compilerService, executorService, repositorySystem, configurator);
        setField("mojoExecution", mojoExecution);
        setField("mainClass", "example.Application");
        setField("strategy", "auto");
        setField("compile", "embedded");
        setField("incremental", true);
        setField("liveReload", true);
        setField("liveReloadPort", 35729);
        setField("liveReloadInjectScript", true);
    }

    @Test
    void theManifestIsWrittenForTheRunnableProject() throws Exception {
        File runtimeJar = Files.createFile(directory.resolve("runtime.jar")).toFile();
        File compileJar = Files.createFile(directory.resolve("compile.jar")).toFile();
        when(mavenSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app));
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME)).thenReturn(List.of(dependency(runtimeJar), new Dependency(new DefaultArtifact("example:unresolved:1.0"), JavaScopes.RUNTIME)));
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE)).thenReturn(List.of(dependency(compileJar)));
        setField("manifestOnly", true);
        setField("retain", " example.Pool, ,example.Client ");

        mojo.execute();

        Path manifestDirectory = directory.resolve("app/target/micronaut-dev");
        Properties manifest = new Properties();
        try (Reader reader = Files.newBufferedReader(manifestDirectory.resolve(DevManifest.FILE_NAME))) {
            manifest.load(reader);
        }
        assertEquals("example.Application", manifest.getProperty("micronaut.dev.main-class"));
        assertEquals("example.Pool,example.Client", manifest.getProperty("micronaut.dev.retain"));
        assertEquals(List.of(runtimeJar.getAbsolutePath()), Files.readAllLines(manifestDirectory.resolve("runtime.argfile")));
        assertEquals(List.of(compileJar.getAbsolutePath()), Files.readAllLines(manifestDirectory.resolve("compile.argfile")));
        assertEquals(List.of(), Files.readAllLines(manifestDirectory.resolve("processors.argfile")));
        verifyNoInteractions(repositorySystem);
    }

    @Test
    void aMissingMainClassFailsTheGoal() throws Exception {
        when(mavenSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app));
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        setField("mainClass", null);

        MojoExecutionException failure = assertThrows(MojoExecutionException.class, mojo::execute);
        assertTrue(failure.getMessage().contains("No main class"));
    }

    @Test
    void anUnknownCompileModeFailsTheGoalBeforeAnythingStarts() throws Exception {
        when(mavenSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app));
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        setField("compile", "buildtool");

        MojoExecutionException failure = assertThrows(MojoExecutionException.class, mojo::execute);

        assertEquals("Unknown value 'buildtool' for mn.dev.compile: the valid values are embedded, build-tool", failure.getMessage());
        verifyNoInteractions(compilerService);
        assertFalse(Files.exists(directory.resolve("app/target/micronaut-dev")));
    }

    @Test
    void anUnknownStrategyFailsTheGoalBeforeAnythingStarts() throws Exception {
        when(mavenSession.getCurrentProject()).thenReturn(app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app));
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        setField("strategy", "resart");

        MojoExecutionException failure = assertThrows(MojoExecutionException.class, mojo::execute);

        assertEquals("Unknown value 'resart' for mn.dev.strategy: the valid values are restart, reload, auto", failure.getMessage());
        verifyNoInteractions(compilerService);
    }

    @Test
    void aSettingIsReadAsTheLauncherReadsIt() throws Exception {
        setField("compile", " BUILD_TOOL ");
        setField("strategy", "Reload");

        invoke("validateSettings");

        // the launcher reads the same mode from both spellings: without this, it waits for a trigger nothing touches
        assertTrue((boolean) invoke("isBuildToolMode"));
        assertEquals("build-tool", getField("compile"));
        assertEquals("reload", getField("strategy"));
    }

    @Test
    void theApplicationIsLaunchedAndItsFailureFailsTheGoal() throws Exception {
        MavenProject root = project(directory, "root", false);
        when(mavenSession.getCurrentProject()).thenReturn(root);
        when(mavenSession.getProjects()).thenReturn(List.of(root, app));
        when(mavenSession.getAllProjects()).thenReturn(List.of(root, app));
        reconfigurable();
        Files.createDirectories(directory.resolve("app/src/main/java"));
        app.addCompileSourceRoot(directory.resolve("app/src/main/java").toString());
        managed(app, "io.micronaut", "micronaut-dev", "5.3.0");
        managed(app, "io.micronaut", "micronaut-dev-livereload", "5.3.0");
        when(repositorySystem.resolveDependencies(any(), any())).thenAnswer(invocation -> resolve(invocation.getArgument(1)));
        Xpp3Dom configuration = new Xpp3Dom("configuration");
        configuration.addChild(value("strategy", "restart"));
        app.getPlugin(THIS_PLUGIN).setConfiguration(configuration);
        app.getProperties().setProperty("exec.mainClass", "example.Application");
        Properties userProperties = new Properties();
        userProperties.setProperty("mn.dev.compile", "build-tool");
        when(runnableSession.getUserProperties()).thenReturn(userProperties);

        // the launcher jars are empty files: the JVM cannot start the launcher, and exits with an error
        MojoExecutionException failure = assertThrows(MojoExecutionException.class, mojo::execute);

        assertTrue(failure.getMessage().contains("exited with status"), failure.getMessage());
        assertTrue(Files.isRegularFile(directory.resolve("app/target/micronaut-dev").resolve(DevManifest.FILE_NAME)));
        // the configuration of the selected application was applied
        assertEquals("restart", getField("strategy"));
        assertEquals("build-tool", getField("compile"));
    }

    @Test
    void theRunnableProjectIsTheOnlyOneDeclaringThePlugin() throws Exception {
        MavenProject root = project(directory, "root", false);
        MavenProject other = project(directory.resolve("other"), "other", true);
        when(mavenSession.getCurrentProject()).thenReturn(root);
        when(mavenSession.getProjects()).thenReturn(List.of(root, app));

        assertSame(app, invoke("findRunnableProject"));

        when(mavenSession.getProjects()).thenReturn(List.of(root, app, other));
        IllegalStateException failure = assertThrows(IllegalStateException.class, () -> invoke("findRunnableProject"));
        assertTrue(failure.getMessage().contains("[app, other]"));
    }

    @Test
    void theSelectedApplicationsConfigurationOfThisGoalIsApplied() throws Exception {
        Xpp3Dom pluginConfiguration = new Xpp3Dom("configuration");
        pluginConfiguration.addChild(value("strategy", "restart"));
        // a setting of mn:run only
        pluginConfiguration.addChild(value("watches", "src"));
        Xpp3Dom cliConfiguration = new Xpp3Dom("configuration");
        cliConfiguration.addChild(value("strategy", "reload"));
        cliConfiguration.addChild(value("livereloadPort", "4000"));
        Plugin plugin = app.getPlugin(THIS_PLUGIN);
        plugin.setConfiguration(pluginConfiguration);
        PluginExecution cli = new PluginExecution();
        cli.setId("default-cli");
        cli.setConfiguration(cliConfiguration);
        plugin.addExecution(cli);
        when(mojoExecution.getMojoDescriptor()).thenReturn(descriptor());
        app.getProperties().setProperty("exec.mainClass", "example.FromProperty");
        setField("runnableProject", app);

        invoke("applyRunnableProjectConfiguration");

        ArgumentCaptor<PlexusConfiguration> configuration = ArgumentCaptor.forClass(PlexusConfiguration.class);
        verify(configurator).configureComponent(eq(mojo), configuration.capture(), any(), any());
        PlexusConfiguration applied = configuration.getValue();
        assertEquals("reload", applied.getChild("strategy").getValue());
        assertEquals("4000", applied.getChild("livereloadPort").getValue(), "a parameter is matched by its alias too");
        assertNull(applied.getChild("watches", false));
        // the configuration names no main class: the goal's default, the application's exec.mainClass, applies
        assertEquals("${exec.mainClass}", applied.getChild("mainClass").getAttribute("default-value"));
    }

    @Test
    void anApplicationWithoutPluginConfigurationIsConfiguredWithTheGoalDefaults() throws Exception {
        when(mojoExecution.getMojoDescriptor()).thenReturn(descriptor());
        setField("runnableProject", app);

        invoke("applyRunnableProjectConfiguration");

        ArgumentCaptor<PlexusConfiguration> configuration = ArgumentCaptor.forClass(PlexusConfiguration.class);
        verify(configurator).configureComponent(eq(mojo), configuration.capture(), any(), any());
        // the defaults are evaluated against the selected application, so its exec.mainClass is the main class
        assertEquals("${exec.mainClass}", configuration.getValue().getChild("mainClass").getAttribute("default-value"));
        assertNull(configuration.getValue().getChild("strategy", false));
    }

    @Test
    void aSettingResolvedOnlyInTheReactorRootDoesNotRemain() throws Exception {
        reconfigurable();
        // as Maven configured the goal from the root, an aggregator the application does not inherit from
        setField("retain", "example.OnlyInTheRoot");
        setField("strategy", "restart");
        setField("mainClass", "example.FromTheRoot");
        app.getProperties().setProperty("exec.mainClass", "example.Application");
        setField("runnableProject", app);

        invoke("applyRunnableProjectConfiguration");

        assertNull(getField("retain"));
        assertEquals("auto", getField("strategy"), "the goal's default, which the root's value hid");
        assertEquals("example.Application", getField("mainClass"));
    }

    @Test
    void theApplicationsOwnValuesAndTheCommandLineApplyOverTheReset() throws Exception {
        reconfigurable();
        setField("retain", "example.OnlyInTheRoot");
        setField("incremental", false);
        app.getProperties().setProperty("mn.dev.retain", "example.FromTheApplication");
        Xpp3Dom configuration = new Xpp3Dom("configuration");
        configuration.addChild(value("strategy", "restart"));
        app.getPlugin(THIS_PLUGIN).setConfiguration(configuration);
        Properties userProperties = new Properties();
        userProperties.setProperty("mn.dev.compile", "build-tool");
        when(runnableSession.getUserProperties()).thenReturn(userProperties);
        setField("runnableProject", app);

        invoke("applyRunnableProjectConfiguration");

        assertEquals("example.FromTheApplication", getField("retain"));
        assertEquals("restart", getField("strategy"));
        assertEquals("build-tool", getField("compile"));
        assertEquals(true, getField("incremental"), "the goal's default");
    }

    @Test
    void theExecutionSelectedOnTheCommandLineIsAppliedInsteadOfDefaultCli() throws Exception {
        reconfigurable();
        when(mojoExecution.getExecutionId()).thenReturn("local");
        Plugin plugin = app.getPlugin(THIS_PLUGIN);
        Xpp3Dom localConfiguration = new Xpp3Dom("configuration");
        localConfiguration.addChild(value("strategy", "restart"));
        PluginExecution local = new PluginExecution();
        local.setId("local");
        local.setConfiguration(localConfiguration);
        plugin.addExecution(local);
        Xpp3Dom cliConfiguration = new Xpp3Dom("configuration");
        cliConfiguration.addChild(value("strategy", "reload"));
        cliConfiguration.addChild(value("retain", "example.OnlyInDefaultCli"));
        PluginExecution cli = new PluginExecution();
        cli.setId("default-cli");
        cli.setConfiguration(cliConfiguration);
        plugin.addExecution(cli);
        setField("runnableProject", app);

        invoke("applyRunnableProjectConfiguration");

        assertEquals("restart", getField("strategy"));
        assertNull(getField("retain"));
    }

    @Test
    void theProcessorPathIsResolvedWithTheDependencyManagement() throws Exception {
        managed(app, "io.micronaut", "micronaut-inject-java", "5.0.0");
        setField("runnableProject", app);
        when(repositorySystem.resolveDependencies(any(), any())).thenAnswer(invocation -> resolve(invocation.getArgument(1)));
        List<Dependency> paths = List.of(
            new Dependency(new DefaultArtifact("io.micronaut", "micronaut-inject-java", "jar", ""), JavaScopes.RUNTIME),
            new Dependency(new DefaultArtifact("io.micronaut", "micronaut-unmanaged", "jar", ""), JavaScopes.RUNTIME),
            new Dependency(new DefaultArtifact("io.micronaut", "micronaut-validation-processor", "jar", "1.0.0"), JavaScopes.RUNTIME)
        );

        @SuppressWarnings("unchecked")
        List<File> files = (List<File>) invoke("resolveProcessorPath", new Class<?>[] {DevManifest.ProcessorPaths.class}, new DevManifest.ProcessorPaths(paths, true));

        assertEquals(List.of("micronaut-inject-java-5.0.0.jar", "micronaut-validation-processor-1.0.0.jar"), files.stream().map(File::getName).toList(),
            "a path without a managed version is left out");
        ArgumentCaptor<DependencyRequest> request = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), request.capture());
        assertEquals(1, request.getValue().getCollectRequest().getManagedDependencies().size());
    }

    @Test
    void aClassifiedJarOfTheRuntimeClasspathDoesNotStandForTheMainJarTheTestResourcesClientNeeds() throws Exception {
        setField("runnableProject", app);
        setField("testResourcesEnabled", true);
        setField("testResourcesVersion", "3.0.0");
        File clientTests = directory.resolve("client-tests.jar").toFile();
        File coreTests = directory.resolve("core-tests.jar").toFile();
        File core = directory.resolve("core.jar").toFile();
        // the application has the client's and a module's tests JARs, and the module's main JAR
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME)).thenReturn(List.of(
            dependency("io.micronaut.testresources:micronaut-test-resources-client:jar:tests:3.0.0", clientTests),
            dependency("io.micronaut:micronaut-core:jar:tests:5.3.0", coreTests),
            dependency("io.micronaut:micronaut-core:jar:5.3.0", core)
        ));
        File clientJar = directory.resolve("client.jar").toFile();
        File resolvedCore = directory.resolve("resolved-core.jar").toFile();
        File http = directory.resolve("http.jar").toFile();
        DependencyResolutionService resolution = mock(DependencyResolutionService.class);
        when(resolution.artifactResultsFor(any(), eq(true))).thenReturn(List.of(
            result(new DefaultArtifact("io.micronaut.testresources:micronaut-test-resources-client:jar:3.0.0"), clientJar),
            result(new DefaultArtifact("io.micronaut:micronaut-core:jar:5.2.0"), resolvedCore),
            result(new DefaultArtifact("io.micronaut:micronaut-http:jar:5.2.0"), http)
        ));
        setField("dependencyResolutionService", resolution);

        @SuppressWarnings("unchecked")
        List<File> client = (List<File>) invoke("testResourcesClient");

        // the client's main JAR is added, and of its modules only the one the application lacks
        assertEquals(List.of(clientJar, http), client);
    }

    @Test
    void theLaunchArgumentsRunTheLauncherWithTheManifest() throws Exception {
        setField("runnableProject", app);
        File runtimeJar = directory.resolve("runtime.jar").toFile();
        File launcherJar = directory.resolve("micronaut-dev-5.3.0.jar").toFile();
        File liveReloadJar = directory.resolve("micronaut-dev-livereload-5.3.0.jar").toFile();
        DependencyResolutionService resolution = mock(DependencyResolutionService.class);
        when(resolution.artifactResultsFor(any(), eq(true))).thenReturn(List.of(
            result(new DefaultArtifact("io.micronaut", "micronaut-dev-livereload", "jar", "5.3.0"), liveReloadJar),
            result(new DefaultArtifact("io.micronaut", "micronaut-dev", "jar", "5.3.0"), launcherJar),
            result(runtimeJar)
        ));
        setField("dependencyResolutionService", resolution);
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME)).thenReturn(List.of(dependency(runtimeJar)));
        Properties userProperties = new Properties();
        userProperties.setProperty("micronaut.environments", "dev");
        when(mavenSession.getUserProperties()).thenReturn(userProperties);
        setField("debug", true);
        setField("debugSuspend", true);
        setField("debugHost", "localhost");
        setField("debugPort", 8000);
        setField("jvmArguments", "-Xmx512m \"-Dgreeting=hello world\"");
        setField("appArguments", "--port 8080");
        Path manifest = directory.resolve("dev.properties");

        @SuppressWarnings("unchecked")
        List<String> args = (List<String>) invoke("launchArguments", new Class<?>[] {Path.class}, manifest);
        // added on macOS only, for the native watch service
        args = new ArrayList<>(args);
        args.remove("--enable-native-access=ALL-UNNAMED");

        assertTrue(args.get(0).endsWith("java") || args.get(0).endsWith("java.exe"));
        assertEquals(List.of(
            "-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=localhost:8000",
            "-Xmx512m",
            "-Dgreeting=hello world",
            "-Dmicronaut.environments=dev",
            "-javaagent:" + launcherJar.getAbsolutePath(),
            "@" + directory.resolve("launcher.argfile"),
            DevMojo.LAUNCHER_MAIN_CLASS,
            "--manifest",
            manifest.toString(),
            "--port",
            "8080"
        ), args.subList(1, args.size()));
        // the classpath is in an argument file, quoted as the java launcher reads it
        assertEquals(List.of("-classpath", DevMojo.quoteArgument(String.join(File.pathSeparator,
            runtimeJar.getAbsolutePath(), liveReloadJar.getAbsolutePath(), launcherJar.getAbsolutePath()))),
            Files.readAllLines(directory.resolve("launcher.argfile")));
    }

    @Test
    void anArgumentFileArgumentIsQuotedWithItsBackslashesAndQuotesEscaped() {
        assertEquals("\"C:\\\\app dir\\\\lib.jar;\\\"q\\\"\"", DevMojo.quoteArgument("C:\\app dir\\lib.jar;\"q\""));
    }

    @Test
    void aCompileModeSystemPropertyOfTheLaunchIsTheGoalsModeToo() throws Exception {
        Properties userProperties = new Properties();
        userProperties.setProperty("micronaut.dev.compile.mode", "build-tool");
        when(mavenSession.getUserProperties()).thenReturn(userProperties);

        mojo.validateSettings();
        assertEquals("build-tool", getField("compile"));

        when(mavenSession.getUserProperties()).thenReturn(new Properties());
        setField("compile", "build-tool");
        setField("jvmArguments", "-Xmx1g -Dmicronaut.dev.compile.mode=EMBEDDED");
        mojo.validateSettings();
        assertEquals("embedded", getField("compile"));

        // the launch passes the user properties after the JVM arguments, so the JVM keeps the user property
        when(mavenSession.getUserProperties()).thenReturn(userProperties);
        mojo.validateSettings();
        assertEquals("build-tool", getField("compile"));
    }

    @Test
    void aReactorProjectIsReloadableOnlyAtTheVersionTheApplicationResolvedAndWhenTheBuildSelectedIt() throws Exception {
        setField("runnableProject", app);
        MavenProject lib = project(directory.resolve("lib"), "lib", false);
        lib.setVersion("2.0");
        MavenProject other = project(directory.resolve("other"), "other", false);
        // the application depends on the released lib 1.0 and on other 1.0, which the build did not select (-pl app)
        org.apache.maven.artifact.Artifact libArtifact = new org.apache.maven.artifact.DefaultArtifact("example", "lib", "1.0", "compile", "jar", null, new org.apache.maven.artifact.handler.DefaultArtifactHandler("jar"));
        org.apache.maven.artifact.Artifact otherArtifact = new org.apache.maven.artifact.DefaultArtifact("example", "other", "1.0", "compile", "jar", null, new org.apache.maven.artifact.handler.DefaultArtifactHandler("jar"));
        app.setArtifacts(new java.util.LinkedHashSet<>(List.of(libArtifact, otherArtifact)));
        when(mavenSession.getProjects()).thenReturn(List.of(app, lib));
        when(mavenSession.getAllProjects()).thenReturn(List.of(app, lib, other));
        File libJar = directory.resolve("lib-1.0.jar").toFile();
        File otherJar = directory.resolve("other-1.0.jar").toFile();
        when(compilerService.resolveDependencies(app, false, JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME))
            .thenReturn(List.of(dependency("example:lib:1.0", libJar), dependency("example:other:1.0", otherJar)));

        @SuppressWarnings("unchecked")
        List<MavenProject> reloadable = (List<MavenProject>) invoke("reactorDependencies");
        List<File> runtime = DevMojo.files(mojo.runtimeDependencies());

        assertEquals(List.of(app), reloadable);
        assertEquals(List.of(libJar, otherJar), runtime);

        lib.setVersion("1.0");
        when(mavenSession.getProjects()).thenReturn(List.of(app, lib, other));
        @SuppressWarnings("unchecked")
        List<MavenProject> selected = (List<MavenProject>) invoke("reactorDependencies");
        assertEquals(List.of(app, lib, other), selected);

        // the manifest supplies the main outputs of lib and other, not lib's test-jar, which stays on the classpath
        File libTestsJar = directory.resolve("lib-1.0-tests.jar").toFile();
        @SuppressWarnings("unchecked")
        List<Dependency> compile = (List<Dependency>) invoke("withoutReloadable", new Class<?>[] {List.class, List.class},
            List.of(dependency("example:lib:1.0", libJar), dependency("example:lib:jar:tests:1.0", libTestsJar), dependency("example:other:1.0", otherJar)), selected);
        assertEquals(List.of(libTestsJar), DevMojo.files(compile));
    }

    @Test
    void anUnresolvedLauncherFailsTheGoal() throws Exception {
        setField("runnableProject", app);
        setField("liveReload", false);
        DependencyResolutionService resolution = mock(DependencyResolutionService.class);
        when(resolution.artifactResultsFor(any(), eq(true))).thenReturn(List.of());
        setField("dependencyResolutionService", resolution);

        Throwable failure = assertThrows(InvocationTargetException.class, () -> invoke("launchArguments", new Class<?>[] {Path.class}, directory)).getCause();

        assertInstanceOf(MojoExecutionException.class, failure);
        assertTrue(failure.getMessage().contains("micronaut-dev"));
    }

    @Test
    void aSuccessfulCompilationTouchesTheTrigger() throws Exception {
        setField("runnableProject", app);
        when(mavenSession.getTopLevelProject()).thenReturn(app);
        InvocationResult result = mock(InvocationResult.class);
        when(result.getExitCode()).thenReturn(0);
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        when(executorService.invokeGoals(app, List.of(app), "compile")).thenReturn(result);
        Path trigger = directory.resolve("micronaut-dev/reload");

        invoke("compileAndTouch", new Class<?>[] {Path.class}, trigger);

        assertTrue(Files.isRegularFile(trigger));
    }

    @Test
    void aCompilationSelectsTheRunnableProjectFromTheExecutionRoot() throws Exception {
        MavenProject root = project(directory.resolve("root"), "root", false);
        root.setExecutionRoot(true);
        setField("runnableProject", app);
        // the first of what -pl selected, when the execution root is not among them
        when(mavenSession.getTopLevelProject()).thenReturn(app);
        // the build selected lib, which the application depends on, and not other: other is not compiled, it stays
        // the JAR the application resolved
        MavenProject lib = project(directory.resolve("lib"), "lib", false);
        MavenProject other = project(directory.resolve("other"), "other", false);
        app.setArtifacts(new java.util.LinkedHashSet<>(List.of(
            new org.apache.maven.artifact.DefaultArtifact("example", "lib", "1.0", "compile", "jar", null, new org.apache.maven.artifact.handler.DefaultArtifactHandler("jar")),
            new org.apache.maven.artifact.DefaultArtifact("example", "other", "1.0", "compile", "jar", null, new org.apache.maven.artifact.handler.DefaultArtifactHandler("jar")))));
        when(mavenSession.getAllProjects()).thenReturn(List.of(root, lib, other, app));
        when(mavenSession.getProjects()).thenReturn(List.of(root, lib, app));
        InvocationResult result = mock(InvocationResult.class);
        when(result.getExitCode()).thenReturn(0);
        when(executorService.invokeGoals(root, List.of(lib, app), "compile")).thenReturn(result);
        Path trigger = directory.resolve("micronaut-dev/reload");

        invoke("compileAndTouch", new Class<?>[] {Path.class}, trigger);

        verify(executorService).invokeGoals(root, List.of(lib, app), "compile");
        assertTrue(Files.isRegularFile(trigger));
    }

    @Test
    void aModuleOnlyADependencysProvidedScopeNeedsIsCompiledAndWatchedToo() throws Exception {
        MavenProject root = project(directory.resolve("root"), "root", false);
        root.setExecutionRoot(true);
        setField("runnableProject", app);
        // app depends on lib, and lib on api in the provided scope: api is not among the application's artifacts, and
        // it is not installed, so the compilation of lib finds it only when the invocation builds it
        MavenProject api = project(directory.resolve("api"), "api", false);
        MavenProject lib = project(directory.resolve("lib"), "lib", false);
        app.setArtifacts(new java.util.LinkedHashSet<>(List.of(
            new org.apache.maven.artifact.DefaultArtifact("example", "lib", "1.0", "compile", "jar", null, new org.apache.maven.artifact.handler.DefaultArtifactHandler("jar")))));
        when(mavenSession.getAllProjects()).thenReturn(List.of(root, api, lib, app));
        when(mavenSession.getProjects()).thenReturn(List.of(root, api, lib, app));
        ProjectDependencyGraph graph = mock(ProjectDependencyGraph.class);
        when(graph.getUpstreamProjects(app, true)).thenReturn(List.of(api, lib));
        when(mavenSession.getProjectDependencyGraph()).thenReturn(graph);
        InvocationResult result = mock(InvocationResult.class);
        when(result.getExitCode()).thenReturn(0);
        when(executorService.invokeGoals(root, List.of(api, lib, app), "compile")).thenReturn(result);
        Path trigger = directory.resolve("micronaut-dev/reload");

        invoke("compileAndTouch", new Class<?>[] {Path.class}, trigger);

        verify(executorService).invokeGoals(root, List.of(api, lib, app), "compile");
        assertTrue(Files.isRegularFile(trigger));
        // a change of api compiles lib against it
        Path apiSources = Files.createDirectories(directory.resolve("api/src/main/java"));
        api.addCompileSourceRoot(apiSources.toString());
        BuildToolWatcher watcher = (BuildToolWatcher) invoke("watchAndCompile", new Class<?>[] {Path.class}, trigger);
        assertNotNull(watcher, "api's sources are watched");
        watcher.close();
        // its output is no reloadable root: the application does not run with api
        @SuppressWarnings("unchecked")
        List<MavenProject> reloadable = (List<MavenProject>) invoke("reactorDependencies");
        assertEquals(List.of(lib, app), reloadable);
    }

    @Test
    void aFailedCompilationDoesNotTouchTheTrigger() throws Exception {
        setField("runnableProject", app);
        when(mavenSession.getTopLevelProject()).thenReturn(app);
        InvocationResult result = mock(InvocationResult.class);
        when(result.getExitCode()).thenReturn(1);
        when(mavenSession.getProjects()).thenReturn(List.of(app));
        when(executorService.invokeGoals(app, List.of(app), "compile")).thenReturn(result);
        Path trigger = directory.resolve("micronaut-dev/reload");

        invoke("compileAndTouch", new Class<?>[] {Path.class}, trigger);

        when(executorService.invokeGoals(app, List.of(app), "compile")).thenThrow(new IllegalStateException("no Maven"));
        invoke("compileAndTouch", new Class<?>[] {Path.class}, trigger);

        assertFalse(Files.exists(trigger));
    }

    @Test
    void aCompilationAfterTheGoalFinishedDoesNothing() throws Exception {
        setField("finished", true);

        invoke("compileAndTouch", new Class<?>[] {Path.class}, directory.resolve("reload"));

        verify(executorService, never()).invokeGoals(any(MavenProject.class), anyList(), any(String[].class));
        assertFalse(Files.exists(directory.resolve("reload")));
    }

    @Test
    void theWatcherWatchesTheExistingRootsOfTheRunnableProject() throws Exception {
        setField("runnableProject", app);
        when(mavenSession.getAllProjects()).thenReturn(List.of(app, project(directory.resolve("unrelated"), "unrelated", false)));
        when(mavenSession.getProjects()).thenReturn(List.of(app, project(directory.resolve("unrelated"), "unrelated", false)));

        assertNull(invoke("watchAndCompile", new Class<?>[] {Path.class}, directory.resolve("reload")), "nothing to watch");

        Files.createDirectories(directory.resolve("app/src/main/java"));
        app.addCompileSourceRoot(directory.resolve("app/src/main/java").toString());
        BuildToolWatcher watcher = (BuildToolWatcher) invoke("watchAndCompile", new Class<?>[] {Path.class}, directory.resolve("reload"));
        assertNotNull(watcher);
        watcher.close();
    }

    @Test
    void aLauncherThatSpentItsGenerationBudgetIsStartedAgain() throws Exception {
        Process spent = mock(Process.class);
        when(spent.waitFor()).thenReturn(3);
        Path marker = directory.resolve("relaunched");
        ProcessBuilder launch = new ProcessBuilder(javaExecutable(), "--version").redirectOutput(marker.toFile());

        int exit = (int) invoke("awaitExit", new Class<?>[] {Process.class, ProcessBuilder.class}, spent, launch);

        assertEquals(0, exit);
        assertTrue(Files.size(marker) > 0);
    }

    @Test
    void aLauncherThatExitsWhileTheGoalStopsIsNotStartedAgain() throws Exception {
        Process spent = mock(Process.class);
        when(spent.waitFor()).thenReturn(3);
        setField("stopping", true);
        Path marker = directory.resolve("relaunched");
        ProcessBuilder launch = new ProcessBuilder(javaExecutable(), "--version").redirectOutput(marker.toFile());

        int exit = (int) invoke("awaitExit", new Class<?>[] {Process.class, ProcessBuilder.class}, spent, launch);

        assertEquals(3, exit);
        assertFalse(Files.exists(marker));
    }

    @Test
    void anyOtherStatusOfTheLauncherIsReturned() throws Exception {
        Process failed = mock(Process.class);
        when(failed.waitFor()).thenReturn(1);
        Path marker = directory.resolve("relaunched");
        ProcessBuilder launch = new ProcessBuilder(javaExecutable(), "--version").redirectOutput(marker.toFile());

        int exit = (int) invoke("awaitExit", new Class<?>[] {Process.class, ProcessBuilder.class}, failed, launch);

        assertEquals(1, exit);
        assertFalse(Files.exists(marker));
    }

    @Test
    void theNativeWatchServiceIsAddedToTheLauncherOnMacOsOnly() throws Exception {
        String osName = System.getProperty("os.name");
        try {
            System.setProperty("os.name", "Mac OS X");
            assertTrue(launcherArtifactIds().contains("micronaut-runtime-osx"));
            System.setProperty("os.name", "Linux");
            assertFalse(launcherArtifactIds().contains("micronaut-runtime-osx"));
        } finally {
            System.setProperty("os.name", osName);
        }
    }

    private List<String> launcherArtifactIds() {
        return mojo.launcherArtifacts().stream().map(Artifact::getArtifactId).toList();
    }

    private static String javaExecutable() {
        return Path.of(System.getProperty("java.home"), "bin", "java").toString();
    }

    @Test
    void theApplicationIsStoppedWithTheGoal() throws Exception {
        Process process = mock(Process.class);
        when(process.isAlive()).thenReturn(true);
        @SuppressWarnings("unchecked")
        java.util.concurrent.atomic.AtomicReference<Process> reference = (java.util.concurrent.atomic.AtomicReference<Process>) getField("process");
        reference.set(process);

        invoke("killProcess");

        verify(process).destroy();
        verify(process).waitFor();
    }

    private static MavenProject project(Path basedir, String artifactId, boolean withPlugin) throws Exception {
        Files.createDirectories(basedir);
        MavenProject project = new MavenProject();
        project.setGroupId("example");
        project.setArtifactId(artifactId);
        project.setVersion("1.0");
        project.setFile(basedir.resolve("pom.xml").toFile());
        project.getBuild().setDirectory(basedir.resolve("target").toString());
        project.getBuild().setOutputDirectory(basedir.resolve("target/classes").toString());
        if (withPlugin) {
            Plugin plugin = new Plugin();
            plugin.setGroupId("io.micronaut.maven");
            plugin.setArtifactId("micronaut-maven-plugin");
            project.getBuild().addPlugin(plugin);
        }
        return project;
    }

    private static void managed(MavenProject project, String groupId, String artifactId, String version) {
        if (project.getDependencyManagement() == null) {
            project.getModel().setDependencyManagement(new DependencyManagement());
        }
        org.apache.maven.model.Dependency dependency = new org.apache.maven.model.Dependency();
        dependency.setGroupId(groupId);
        dependency.setArtifactId(artifactId);
        dependency.setVersion(version);
        project.getDependencyManagement().addDependency(dependency);
    }

    private static MojoDescriptor descriptor() throws Exception {
        MojoDescriptor descriptor = new MojoDescriptor();
        descriptor.setPluginDescriptor(new PluginDescriptor());
        descriptor.addParameter(parameter("strategy", null));
        descriptor.addParameter(parameter("liveReloadPort", "livereloadPort"));
        descriptor.addParameter(parameter("mainClass", null));
        // the goal's defaults, as plugin.xml declares them
        XmlPlexusConfiguration defaults = new XmlPlexusConfiguration("configuration");
        XmlPlexusConfiguration mainClass = new XmlPlexusConfiguration("mainClass");
        mainClass.setAttribute("default-value", "${exec.mainClass}");
        defaults.addChild(mainClass);
        descriptor.setMojoConfiguration(defaults);
        return descriptor;
    }

    /**
     * The goal with Maven's configurator and the expressions and defaults its plugin.xml declares.
     */
    private void reconfigurable() throws Exception {
        mojo = new DevMojo(mavenSession, mock(ToolchainManager.class), compilerService, executorService, repositorySystem, new BasicComponentConfigurator());
        setField("mojoExecution", mojoExecution);
        when(mojoExecution.getMojoDescriptor()).thenReturn(pluginDescriptorOfTheGoal());
    }

    private static MojoDescriptor pluginDescriptorOfTheGoal() throws Exception {
        MojoDescriptor descriptor = new MojoDescriptor();
        PluginDescriptor plugin = new PluginDescriptor();
        plugin.setClassRealm(new ClassWorld("test", DevMojoTest.class.getClassLoader()).getClassRealm("test"));
        descriptor.setPluginDescriptor(plugin);
        XmlPlexusConfiguration configuration = new XmlPlexusConfiguration("configuration");
        for (String[] parameter : List.of(
            new String[] {"mainClass", String.class.getName(), null, "${exec.mainClass}"},
            new String[] {"strategy", String.class.getName(), "${mn.dev.strategy}", "auto"},
            new String[] {"compile", String.class.getName(), "${mn.dev.compile}", "embedded"},
            new String[] {"incremental", "boolean", "${mn.dev.incremental}", "true"},
            new String[] {"retain", String.class.getName(), "${mn.dev.retain}", null})) {
            org.apache.maven.plugin.descriptor.Parameter declared = parameter(parameter[0], null);
            declared.setType(parameter[1]);
            declared.setEditable(true);
            descriptor.addParameter(declared);
            XmlPlexusConfiguration child = new XmlPlexusConfiguration(parameter[0]);
            child.setValue(parameter[2]);
            if (parameter[3] != null) {
                child.setAttribute("default-value", parameter[3]);
            }
            configuration.addChild(child);
        }
        descriptor.setMojoConfiguration(configuration);
        return descriptor;
    }

    private static org.apache.maven.plugin.descriptor.Parameter parameter(String name, String alias) {
        org.apache.maven.plugin.descriptor.Parameter parameter = new org.apache.maven.plugin.descriptor.Parameter();
        parameter.setName(name);
        parameter.setAlias(alias);
        return parameter;
    }

    /**
     * Resolves every dependency of the request, with a version, to a file named after it.
     */
    private DependencyResult resolve(DependencyRequest request) {
        List<ArtifactResult> results = new ArrayList<>();
        for (Dependency dependency : request.getCollectRequest().getDependencies()) {
            Artifact artifact = dependency.getArtifact();
            results.add(result(artifact, directory.resolve(artifact.getArtifactId() + "-" + artifact.getVersion() + ".jar").toFile()));
        }
        DependencyResult result = new DependencyResult(request);
        result.setArtifactResults(results);
        return result;
    }

    private static ArtifactResult result(File file) {
        return result(new DefaultArtifact("example", file.getName(), "jar", "1.0"), file);
    }

    /**
     * The result of resolving an artifact, with its coordinates: the launcher is found among the results by them.
     */
    private static ArtifactResult result(Artifact artifact, File file) {
        ArtifactResult result = new ArtifactResult(new ArtifactRequest());
        result.setArtifact(artifact.setFile(file));
        return result;
    }

    private static Dependency dependency(String coordinates, File file) {
        return new Dependency(new DefaultArtifact(coordinates).setFile(file), JavaScopes.RUNTIME);
    }

    private static Dependency dependency(File file) {
        return new Dependency(new DefaultArtifact("example", file.getName(), "jar", "1.0").setFile(file), JavaScopes.RUNTIME);
    }

    private static Xpp3Dom value(String name, String value) {
        Xpp3Dom dom = new Xpp3Dom(name);
        dom.setValue(value);
        return dom;
    }

    private Object invoke(String name) throws Exception {
        return invoke(name, new Class<?>[0]);
    }

    private Object invoke(String name, Class<?>[] parameterTypes, Object... args) throws Exception {
        Method method = DevMojo.class.getDeclaredMethod(name, parameterTypes);
        method.setAccessible(true);
        try {
            return method.invoke(mojo, args);
        } catch (InvocationTargetException e) {
            if (e.getCause() instanceof RuntimeException runtime) {
                throw runtime;
            }
            throw e;
        }
    }

    private void setField(String name, Object value) throws Exception {
        field(name).set(mojo, value);
    }

    private Object getField(String name) throws Exception {
        return field(name).get(mojo);
    }

    private static Field field(String name) throws NoSuchFieldException {
        for (Class<?> type = DevMojo.class; type != null; type = type.getSuperclass()) {
            try {
                Field field = type.getDeclaredField(name);
                field.setAccessible(true);
                return field;
            } catch (NoSuchFieldException _) {
                // declared higher up
            }
        }
        throw new NoSuchFieldException(name);
    }
}
