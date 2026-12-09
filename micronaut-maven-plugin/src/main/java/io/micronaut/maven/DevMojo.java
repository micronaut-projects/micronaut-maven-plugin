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
package io.micronaut.maven;

import io.micronaut.maven.core.MojoUtils;
import io.micronaut.maven.dev.BuildToolWatcher;
import io.micronaut.maven.dev.ControlPanel;
import io.micronaut.maven.dev.DevManifest;
import io.micronaut.maven.dev.OutputLock;
import io.micronaut.maven.services.CompilerService;
import io.micronaut.maven.services.DependencyResolutionService;
import io.micronaut.maven.services.ExecutorService;
import io.micronaut.maven.testresources.AbstractTestResourcesMojo;
import io.micronaut.testresources.buildtools.ServerSettings;
import io.micronaut.testresources.buildtools.ServerUtils;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.execution.ProjectDependencyGraph;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.PluginParameterExpressionEvaluator;
import org.apache.maven.plugins.annotations.Execute;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.apache.maven.project.MavenProject;
import org.apache.maven.shared.invoker.InvocationResult;
import org.apache.maven.toolchain.ToolchainManager;
import org.codehaus.plexus.component.configurator.ComponentConfigurationException;
import org.codehaus.plexus.component.configurator.ComponentConfigurator;
import org.codehaus.plexus.util.cli.CommandLineUtils;
import org.eclipse.aether.artifact.ArtifactTypeRegistry;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.graph.Dependency;
import org.eclipse.aether.collection.CollectRequest;
import org.eclipse.aether.resolution.DependencyRequest;
import org.eclipse.aether.resolution.DependencyResolutionException;
import org.eclipse.aether.resolution.ArtifactResult;
import org.eclipse.aether.resolution.DependencyResult;
import org.eclipse.aether.util.filter.DependencyFilterUtils;
import org.eclipse.aether.util.artifact.JavaScopes;

import javax.inject.Inject;
import javax.inject.Named;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

import static io.micronaut.maven.core.MojoUtils.findJavaExecutable;
import static io.micronaut.maven.core.MojoUtils.hasMicronautMavenPlugin;

/**
 * Runs the application in development mode through {@code io.micronaut.dev.MicronautDevMain}, the
 * launcher of Micronaut Core's {@code micronaut-dev} module: sources are compiled inside the running
 * JVM and the application is restarted on a fresh class loader, with the singletons a retention
 * policy names kept alive, or, for an edit that only changed method bodies, the classes are
 * redefined in place. {@code mn:run} remains the alternative that recompiles through Maven and relaunches the JVM.
 *
 * <p>The goal writes the manifest the launcher reads into {@code target/micronaut-dev} from the
 * project model, the compiler plugin's configuration included, then launches the JVM with the
 * runtime classpath plus the launcher. With {@code mn.dev.compile=build-tool} the launcher compiles
 * nothing: this goal watches the sources, compiles through Maven as {@code mn:run} does, and touches
 * the trigger file the launcher watches.</p>
 *
 * @since 5.2.0
 */
@SuppressWarnings("unused")
@Mojo(name = DevMojo.MOJO_NAME, requiresDependencyResolution = ResolutionScope.COMPILE_PLUS_RUNTIME, defaultPhase = LifecyclePhase.PREPARE_PACKAGE, aggregator = true)
@Execute(phase = LifecyclePhase.PROCESS_CLASSES)
public class DevMojo extends AbstractTestResourcesMojo {

    /**
     * The name of the goal.
     */
    public static final String MOJO_NAME = "dev";

    /**
     * The launcher's main class.
     */
    public static final String LAUNCHER_MAIN_CLASS = "io.micronaut.dev.MicronautDevMain";

    /**
     * The group of the launcher and its modules.
     */
    protected static final String LAUNCHER_GROUP = "io.micronaut";

    private static final String LAUNCHER_ARTIFACT = "micronaut-dev";
    private static final String LIVERELOAD_ARTIFACT = "micronaut-dev-livereload";
    private static final String TEST_RESOURCES_CLIENT = "micronaut-test-resources-client";
    private static final String MAC_WATCH_ARTIFACT = "micronaut-runtime-osx";
    /**
     * The status the launcher exits with when its generation budget, {@code micronaut.dev.max-generations}, is spent:
     * {@code MicronautDevMain.RELAUNCH}, for whoever started it to start it again.
     */
    private static final int RELAUNCH_STATUS = 3;
    private static final long QUIET_PERIOD_MILLIS = 300;
    private static final List<String> STRATEGIES = List.of("restart", "reload", "auto");
    private static final List<String> COMPILE_MODES = List.of("embedded", "build-tool");
    /**
     * The system property that overrides the compile mode of the manifest in the launcher.
     */
    private static final String COMPILE_MODE_PROPERTY = "micronaut.dev.compile.mode";
    private static final String LAUNCHER_ARGUMENT_FILE = "launcher.argfile";

    private final MavenSession mavenSession;
    private final ToolchainManager toolchainManager;
    private final CompilerService compilerService;
    private final ExecutorService executorService;
    private final RepositorySystem repositorySystem;
    private final ComponentConfigurator configurator;
    private final String javaExecutable;
    /**
     * Resolves for the runnable project, which an aggregator invocation selects among the reactor: the
     * service bound to the current project would read the reactor root's management and repositories.
     */
    private DependencyResolutionService dependencyResolutionService;

    /**
     * The application's main class.
     */
    @Parameter(defaultValue = MojoUtils.EXEC_MAIN_CLASS)
    private String mainClass;

    /**
     * The reload strategy: {@code restart}, {@code reload} or {@code auto}.
     */
    @Parameter(property = "mn.dev.strategy", defaultValue = "auto")
    private String strategy;

    /**
     * How sources are compiled after a change: {@code embedded}, in the development JVM, or
     * {@code build-tool}, by Maven.
     */
    @Parameter(property = "mn.dev.compile", defaultValue = "embedded")
    private String compile;

    /**
     * Whether the embedded compilers compile incrementally.
     */
    @Parameter(property = "mn.dev.incremental", defaultValue = "true")
    private boolean incremental;

    /**
     * The types whose singletons are kept across a restart, comma separated.
     */
    @Parameter(property = "mn.dev.retain")
    private String retain;

    /**
     * Whether the LiveReload module is added to the launcher's classpath.
     */
    @Parameter(property = "mn.dev.livereload", defaultValue = "true")
    private boolean liveReload;

    /**
     * The port the LiveReload server listens on.
     */
    @Parameter(property = "mn.dev.livereload.port", defaultValue = "35729")
    private int liveReloadPort;

    /**
     * Whether the LiveReload client script is appended to HTML responses; false for users of a browser extension.
     */
    @Parameter(property = "mn.dev.livereload.injectScript", defaultValue = "true")
    private boolean liveReloadInjectScript;

    /**
     * Whether Micronaut Control Panel is added to the development runtime: its UI and management panels, the testing
     * panels, and the panels of the modules the application uses, such as Kafka's, resolved through the dependency
     * management. The project's own classpath and packaging do not change.
     */
    @Parameter(property = "mn.dev.controlPanel", defaultValue = "true")
    private boolean controlPanel;

    /**
     * Whether the application listens on {@code localhost} by default, so that the development server is not
     * reachable from other machines. Written to the manifest as {@code micronaut.dev.bind-loopback}, which the
     * launcher applies at the lowest precedence: a {@code micronaut.server.host} the application sets in its
     * configuration, as an environment variable or as a system property wins. Set it to false to reach the
     * application from a phone or a container.
     */
    @Parameter(property = "mn.dev.bindLoopback", defaultValue = "true")
    private boolean bindLoopback;

    /**
     * Writes the manifest and stops, without launching anything.
     */
    @Parameter(property = "mn.dev.manifestOnly", defaultValue = "false")
    private boolean manifestOnly;

    /**
     * Whether to start the application in debug mode (suspended until a debugger connects when {@code mn.debug.suspend} is set).
     */
    @Parameter(property = "mn.debug", defaultValue = "false")
    private boolean debug;

    /**
     * Whether to suspend the application until a debugger connects.
     */
    @Parameter(property = "mn.debug.suspend", defaultValue = "false")
    private boolean debugSuspend;

    /**
     * The debug port.
     */
    @Parameter(property = "mn.debug.port", defaultValue = "5005")
    private int debugPort;

    /**
     * The debug host.
     */
    @Parameter(property = "mn.debug.host", defaultValue = "127.0.0.1")
    private String debugHost;

    /**
     * JVM arguments for the application.
     */
    @Parameter(property = "mn.jvmArgs")
    private String jvmArguments;

    /**
     * Arguments for the application's {@code main}.
     */
    @Parameter(property = MojoUtils.MN_APP_ARGS)
    private String appArguments;

    @Parameter(defaultValue = "${mojoExecution}", readonly = true, required = true)
    private MojoExecution mojoExecution;

    private MavenProject runnableProject;
    private List<Dependency> runtimeDependencies;
    private List<File> controlPanelClasspath;
    /**
     * The application's process, read by the shutdown hook and the goal's own thread.
     */
    private final AtomicReference<Process> process = new AtomicReference<>();
    /**
     * Set when the build is shutting down, Ctrl+C for one: the application is stopped, and the status it
     * exits with is not a failure.
     */
    private volatile boolean stopping;
    /**
     * Set once the goal finishes: a compilation the watcher started no longer touches the trigger.
     */
    private volatile boolean finished;

    /**
     * Constructor.
     *
     * @param mavenSession the session
     * @param toolchainManager the toolchain manager
     * @param compilerService the compiler service
     * @param executorService the executor service
     * @param repositorySystem the repository system
     * @param configurator Maven's configurator of mojos, which applies the selected application's configuration
     */
    @Inject
    public DevMojo(MavenSession mavenSession,
                   ToolchainManager toolchainManager,
                   CompilerService compilerService,
                   ExecutorService executorService,
                   RepositorySystem repositorySystem,
                   @Named("basic") ComponentConfigurator configurator) {
        this.mavenSession = mavenSession;
        this.toolchainManager = toolchainManager;
        this.compilerService = compilerService;
        this.executorService = executorService;
        this.repositorySystem = repositorySystem;
        this.configurator = configurator;
        this.javaExecutable = findJavaExecutable(toolchainManager, mavenSession);
    }

    @Override
    public void execute() throws MojoExecutionException {
        // a command line goal, mn:dev@id included, has no phase; only an execution the lifecycle runs does
        String phase = mojoExecution.getLifecyclePhase();
        if (phase != null) {
            throw new MojoExecutionException("mn:%s cannot be bound to a lifecycle phase, as it is here to %s: remove the execution and run it from the command line, mvn mn:%s"
                .formatted(mojoExecution.getGoal(), phase, mojoExecution.getGoal()));
        }
        runnableProject = findRunnableProject();
        dependencyResolutionService = new DependencyResolutionService(mavenSession, runnableProject, repositorySystem);
        if (!runnableProject.equals(mavenSession.getCurrentProject())) {
            applyRunnableProjectConfiguration();
        }
        validateSettings();
        Path manifestDirectory = manifestDirectory();
        Path manifestFile;
        try {
            manifestFile = buildManifest(manifestDirectory).writeTo(manifestDirectory);
        } catch (IOException e) {
            throw new MojoExecutionException("Cannot write the development mode manifest", e);
        }
        getLog().info("Development mode manifest written to " + manifestFile);
        if (manifestOnly) {
            return;
        }
        TestResourcesHelperAccess testResources = new TestResourcesHelperAccess();
        BuildToolWatcher watcher = null;
        Thread shutdownHook = null;
        try {
            testResources.start();
            List<String> args = launchArguments(manifestFile);
            if (getLog().isDebugEnabled()) {
                getLog().debug("Launching " + LAUNCHER_MAIN_CLASS + " with " + javaExecutable + " and the manifest " + manifestFile);
            }
            ProcessBuilder launch = new ProcessBuilder(args).inheritIO().directory(runnableProject.getBasedir());
            Process started = launch.start();
            process.set(started);
            shutdownHook = new Thread(() -> {
                stopping = true;
                killProcess();
            });
            Runtime.getRuntime().addShutdownHook(shutdownHook);
            if (isBuildToolMode()) {
                watcher = watchAndCompile(manifestDirectory.resolve(DevManifest.TRIGGER_FILE_NAME));
            }
            int exit = awaitExit(started, launch);
            if (exit != 0 && !stopping) {
                // the application failed to start, or stopped on an error: the build says so
                throw new MojoExecutionException(exitFailure(exit));
            }
        } catch (InterruptedException _) {
            Thread.currentThread().interrupt();
        } catch (IOException | DependencyResolutionException e) {
            throw new MojoExecutionException("Cannot launch the development runtime: " + e.getMessage(), e);
        } finally {
            // in a Maven host that outlives the goal, such as mvnd, nothing of it keeps watching or compiling
            finished = true;
            if (watcher != null) {
                watcher.close();
            }
            killProcess();
            testResources.stop();
            removeShutdownHook(shutdownHook);
        }
    }

    /**
     * @return the project that runs, selected among the reactor
     */
    protected MavenProject runnableProject() {
        return runnableProject;
    }

    /**
     * The directory the manifest and its argument files are written to.
     *
     * @return {@code target/micronaut-dev}
     */
    protected Path manifestDirectory() {
        return Path.of(runnableProject.getBuild().getDirectory()).resolve(DevManifest.DIRECTORY_NAME);
    }

    /**
     * The message the build fails with when the launcher exits with a nonzero status.
     *
     * @param exit the status
     * @return the message
     */
    protected String exitFailure(int exit) {
        return "The application exited with status " + exit;
    }

    /**
     * The dependency scopes of the runtime classpath, which the launcher's JVM runs with.
     *
     * @return the scopes
     */
    protected String[] runtimeScopes() {
        return new String[] {JavaScopes.PROVIDED, JavaScopes.COMPILE, JavaScopes.RUNTIME};
    }

    /**
     * The runtime classpath without the reloadable projects, whose outputs the launcher reads from the reloadable tier.
     *
     * @return the dependencies, resolved once
     */
    protected List<Dependency> runtimeDependencies() {
        if (runtimeDependencies == null) {
            runtimeDependencies = withoutReloadable(compilerService.resolveDependencies(runnableProject, false, runtimeScopes()), reactorDependencies());
        }
        return runtimeDependencies;
    }

    /**
     * An evaluator of the runnable project's configuration: its expressions resolve against it, not against
     * the reactor root an aggregator invocation started from.
     *
     * @return the evaluator
     */
    protected PluginParameterExpressionEvaluator runnableEvaluator() {
        return RunnableProjectConfiguration.evaluator(mavenSession, runnableProject, mojoExecution);
    }

    /**
     * The goal's parameters as the selected application declares them, not as the reactor root Maven configured this
     * mojo from when {@code mn:dev} runs from an aggregator.
     */
    private void applyRunnableProjectConfiguration() throws MojoExecutionException {
        try {
            RunnableProjectConfiguration.apply(this, newInstance(), mojoExecution, runnableEvaluator(), runnableProject, configurator);
        } catch (ComponentConfigurationException e) {
            throw new MojoExecutionException("Cannot apply the micronaut-maven-plugin configuration of " + runnableProject.getArtifactId() + ": " + e.getMessage(), e);
        }
    }

    /**
     * Checks the settings the launcher reads as enumerations before anything starts, the launcher's stack trace
     * being all a typo would otherwise get, and holds them as the launcher names them: it reads them ignoring case, so
     * that {@code BUILD_TOOL} would have it wait for a trigger this goal does not touch.
     *
     * @throws MojoExecutionException if a setting has an unknown value
     */
    protected void validateSettings() throws MojoExecutionException {
        strategy = oneOf("mn.dev.strategy", strategy, STRATEGIES);
        String override = compileModeOverride();
        if (override != null) {
            compile = oneOf(COMPILE_MODE_PROPERTY, override, COMPILE_MODES);
        } else {
            compile = oneOf("mn.dev.compile", compile, COMPILE_MODES);
        }
    }

    /**
     * The compile mode a system property of the launch names, which overrides the manifest's entry in the launcher:
     * the goal then follows it too, so that in build-tool mode it compiles and touches the trigger the launcher waits for.
     * The launch passes the JVM arguments and then the user properties, the last of which the JVM keeps, so a user
     * property wins over the JVM arguments here too.
     *
     * @return the mode, or null when no system property of the launch names one
     * @throws MojoExecutionException if the JVM arguments cannot be parsed
     */
    private String compileModeOverride() throws MojoExecutionException {
        String userProperty = mavenSession.getUserProperties().getProperty(COMPILE_MODE_PROPERTY);
        if (userProperty != null) {
            return userProperty;
        }
        String override = null;
        String prefix = "-D" + COMPILE_MODE_PROPERTY + "=";
        for (String argument : translateArguments(jvmArguments)) {
            if (argument.startsWith(prefix)) {
                override = argument.substring(prefix.length());
            }
        }
        return override;
    }

    /**
     * The valid value a setting names, as the launcher reads it: ignoring surrounding space and case, with {@code _} for {@code -}.
     *
     * @param property the setting's property
     * @param value the setting's value
     * @param valid the valid values
     * @return the valid value it names
     * @throws MojoExecutionException if it names none
     */
    protected static String oneOf(String property, String value, List<String> valid) throws MojoExecutionException {
        String normalized = value == null ? null : value.trim().replace('_', '-').toLowerCase(Locale.ROOT);
        if (!valid.contains(normalized)) {
            throw new MojoExecutionException("Unknown value '%s' for %s: the valid values are %s".formatted(value, property, String.join(", ", valid)));
        }
        return normalized;
    }

    /**
     * @return a new instance of this goal, holding the values its parameters start with
     */
    protected DevMojo newInstance() {
        return new DevMojo(mavenSession, toolchainManager, compilerService, executorService, repositorySystem, configurator);
    }

    /**
     * Resolves the processor path as Maven does: each path with the exclusions it declares, a path without a
     * version versioned by the runnable project's dependency management.
     *
     * @param paths the paths
     * @return the resolved processor path
     * @throws DependencyResolutionException if a path cannot be resolved
     */
    protected List<File> resolveProcessorPath(DevManifest.ProcessorPaths paths) throws DependencyResolutionException {
        CollectRequest request = new CollectRequest();
        request.setRepositories(runnableProject.getRemoteProjectRepositories());
        Map<String, String> managedVersions = new HashMap<>();
        if (runnableProject.getDependencyManagement() != null) {
            for (org.apache.maven.model.Dependency managed : runnableProject.getDependencyManagement().getDependencies()) {
                managedVersions.putIfAbsent(DevManifest.managementKey(managed.getGroupId(), managed.getArtifactId(), managed.getType(), managed.getClassifier()), managed.getVersion());
            }
            if (paths.managed()) {
                request.setManagedDependencies(runnableProject.getDependencyManagement().getDependencies().stream()
                    .map(DependencyResolutionService::mavenDependencyToAetherDependency)
                    .toList());
            }
        }
        for (Dependency dependency : paths.dependencies()) {
            org.eclipse.aether.artifact.Artifact artifact = dependency.getArtifact();
            if (artifact.getVersion() == null || artifact.getVersion().isEmpty()) {
                String version = managedVersions.get(DevManifest.managementKey(dependency));
                if (version == null) {
                    getLog().warn("No version for the processor path entry " + artifact.getGroupId() + ":" + artifact.getArtifactId() + ": it is left out");
                    continue;
                }
                dependency = dependency.setArtifact(artifact.setVersion(version));
            }
            request.addDependency(dependency);
        }
        DependencyRequest dependencyRequest = new DependencyRequest(request, DependencyFilterUtils.classpathFilter(JavaScopes.RUNTIME));
        DependencyResult result = repositorySystem.resolveDependencies(mavenSession.getRepositorySession(), dependencyRequest);
        return DependencyResolutionService.toClasspathFiles(result.getArtifactResults());
    }

    private MavenProject findRunnableProject() {
        MavenProject currentProject = mavenSession.getCurrentProject();
        if (hasMicronautMavenPlugin(currentProject)) {
            return currentProject;
        }
        List<MavenProject> projectsWithPlugin = mavenSession.getProjects().stream()
            .filter(MojoUtils::hasMicronautMavenPlugin)
            .toList();
        if (projectsWithPlugin.size() == 1) {
            getLog().info("Running project %s".formatted(projectsWithPlugin.get(0).getArtifactId()));
            return projectsWithPlugin.get(0);
        }
        throw new IllegalStateException("The Micronaut Maven Plugin is declared in the following projects: %s. Please specify the project to run with the -pl option."
            .formatted(projectsWithPlugin.stream().map(MavenProject::getArtifactId).toList()));
    }

    /**
     * Builds the manifest from the project model and the goal's settings.
     *
     * @param manifestDirectory the directory the manifest is written to
     * @return the manifest
     * @throws MojoExecutionException if it cannot be built
     */
    protected DevManifest buildManifest(Path manifestDirectory) throws MojoExecutionException {
        PluginParameterExpressionEvaluator evaluator = runnableEvaluator();
        List<MavenProject> reactor = reactorDependencies();
        List<File> runtimeClasspath = new ArrayList<>(files(runtimeDependencies()));
        runtimeClasspath.addAll(controlPanelClasspath());
        List<File> compileClasspath = files(withoutReloadable(compilerService.resolveDependencies(runnableProject, false, JavaScopes.PROVIDED, JavaScopes.COMPILE), reactor));
        List<File> processorPath;
        try {
            DevManifest.ProcessorPaths paths = DevManifest.processorPaths(runnableProject, evaluator, artifactTypes());
            processorPath = paths.dependencies().isEmpty() ? List.of() : resolveProcessorPath(paths);
        } catch (Exception e) {
            throw new MojoExecutionException("Cannot resolve the annotation processor path: " + e.getMessage(), e);
        }
        String main = mainClass != null ? mainClass : runnableProject.getProperties().getProperty("exec.mainClass");
        if (main == null && requiresMainClass()) {
            throw new MojoExecutionException("No main class: set exec.mainClass or the mainClass parameter");
        }
        List<String> retained = retain == null || retain.isBlank() ? List.of() : Arrays.stream(retain.split(",")).map(String::trim).filter(s -> !s.isEmpty()).toList();
        DevManifest.Settings settings = new DevManifest.Settings(main, strategy, compile, incremental, retained, liveReloadPort(), liveReloadInjectScript);
        DevManifest manifest = DevManifest.of(runnableProject, reactor, settings, runtimeClasspath, compileClasspath, processorPath, evaluator, manifestDirectory);
        return launcherBindsServer() ? manifest.withBindLoopback(bindLoopback) : manifest;
    }

    /**
     * Whether the launcher binds the application's HTTP server, which the {@code bindLoopback} parameter applies to.
     *
     * @return true, since the application runs
     */
    protected boolean launcherBindsServer() {
        return true;
    }

    /**
     * The port the LiveReload server listens on.
     *
     * @return the {@code liveReloadPort} parameter
     */
    protected int liveReloadPort() {
        return liveReloadPort;
    }

    /**
     * Whether the launch needs the application's main class.
     *
     * @return true, since the application runs
     */
    protected boolean requiresMainClass() {
        return true;
    }

    /**
     * Waits for the launcher to exit, and starts it again whenever it exits because its generation budget is spent,
     * as it asks whoever started it to: the new process starts from the classes the last change compiled.
     *
     * @param started the launcher's process
     * @param launch what starts it again
     * @return the status of the last process
     */
    private int awaitExit(Process started, ProcessBuilder launch) throws IOException, InterruptedException {
        int exit = started.waitFor();
        while (exit == RELAUNCH_STATUS && !stopping) {
            getLog().info("The development runtime spent its generation budget, micronaut.dev.max-generations: launching it again");
            Process relaunched = launch.start();
            process.set(relaunched);
            // the shutdown hook may have run while the old process was still the one it could stop
            if (stopping) {
                killProcess();
            }
            exit = relaunched.waitFor();
        }
        return exit;
    }

    /**
     * The JVM arguments this goal adds, ahead of {@code jvmArguments}, which can override them.
     *
     * @return the arguments, none for {@code mn:dev}
     */
    protected List<String> goalJvmArguments() {
        return List.of();
    }

    private List<String> launchArguments(Path manifestFile) throws MojoExecutionException, DependencyResolutionException {
        List<ArtifactResult> launcherResults = dependencyResolutionService.artifactResultsFor(launcherArtifacts().stream(), true);
        List<File> launcher = DependencyResolutionService.toClasspathFiles(launcherResults);
        // the launcher itself, not merely any of the artifacts: one with a version of its own resolves without it
        org.eclipse.aether.artifact.Artifact launcherArtifact = launcherResults.stream()
            .map(ArtifactResult::getArtifact)
            .filter(artifact -> LAUNCHER_GROUP.equals(artifact.getGroupId()) && LAUNCHER_ARTIFACT.equals(artifact.getArtifactId()))
            .findFirst()
            .orElse(null);
        if (launcherArtifact == null) {
            throw new MojoExecutionException("Cannot resolve " + LAUNCHER_GROUP + ":" + LAUNCHER_ARTIFACT + ": development mode needs Micronaut Core 5.3 or later in the dependency management");
        }
        List<File> runtime = files(runtimeDependencies());
        // the runtime classpath, then what of the Control Panel, the launcher and the test resources client it does not hold already
        List<String> classpath = Stream.of(runtime, controlPanelClasspath(), launcher, testResourcesClient())
            .flatMap(List::stream)
            .map(File::getAbsolutePath)
            .distinct()
            .toList();
        List<String> translatedJvmArguments = translateArguments(jvmArguments);
        List<String> args = new ArrayList<>();
        args.add(javaExecutable);
        if (debug) {
            args.add("-agentlib:jdwp=transport=dt_socket,server=y,suspend=" + (debugSuspend ? "y" : "n") + ",address=" + debugHost + ":" + debugPort);
        }
        addTestResourcesArguments(args);
        // before the user's arguments, which can override them
        args.addAll(goalJvmArguments());
        args.addAll(translatedJvmArguments);
        mavenSession.getUserProperties().forEach((key, value) -> args.add("-D" + key + "=" + value));
        // JNA loads its library for the native macOS watch service, which the JVM warns about otherwise
        if (isMac()) {
            args.add("--enable-native-access=ALL-UNNAMED");
        }
        // the launcher as the JVM's agent, for the method-body fast path
        args.add("-javaagent:" + launcherArtifact.getFile().getAbsolutePath());
        // through an argument file, as a long classpath would exceed the command line's limit on Windows
        Path argumentFile = manifestFile.resolveSibling(LAUNCHER_ARGUMENT_FILE);
        try {
            Files.write(argumentFile, List.of("-classpath", quoteArgument(String.join(File.pathSeparator, classpath))), StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new MojoExecutionException("Cannot write " + argumentFile + ": " + e.getMessage(), e);
        }
        args.add("@" + argumentFile);
        args.add(LAUNCHER_MAIN_CLASS);
        args.add("--manifest");
        args.add(manifestFile.toString());
        args.addAll(translateArguments(appArguments));
        return args;
    }

    /**
     * An argument of a Java argument file: in double quotes, in which a backslash escapes the next character, so that
     * a Windows path keeps its separators and a path with spaces is one argument.
     *
     * @param argument the argument
     * @return the quoted argument
     */
    static String quoteArgument(String argument) {
        return '"' + argument.replace("\\", "\\\\").replace("\"", "\\\"") + '"';
    }

    /**
     * @return the session's artifact types, which map the {@code type} of a processor path to its artifact
     */
    protected ArtifactTypeRegistry artifactTypes() {
        return mavenSession.getRepositorySession().getArtifactTypeRegistry();
    }

    /**
     * The artifacts the launcher's JVM runs with beside the runtime classpath, versioned by the dependency
     * management when they name no version.
     *
     * @return the launcher, and the LiveReload module when enabled
     */
    protected List<org.eclipse.aether.artifact.Artifact> launcherArtifacts() {
        List<org.eclipse.aether.artifact.Artifact> artifacts = new ArrayList<>();
        // versioned by the dependency management, the platform BOM the parent imports
        artifacts.add(new DefaultArtifact(LAUNCHER_GROUP, LAUNCHER_ARTIFACT, "jar", ""));
        if (liveReload) {
            artifacts.add(new DefaultArtifact(LAUNCHER_GROUP, LIVERELOAD_ARTIFACT, "jar", ""));
        }
        // FSEvents through JNA, which the launcher uses when it finds it: without it, macOS has only polling
        if (isMac()) {
            artifacts.add(new DefaultArtifact(LAUNCHER_GROUP, MAC_WATCH_ARTIFACT, "jar", ""));
        }
        return artifacts;
    }

    /**
     * Whether Micronaut Control Panel is added to the development runtime.
     *
     * @return the {@code controlPanel} parameter
     */
    protected boolean controlPanelEnabled() {
        return controlPanel;
    }

    /**
     * The Control Panel the development runtime adds, resolved once: the modules {@link ControlPanel#modules(java.util.Collection)}
     * infers from the runtime classpath, each with what it brings that the runtime classpath does not hold, so that the
     * application's versions win, versioned by the runnable project's dependency management, the Micronaut platform BOM;
     * then the directory holding {@link ControlPanel#PROPERTIES_RESOURCE}, the settings at the lowest precedence. A
     * Control Panel module that is not versioned or not published, such as the testing panels before their release,
     * is left out; any other resolution failure fails the goal. When the Control Panel is off, the directory is removed.
     *
     * @return the files to add to the runtime classpath
     * @throws MojoExecutionException if the modules cannot be resolved or the settings cannot be written
     */
    private List<File> controlPanelClasspath() throws MojoExecutionException {
        if (controlPanelClasspath != null) {
            return controlPanelClasspath;
        }
        Set<String> present = runtimeModuleKeys();
        ControlPanel.Additions additions = new ControlPanel.Additions(runtimeArtifactKeys());
        if (controlPanelEnabled() && platformSupportsControlPanel()) {
            for (String module : ControlPanel.modules(present)) {
                addControlPanelModule(module, additions);
            }
        }
        List<File> files = new ArrayList<>(additions.files());
        Path resources = manifestDirectory().resolve(ControlPanel.RESOURCES_DIRECTORY_NAME);
        updateControlPanelSettings(resources, additions.active(), present);
        if (additions.active()) {
            files.add(resources.toFile());
        }
        if (!additions.added().isEmpty()) {
            getLog().info("Adding Micronaut Control Panel to the development runtime: " + additions.added() + " (disable it with mn.dev.controlPanel=false)");
        }
        controlPanelClasspath = files;
        return controlPanelClasspath;
    }

    /**
     * @return the {@code group:artifact} keys of the main JARs of the runtime classpath, the modules it holds: a
     * {@code tests} JAR or a POM alone does not hold its module
     */
    private Set<String> runtimeModuleKeys() {
        Set<String> keys = new LinkedHashSet<>();
        for (Dependency dependency : runtimeDependencies()) {
            org.eclipse.aether.artifact.Artifact artifact = dependency.getArtifact();
            if ("jar".equals(artifact.getExtension()) && (artifact.getClassifier() == null || artifact.getClassifier().isEmpty())) {
                keys.add(artifact.getGroupId() + ":" + artifact.getArtifactId());
            }
        }
        return keys;
    }

    /**
     * @return the {@link ControlPanel#artifactKey(org.eclipse.aether.artifact.Artifact) keys} of the artifacts of the
     * runtime classpath, which Control Panel does not add again
     */
    private Set<String> runtimeArtifactKeys() {
        Set<String> keys = new LinkedHashSet<>();
        for (Dependency dependency : runtimeDependencies()) {
            keys.add(ControlPanel.artifactKey(dependency.getArtifact()));
        }
        return keys;
    }

    /**
     * Adds a Control Panel module, unless the runtime classpath holds it already. One that is not published or not
     * versioned by the dependency management is left out, and one line says so.
     *
     * @param module the artifact id of the module
     * @param additions what the runtime adds so far
     * @throws MojoExecutionException if the module cannot be resolved for any other reason
     */
    private void addControlPanelModule(String module, ControlPanel.Additions additions) throws MojoExecutionException {
        if (additions.holds(module)) {
            return;
        }
        String key = ControlPanel.GROUP + ":" + module;
        try {
            List<ArtifactResult> results = dependencyResolutionService.artifactResultsFor(Stream.of(new DefaultArtifact(ControlPanel.GROUP, module, "jar", "")), true);
            if (!additions.add(module, results)) {
                getLog().info("Micronaut Control Panel module " + key + " is not versioned by the dependency management: development mode runs without it");
            }
        } catch (DependencyResolutionException e) {
            if (!ControlPanel.isMissingControlPanelArtifact(e)) {
                throw new MojoExecutionException("Cannot resolve the Micronaut Control Panel module " + key + " (disable it with mn.dev.controlPanel=false): " + e.getMessage(), e);
            }
            getLog().info("Micronaut Control Panel module " + key + " is not published: development mode runs without it");
        }
    }

    /**
     * Writes the Control Panel's settings when it is active, and removes those of an earlier run when it is not.
     *
     * @param resources the directory of the settings
     * @param active whether the development runtime has a Control Panel
     * @param present the {@code group:artifact} keys of the runtime classpath
     * @throws MojoExecutionException if the settings cannot be written or removed
     */
    private static void updateControlPanelSettings(Path resources, boolean active, Set<String> present) throws MojoExecutionException {
        try {
            if (active) {
                ControlPanel.writeResources(resources, present);
            } else {
                ControlPanel.deleteResources(resources);
            }
        } catch (IOException e) {
            throw new MojoExecutionException("Cannot write the Micronaut Control Panel settings to " + resources + ": " + e.getMessage(), e);
        }
    }

    /**
     * Whether the runnable project builds with a Micronaut platform Control Panel is added for: Control Panel requires
     * Micronaut Platform {@value ControlPanel#MINIMUM_PLATFORM_VERSION} or later. Otherwise one line says why it is
     * left out.
     *
     * @return whether the platform is {@value ControlPanel#MINIMUM_PLATFORM_VERSION} or later
     */
    private boolean platformSupportsControlPanel() {
        Optional<String> version = ControlPanel.platformVersion(runnableProject());
        if (version.isPresent() && ControlPanel.isSupportedPlatform(version.get())) {
            return true;
        }
        getLog().warn("Micronaut Control Panel requires Micronaut Platform " + ControlPanel.MINIMUM_PLATFORM_VERSION
            + " or later; not adding it (the build uses " + version.orElse("no Micronaut Platform") + ")");
        return false;
    }

    /**
     * The Test Resources client, which resolves the application's properties through the server, when Test Resources
     * is enabled and the runtime classpath lacks it: an application that declares it, usually in the
     * {@code provided} scope, launches with its own. It is resolved at the version of the server, and only the
     * modules the runtime classpath does not hold are added, so that the application's versions win.
     *
     * @return the client and the modules it brings, none when it is not needed
     * @throws DependencyResolutionException if the client cannot be resolved
     */
    private List<File> testResourcesClient() throws DependencyResolutionException {
        if (!testResourcesEnabled) {
            return List.of();
        }
        // an artifact is present by its identity without the version: a classified JAR, such as a module's tests,
        // does not stand for its main JAR
        Set<String> present = new HashSet<>();
        for (Dependency dependency : runtimeDependencies()) {
            present.add(versionlessKey(dependency.getArtifact()));
        }
        String client = DependencyResolutionService.TEST_RESOURCES_GROUP + ":" + TEST_RESOURCES_CLIENT;
        String version = testResourcesVersion == null ? "" : testResourcesVersion;
        var clientArtifact = new DefaultArtifact(DependencyResolutionService.TEST_RESOURCES_GROUP, TEST_RESOURCES_CLIENT, "jar", version);
        if (present.contains(versionlessKey(clientArtifact))) {
            return List.of();
        }
        List<ArtifactResult> results = dependencyResolutionService.artifactResultsFor(Stream.of(clientArtifact), true);
        List<File> files = new ArrayList<>();
        for (ArtifactResult result : results) {
            org.eclipse.aether.artifact.Artifact artifact = result.getArtifact();
            if (artifact != null && artifact.getFile() != null && !present.contains(versionlessKey(artifact))) {
                files.add(artifact.getFile());
            }
        }
        getLog().info("Adding " + client + (version.isEmpty() ? "" : ":" + version) + " to the launch classpath: Test Resources is enabled and the application does not declare the client");
        return files;
    }

    /**
     * The identity of an artifact without its version: group, artifact, extension and classifier.
     *
     * @param artifact the artifact
     * @return the key
     */
    static String versionlessKey(org.eclipse.aether.artifact.Artifact artifact) {
        return artifact.getGroupId() + ":" + artifact.getArtifactId() + ":" + artifact.getExtension() + ":" + artifact.getClassifier();
    }

    private static boolean isMac() {
        return System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("mac");
    }

    private void addTestResourcesArguments(List<String> args) {
        if (testResourcesEnabled) {
            Path settingsDirectory = shared
                ? ServerUtils.getDefaultSharedSettingsPath(sharedServerNamespace)
                : AbstractTestResourcesMojo.serverSettingsDirectoryOf(Path.of(runnableProject.getBuild().getDirectory()));
            Optional<ServerSettings> serverSettings = ServerUtils.readServerSettings(settingsDirectory);
            serverSettings.ifPresent(settings -> new TestResourcesHelperAccess().helper().computeSystemProperties(settings)
                .forEach((key, value) -> args.add("-D" + key + "=" + value)));
        }
    }

    private boolean isBuildToolMode() {
        return "build-tool".equals(compile);
    }

    /**
     * In build-tool mode: the sources of the reactor are watched, a change compiles the project through
     * Maven, as {@code mn:run} does, and the trigger the launcher watches is touched once the compilation
     * finished, so that it applies the new classes. The watcher lives until the goal finishes.
     *
     * @return the watcher, or null when there is nothing to watch
     */
    private BuildToolWatcher watchAndCompile(Path trigger) throws IOException {
        List<Path> paths = new ArrayList<>();
        for (MavenProject project : compiledProjects()) {
            // the roots as configured, a build-helper or a custom resource directory included
            for (String root : watchedRoots(project)) {
                Path directory = Path.of(root);
                if (Files.isDirectory(directory)) {
                    paths.add(directory);
                }
            }
        }
        if (paths.isEmpty()) {
            return null;
        }
        BuildToolWatcher watcher = BuildToolWatcher.start(paths, QUIET_PERIOD_MILLIS, () -> compileAndTouch(trigger));
        getLog().info("👀 Watching for changes in " + paths.stream().map(path -> runnableProject.getBasedir().toPath().relativize(path).toString()).toList());
        return watcher;
    }

    /**
     * The roots watched in build-tool mode for a reactor project.
     *
     * @param project the project
     * @return its source and resource roots, which may not exist
     */
    protected List<String> watchedRoots(MavenProject project) {
        return DevManifest.sourceRoots(project);
    }

    /**
     * The goal that compiles the project in build-tool mode.
     *
     * @return {@code compile}
     */
    protected String buildToolGoal() {
        return "compile";
    }

    /**
     * Whether a build-tool mode compilation writes the test output too, whose lock it then takes as well.
     *
     * @return false, {@code compile} writes the application's output only
     */
    protected boolean compilesTests() {
        return false;
    }

    private void compileAndTouch(Path trigger) {
        if (finished) {
            return;
        }
        // the invocation's exit code, not merely its return: a compiler error is a normal result of the invoker
        boolean compiled;
        try {
            MavenProject root = executionRoot();
            InvocationResult result;
            // the projects the application is built from, as the build selected them: one it left out stays the JAR
            // the application runs with, rather than its checkout, whose API may differ
            List<MavenProject> projects = compiledProjects();
            // the launcher of mn:test or mn:dev running beside this goal compiles into the same outputs, and another
            // goal's compilation of the same projects too: never at once, the outputs of every project compiled locked
            List<Path> lockFiles = new ArrayList<>();
            for (MavenProject project : projects) {
                lockFiles.addAll(OutputLock.files(project, compilesTests()));
            }
            try (OutputLock.Hold hold = OutputLock.lock(lockFiles, getLog()::info)) {
                result = executorService.invokeGoals(root, projects, buildToolGoal());
            }
            compiled = result.getExitCode() == 0 && result.getExecutionException() == null;
            if (!compiled) {
                getLog().warn("The compilation failed: the running application keeps the previous classes");
            }
        } catch (Exception e) {
            if (!finished) {
                getLog().warn("Cannot compile the project: " + e.getMessage());
            }
            compiled = false;
        }
        if (compiled && !finished) {
            try {
                Files.createDirectories(trigger.getParent());
                Files.writeString(trigger, String.valueOf(System.currentTimeMillis()), StandardCharsets.UTF_8);
            } catch (IOException e) {
                getLog().warn("Cannot touch " + trigger + ": " + e.getMessage());
            }
        }
    }

    /**
     * The project whose POM the build was started from: its reactor holds the runnable project and what it depends
     * on, whereas the top level project of the session is the first selected project when {@code -pl} leaves the
     * execution root out.
     */
    private MavenProject executionRoot() {
        return mavenSession.getAllProjects().stream()
            .filter(MavenProject::isExecutionRoot)
            .findFirst()
            .orElseGet(mavenSession::getTopLevelProject);
    }

    /**
     * The projects a change compiles and the watcher watches: the reloadable ones, and the projects of the session the
     * runnable project is built after, transitively, as the reactor's dependency graph has them. A module that only a
     * dependency's {@code provided} scope needs is not among the application's artifacts, yet the compilation of that
     * dependency needs it: without {@code -am}, a module the invocation does not name is resolved from the repository,
     * where it may not be installed.
     *
     * @return the projects, in the order of the session
     */
    private List<MavenProject> compiledProjects() {
        ProjectDependencyGraph graph = mavenSession.getProjectDependencyGraph();
        Set<MavenProject> upstream = graph == null ? Set.of() : new HashSet<>(graph.getUpstreamProjects(runnableProject, true));
        return mavenSession.getProjects().stream()
            .filter(project -> upstream.contains(project) || isDependencyOfRunnableProject(project))
            .toList();
    }

    /**
     * The projects whose outputs are reloadable: the runnable one and the projects of the session it depends on,
     * transitively, at the version it resolved. The session's projects are those the build selected, as Maven's
     * reactor resolves them: with {@code -pl app}, a module left out is resolved from the repository, as a JAR.
     *
     * @return the projects
     */
    protected List<MavenProject> reactorDependencies() {
        return mavenSession.getProjects().stream().filter(this::isDependencyOfRunnableProject).toList();
    }

    /**
     * Whether a project is the runnable one or among what it depends on, transitively: the resolved artifacts hold
     * the whole closure.
     */
    private boolean isDependencyOfRunnableProject(MavenProject mavenProject) {
        return mavenProject.equals(runnableProject) || runnableProject.getArtifacts().stream()
            .anyMatch(artifact -> isProjectArtifact(mavenProject, artifact.getGroupId(), artifact.getArtifactId(), artifact.getBaseVersion()));
    }

    /**
     * Whether an artifact is a project's, at the version the project builds.
     *
     * @param project the project
     * @param groupId the artifact's group
     * @param artifactId the artifact's id
     * @param baseVersion the artifact's base version
     * @return whether the artifact is the project's
     */
    protected static boolean isProjectArtifact(MavenProject project, String groupId, String artifactId, String baseVersion) {
        return project.getGroupId().equals(groupId) && project.getArtifactId().equals(artifactId) && project.getVersion().equals(baseVersion);
    }

    /**
     * Resolved dependencies without the main artifacts of the reloadable projects, whose outputs the launcher reads
     * from the reloadable tier. An artifact with a classifier, such as a test-jar, stays unless the manifest supplies
     * its output too.
     */
    private List<Dependency> withoutReloadable(List<Dependency> dependencies, List<MavenProject> reloadable) {
        return dependencies.stream()
            .filter(dependency -> !isSuppliedOutput(dependency.getArtifact(), reloadable))
            .toList();
    }

    /**
     * Whether the manifest supplies the output an artifact of the classpath holds: the main artifact of a reloadable
     * project.
     *
     * @param artifact the artifact
     * @param reloadable the reloadable projects
     * @return whether the classpath leaves the artifact out
     */
    protected boolean isSuppliedOutput(org.eclipse.aether.artifact.Artifact artifact, List<MavenProject> reloadable) {
        return (artifact.getClassifier() == null || artifact.getClassifier().isEmpty())
            && reloadable.stream().anyMatch(project -> isProjectArtifact(project, artifact.getGroupId(), artifact.getArtifactId(), artifact.getBaseVersion()));
    }

    /**
     * The files of resolved dependencies.
     *
     * @param dependencies the dependencies
     * @return their files
     */
    protected static List<File> files(List<Dependency> dependencies) {
        List<File> files = new ArrayList<>(dependencies.size());
        for (Dependency dependency : dependencies) {
            File file = dependency.getArtifact().getFile();
            if (file != null) {
                files.add(file);
            }
        }
        return files;
    }

    private static List<String> translateArguments(String arguments) throws MojoExecutionException {
        if (arguments == null || arguments.isBlank()) {
            return List.of();
        }
        try {
            return Arrays.asList(CommandLineUtils.translateCommandline(arguments));
        } catch (Exception e) {
            throw new MojoExecutionException("Cannot parse the arguments: " + arguments, e);
        }
    }

    private static void removeShutdownHook(Thread shutdownHook) {
        if (shutdownHook != null) {
            try {
                Runtime.getRuntime().removeShutdownHook(shutdownHook);
            } catch (IllegalStateException _) {
                // the JVM is shutting down: the hook runs
            }
        }
    }

    private void killProcess() {
        Process running = process.get();
        if (running != null && running.isAlive()) {
            running.destroy();
            try {
                running.waitFor();
            } catch (InterruptedException _) {
                running.destroyForcibly();
                Thread.currentThread().interrupt();
            }
        }
    }

    /**
     * The test resources server of the run, started before the launch and stopped after it.
     */
    private final class TestResourcesHelperAccess {
        private final io.micronaut.maven.testresources.TestResourcesHelper helper = new io.micronaut.maven.testresources.TestResourcesHelper(
            testResourcesEnabled, shared, new File(runnableProject.getBuild().getDirectory()), explicitPort, clientTimeout, serverIdleTimeoutMinutes, runnableProject, mavenSession,
            dependencyResolutionService, toolchainManager, testResourcesVersion, classpathInference, testResourcesDependencies,
            sharedServerNamespace, debugServer, false, testResourcesSystemProperties);

        io.micronaut.maven.testresources.TestResourcesHelper helper() {
            return helper;
        }

        void start() throws MojoExecutionException {
            helper.start();
        }

        void stop() throws MojoExecutionException {
            helper.stop(true);
        }
    }
}
