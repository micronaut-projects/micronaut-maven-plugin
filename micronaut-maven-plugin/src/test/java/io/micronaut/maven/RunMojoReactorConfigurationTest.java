package io.micronaut.maven;

import io.micronaut.maven.services.CompilerService;
import io.micronaut.maven.services.DependencyResolutionService;
import io.micronaut.maven.services.ExecutorService;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.model.Dependency;
import org.apache.maven.model.Plugin;
import org.apache.maven.model.PluginExecution;
import org.apache.maven.plugin.BuildPluginManager;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.descriptor.MojoDescriptor;
import org.apache.maven.plugin.descriptor.Parameter;
import org.apache.maven.plugin.descriptor.PluginDescriptor;
import org.apache.maven.plugin.logging.SystemStreamLog;
import org.apache.maven.project.MavenProject;
import org.apache.maven.project.ProjectBuilder;
import org.apache.maven.toolchain.ToolchainManager;
import org.codehaus.plexus.classworlds.ClassWorld;
import org.codehaus.plexus.component.configurator.BasicComponentConfigurator;
import org.codehaus.plexus.configuration.xml.XmlPlexusConfiguration;
import org.codehaus.plexus.util.xml.Xpp3Dom;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.File;
import java.lang.reflect.Field;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Properties;

import static io.micronaut.maven.core.MojoUtils.THIS_PLUGIN;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * {@code mn:run} from a reactor root configures itself as the application it selects declares it.
 */
class RunMojoReactorConfigurationTest {

    private static final String ENABLED = "micronaut.test.resources.enabled";

    @TempDir
    Path tempDir;

    @Test
    void anApplicationThatEnablesTestResourcesItselfRunsWithThem() throws Exception {
        MavenProject root = project("root", Map.of());
        Xpp3Dom configuration = new Xpp3Dom("configuration");
        configuration.addChild(dependencies("resolver"));
        MavenProject app = project("app", Map.of(ENABLED, "true"));
        app.getBuild().addPlugin(thisPlugin(configuration, null));
        // as Maven configured the goal from the root, which does not enable Test Resources
        RunMojo mojo = mojo(root, app, new Properties());
        set(mojo, "testResourcesEnabled", false);
        set(mojo, "buildDirectory", new File(root.getBuild().getDirectory()));

        mojo.initialize();

        assertTrue((Boolean) get(mojo, "testResourcesEnabled"));
        assertEquals(new File(app.getBuild().getDirectory()), get(mojo, "buildDirectory"));
        List<?> testResourcesDependencies = (List<?>) get(mojo, "testResourcesDependencies");
        assertEquals(1, testResourcesDependencies.size());
        assertEquals("resolver", ((Dependency) testResourcesDependencies.get(0)).getArtifactId());
    }

    @Test
    void theTestResourcesServiceResolvesWithTheApplicationsDependencyManagement() throws Exception {
        MavenProject root = project("root", Map.of());
        MavenProject app = project("app", Map.of(ENABLED, "true"));
        app.getBuild().addPlugin(thisPlugin(new Xpp3Dom("configuration"), null));
        RunMojo mojo = mojo(root, app, new Properties());
        DependencyResolutionService rootResolution = (DependencyResolutionService) get(mojo, "dependencyResolutionService");
        // a resolver whose version only the application's BOM manages is found by the application's resolution only
        DependencyResolutionService appResolution = mock(DependencyResolutionService.class);
        when(rootResolution.forProject(app)).thenReturn(appResolution);

        mojo.initialize();

        Object helper = get(mojo, "testResourcesHelper");
        Field field = helper.getClass().getDeclaredField("dependencyResolutionService");
        field.setAccessible(true);
        assertSame(appResolution, field.get(helper));
    }

    @Test
    void anApplicationThatDisablesTestResourcesRunsWithoutThemWhenTheRootEnablesThem() throws Exception {
        MavenProject root = project("root", Map.of(ENABLED, "true"));
        MavenProject app = project("app", Map.of(ENABLED, "false"));
        app.getBuild().addPlugin(thisPlugin(null, null));
        // as Maven configured the goal from the root, which enables Test Resources
        RunMojo mojo = mojo(root, app, new Properties());
        set(mojo, "testResourcesEnabled", true);

        mojo.initialize();

        assertFalse((Boolean) get(mojo, "testResourcesEnabled"));
    }

    @Test
    void aSettingResolvedOnlyInTheRootDoesNotRemain() throws Exception {
        MavenProject root = project("root", Map.of("mn.jvmArgs", "-Xmx1g"));
        MavenProject app = project("app", Map.of());
        app.getBuild().addPlugin(thisPlugin(null, null));
        // as Maven configured the goal from the root, an aggregator the application does not inherit from
        RunMojo mojo = mojo(root, app, new Properties());
        set(mojo, "jvmArguments", "-Xmx1g");

        mojo.initialize();

        assertNull(get(mojo, "jvmArguments"));
    }

    @Test
    void theCommandLineStillWins() throws Exception {
        MavenProject root = project("root", Map.of());
        MavenProject app = project("app", Map.of(ENABLED, "false"));
        app.getBuild().addPlugin(thisPlugin(null, null));
        var userProperties = new Properties();
        userProperties.setProperty(ENABLED, "true");
        RunMojo mojo = mojo(root, app, userProperties);

        mojo.initialize();

        assertTrue((Boolean) get(mojo, "testResourcesEnabled"));
    }

    @Test
    void theDefaultCliExecutionIsMergedOverThePluginConfigurationAndOtherGoalsSettingsAreLeftOut() {
        Xpp3Dom pluginConfiguration = new Xpp3Dom("configuration");
        pluginConfiguration.addChild(value("testResourcesEnabled", "false"));
        pluginConfiguration.addChild(value("shared", "true"));
        pluginConfiguration.addChild(value("appArguments", "--plugin"));
        Xpp3Dom executionConfiguration = new Xpp3Dom("configuration");
        executionConfiguration.addChild(value("testResourcesEnabled", "true"));
        MavenProject app = project("app", Map.of());
        app.getBuild().addPlugin(thisPlugin(pluginConfiguration, executionConfiguration));
        effective(app);

        Xpp3Dom configuration = RunnableProjectConfiguration.declaredConfiguration(app, descriptor(), null);

        assertEquals("true", configuration.getChild("testResourcesEnabled").getValue());
        assertEquals("true", configuration.getChild("shared").getValue());
        // appArguments is not a parameter of the descriptor here: another goal's setting
        assertNull(configuration.getChild("appArguments"));
    }

    @Test
    void theExecutionNamedOnTheCommandLineIsTheOneApplied() {
        Xpp3Dom pluginConfiguration = new Xpp3Dom("configuration");
        pluginConfiguration.addChild(value("shared", "true"));
        MavenProject app = project("app", Map.of());
        Plugin plugin = thisPlugin(pluginConfiguration, configuration(value("testResourcesEnabled", "false")));
        var dev = new PluginExecution();
        dev.setId("dev");
        dev.setConfiguration(configuration(value("testResourcesEnabled", "true")));
        plugin.addExecution(dev);
        app.getBuild().addPlugin(plugin);
        effective(app);

        Xpp3Dom configuration = RunnableProjectConfiguration.declaredConfiguration(app, descriptor(), "dev");

        assertEquals("true", configuration.getChild("testResourcesEnabled").getValue(), "mn:run@dev applies the dev execution, not default-cli");
        assertEquals("true", configuration.getChild("shared").getValue());
        // an execution the project does not declare: the plugin-level configuration
        assertNull(RunnableProjectConfiguration.declaredConfiguration(app, descriptor(), "other").getChild("testResourcesEnabled"));
    }

    @Test
    void aListTheExecutionAppendsToHoldsThePluginLevelEntriesOnce() {
        Xpp3Dom pluginConfiguration = configuration(dependencies("plugin-level"));
        Xpp3Dom appended = dependencies("execution");
        appended.setAttribute("combine.children", "append");
        MavenProject app = project("app", Map.of());
        app.getBuild().addPlugin(thisPlugin(pluginConfiguration, configuration(appended)));
        effective(app);

        Xpp3Dom configuration = RunnableProjectConfiguration.declaredConfiguration(app, descriptor(), null);

        List<String> artifactIds = java.util.Arrays.stream(configuration.getChild("testResourcesDependencies").getChildren())
            .map(dependency -> dependency.getChild("artifactId").getValue())
            .toList();
        assertEquals(List.of("plugin-level", "execution"), artifactIds);
    }

    @Test
    void withoutAConfiguratorTheGoalKeepsWhatMavenConfigured() throws Exception {
        MavenProject root = project("root", Map.of(ENABLED, "true"));
        MavenProject app = project("app", Map.of(ENABLED, "false"));
        app.getBuild().addPlugin(thisPlugin(null, null));
        RunMojo mojo = mojo(root, app, new Properties(), false);
        set(mojo, "testResourcesEnabled", true);

        mojo.initialize();

        assertTrue((Boolean) get(mojo, "testResourcesEnabled"));
    }

    @Test
    void aConfigurationTheGoalCannotTakeFailsNamingTheApplication() throws Exception {
        MavenProject root = project("root", Map.of());
        Xpp3Dom dependencies = dependencies("resolver");
        dependencies.getChild("dependency").addChild(value("unknown", "x"));
        MavenProject app = project("app", Map.of());
        app.getBuild().addPlugin(thisPlugin(configuration(dependencies), null));
        RunMojo mojo = mojo(root, app, new Properties());

        IllegalStateException failure = assertThrows(IllegalStateException.class, mojo::initialize);

        assertTrue(failure.getMessage().startsWith("Cannot apply the micronaut-maven-plugin configuration of app: "), failure.getMessage());
    }

    @Test
    void onlyTheEditableParametersOfTheGoalsFieldsAreReset() throws Exception {
        MavenProject root = project("root", Map.of());
        MavenProject app = project("app", Map.of());
        app.getBuild().addPlugin(thisPlugin(null, null));
        // a descriptor without the goal's configuration in plugin.xml, and parameters that are no field to reset
        var descriptor = new MojoDescriptor();
        descriptor.setGoal("run");
        descriptor.setPluginDescriptor(pluginDescriptor());
        Parameter readOnly = parameter("mojoExecution", MojoExecution.class.getName(), null, null);
        readOnly.setEditable(false);
        descriptor.addParameter(readOnly);
        descriptor.addParameter(parameter("notAField", String.class.getName(), null, null));
        descriptor.addParameter(parameter("MN_APP_ARGS", String.class.getName(), null, null));
        descriptor.addParameter(parameter("jvmArguments", String.class.getName(), null, null));
        RunMojo mojo = mojo(root, app, new Properties());
        MojoExecution execution = new MojoExecution(descriptor);
        set(mojo, "mojoExecution", execution);
        set(mojo, "jvmArguments", "-Xmx1g");

        mojo.initialize();

        assertNull(get(mojo, "jvmArguments"));
        assertSame(execution, get(mojo, "mojoExecution"));
        assertEquals("mn.appArgs", RunMojo.MN_APP_ARGS);

        // and a goal without parameters resets nothing
        var bare = new MojoDescriptor();
        bare.setGoal("run");
        bare.setPluginDescriptor(pluginDescriptor());
        RunMojo other = mojo(root, app, new Properties());
        set(other, "mojoExecution", new MojoExecution(bare));
        set(other, "jvmArguments", "-Xmx1g");

        other.initialize();

        assertEquals("-Xmx1g", get(other, "jvmArguments"));
    }

    @Test
    void anApplicationWithoutThePluginOrWithAnEmptyExecutionDeclaresNothingAndAnAliasIsAParameter() {
        assertEquals(0, RunnableProjectConfiguration.declaredConfiguration(project("app", Map.of()), descriptor(), null).getChildCount());

        MavenProject app = project("app", Map.of());
        Plugin plugin = thisPlugin(configuration(value("testResourcesOn", "true"), value("other", "x")), null);
        var empty = new PluginExecution();
        empty.setId("default-cli");
        plugin.addExecution(empty);
        app.getBuild().addPlugin(plugin);
        MojoDescriptor descriptor = descriptor();
        descriptor.getParameterMap().get("testResourcesEnabled").setAlias("testResourcesOn");

        Xpp3Dom configuration = RunnableProjectConfiguration.declaredConfiguration(app, descriptor, null);

        // the execution declares no configuration: the plugin-level one
        assertEquals("true", configuration.getChild("testResourcesOn").getValue());
        assertNull(configuration.getChild("other"));
    }

    /**
     * Expands the plugin-level configuration into the executions, as Maven's model builder does for the effective model.
     */
    private static void effective(MavenProject project) {
        new org.apache.maven.model.plugin.DefaultPluginConfigurationExpander()
            .expandPluginConfiguration(project.getModel(), new org.apache.maven.model.building.DefaultModelBuildingRequest(),
                new org.apache.maven.model.building.ModelProblemCollector() {
                    @Override
                    public void add(org.apache.maven.model.building.ModelProblemCollectorRequest request) {
                        // the expansion reports no problem the tests check: what it would collect is ignored
                    }
                });
    }

    private static Xpp3Dom configuration(Xpp3Dom... children) {
        Xpp3Dom configuration = new Xpp3Dom("configuration");
        for (Xpp3Dom child : children) {
            configuration.addChild(child);
        }
        return configuration;
    }

    private RunMojo mojo(MavenProject root, MavenProject app, Properties userProperties) throws Exception {
        return mojo(root, app, userProperties, true);
    }

    private RunMojo mojo(MavenProject root, MavenProject app, Properties userProperties, boolean withConfigurator) throws Exception {
        MavenSession session = mock(MavenSession.class);
        when(session.getCurrentProject()).thenReturn(root);
        when(session.getTopLevelProject()).thenReturn(root);
        when(session.getProjects()).thenReturn(List.of(root, app));
        when(session.getAllProjects()).thenReturn(List.of(root, app));
        when(session.getUserProperties()).thenReturn(userProperties);
        when(session.getSystemProperties()).thenReturn(new Properties());
        MavenSession appSession = mock(MavenSession.class);
        when(appSession.getCurrentProject()).thenReturn(app);
        when(appSession.getTopLevelProject()).thenReturn(root);
        when(appSession.getUserProperties()).thenReturn(userProperties);
        when(appSession.getSystemProperties()).thenReturn(new Properties());
        when(session.clone()).thenReturn(appSession);
        CompilerService compilerService = mock(CompilerService.class);
        when(compilerService.compileProject()).thenReturn(Optional.of(1L));
        RunMojo mojo = withConfigurator
            ? new RunMojo(session, mock(BuildPluginManager.class), mock(ProjectBuilder.class), mock(ToolchainManager.class),
                compilerService, mock(ExecutorService.class), mock(DependencyResolutionService.class), new BasicComponentConfigurator())
            : new RunMojo(session, mock(BuildPluginManager.class), mock(ProjectBuilder.class), mock(ToolchainManager.class),
                compilerService, mock(ExecutorService.class), mock(DependencyResolutionService.class));
        set(mojo, "mojoExecution", new MojoExecution(descriptor()));
        mojo.setLog(new SystemStreamLog());
        return mojo;
    }

    private static MojoDescriptor descriptor() {
        var descriptor = new MojoDescriptor();
        descriptor.setGoal("run");
        try {
            descriptor.addParameter(parameter("testResourcesEnabled", "boolean", "${" + ENABLED + "}", "false"));
            descriptor.addParameter(parameter("shared", "boolean", "${micronaut.test.resources.shared}", "false"));
            descriptor.addParameter(parameter("buildDirectory", File.class.getName(), null, "${project.build.directory}"));
            descriptor.addParameter(parameter("testResourcesDependencies", List.class.getName(), null, null));
            descriptor.addParameter(parameter("jvmArguments", String.class.getName(), "${mn.jvmArgs}", null));
            // the goal's configuration in plugin.xml: the expressions and defaults Maven merges the project's configuration over
            var mojoConfiguration = new XmlPlexusConfiguration("configuration");
            for (Parameter parameter : descriptor.getParameters()) {
                if (parameter.getExpression() != null || parameter.getDefaultValue() != null) {
                    var child = new XmlPlexusConfiguration(parameter.getName());
                    child.setValue(parameter.getExpression());
                    if (parameter.getDefaultValue() != null) {
                        child.setAttribute("default-value", parameter.getDefaultValue());
                    }
                    mojoConfiguration.addChild(child);
                }
            }
            descriptor.setMojoConfiguration(mojoConfiguration);
        } catch (Exception e) {
            throw new IllegalStateException(e);
        }
        descriptor.setPluginDescriptor(pluginDescriptor());
        return descriptor;
    }

    private static PluginDescriptor pluginDescriptor() {
        var plugin = new PluginDescriptor();
        plugin.setGroupId("io.micronaut.maven");
        plugin.setArtifactId("micronaut-maven-plugin");
        try {
            plugin.setClassRealm(new ClassWorld("test", RunMojoReactorConfigurationTest.class.getClassLoader()).getClassRealm("test"));
        } catch (Exception e) {
            throw new IllegalStateException(e);
        }
        return plugin;
    }

    private static Parameter parameter(String name, String type, String expression, String defaultValue) {
        var parameter = new Parameter();
        parameter.setName(name);
        parameter.setType(type);
        parameter.setExpression(expression);
        parameter.setDefaultValue(defaultValue);
        parameter.setEditable(true);
        return parameter;
    }

    private MavenProject project(String name, Map<String, String> properties) {
        var project = new MavenProject();
        project.setGroupId("example");
        project.setArtifactId(name);
        project.setVersion("0.1");
        File basedir = tempDir.resolve(name).toFile();
        project.setFile(new File(basedir, "pom.xml"));
        project.getBuild().setDirectory(new File(basedir, "target").getAbsolutePath());
        project.getBuild().setOutputDirectory(new File(basedir, "target/classes").getAbsolutePath());
        properties.forEach(project.getProperties()::setProperty);
        return project;
    }

    private static Plugin thisPlugin(Xpp3Dom configuration, Xpp3Dom defaultCliConfiguration) {
        var plugin = new Plugin();
        String[] coordinates = THIS_PLUGIN.split(":");
        plugin.setGroupId(coordinates[0]);
        plugin.setArtifactId(coordinates[1]);
        plugin.setConfiguration(configuration);
        if (defaultCliConfiguration != null) {
            var execution = new PluginExecution();
            execution.setId("default-cli");
            execution.setConfiguration(defaultCliConfiguration);
            plugin.addExecution(execution);
        }
        return plugin;
    }

    private static Xpp3Dom dependencies(String artifactId) {
        Xpp3Dom dependencies = new Xpp3Dom("testResourcesDependencies");
        Xpp3Dom dependency = new Xpp3Dom("dependency");
        dependency.addChild(value("groupId", "example"));
        dependency.addChild(value("artifactId", artifactId));
        dependency.addChild(value("version", "0.1"));
        dependencies.addChild(dependency);
        return dependencies;
    }

    private static Xpp3Dom value(String name, String value) {
        var dom = new Xpp3Dom(name);
        dom.setValue(value);
        return dom;
    }

    private static Field field(String name) throws NoSuchFieldException {
        for (Class<?> type = RunMojo.class; type != null; type = type.getSuperclass()) {
            try {
                Field field = type.getDeclaredField(name);
                field.setAccessible(true);
                return field;
            } catch (NoSuchFieldException e) {
                // the superclass declares it
            }
        }
        throw new NoSuchFieldException(name);
    }

    private static void set(RunMojo mojo, String name, Object value) throws Exception {
        field(name).set(mojo, value);
    }

    private static Object get(RunMojo mojo, String name) throws Exception {
        return field(name).get(mojo);
    }
}
