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

import org.apache.maven.model.Plugin;
import org.apache.maven.model.PluginExecution;
import org.apache.maven.model.Resource;
import org.apache.maven.project.MavenProject;
import org.codehaus.plexus.component.configurator.expression.ExpressionEvaluationException;
import org.codehaus.plexus.component.configurator.expression.ExpressionEvaluator;
import org.codehaus.plexus.util.xml.Xpp3Dom;
import org.eclipse.aether.artifact.Artifact;
import org.eclipse.aether.artifact.ArtifactType;
import org.eclipse.aether.artifact.ArtifactTypeRegistry;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.artifact.DefaultArtifactType;
import org.eclipse.aether.graph.Dependency;
import org.eclipse.aether.graph.Exclusion;
import org.eclipse.aether.util.artifact.JavaScopes;

import java.io.File;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;

/**
 * The manifest {@code io.micronaut.dev.MicronautDevMain} reads, built from the Maven model: the
 * classpaths, the roots, the compiler options as the compiler plugin is configured, and the settings
 * of the {@code mn:dev} goal. Written as a properties file beside argument files holding the long
 * classpaths, under {@code target/micronaut-dev}.
 *
 * @since 5.2.0
 */
public final class DevManifest {

    /**
     * The name of the manifest file.
     */
    public static final String FILE_NAME = "dev.properties";

    /**
     * The name of the trigger file the launcher watches in build-tool mode.
     */
    public static final String TRIGGER_FILE_NAME = "reload";

    /**
     * The name of the directory under the build directory holding the manifest.
     */
    public static final String DIRECTORY_NAME = "micronaut-dev";

    private static final String PREFIX = "micronaut.dev.";
    // the type and classifier a processor path declares, which the dependency management keys a version by
    private static final String DECLARED_TYPE = "micronaut.maven.declaredType";
    private static final String DECLARED_CLASSIFIER = "micronaut.maven.declaredClassifier";
    private static final String COMPILER_PLUGIN = "org.apache.maven.plugins:maven-compiler-plugin";
    private static final String DEFAULT_COMPILE_EXECUTION = "default-compile";
    private static final String GENERATED_SOURCES = "generated-sources/annotations";

    private final Map<String, String> entries = new LinkedHashMap<>();
    private final Map<String, List<String>> argumentFiles = new LinkedHashMap<>();

    private DevManifest() {
    }

    /**
     * Builds the manifest of a project.
     *
     * @param project the runnable project
     * @param reactor the reactor projects the runnable one depends on, itself included, whose outputs are reloadable
     * @param settings the goal's settings
     * @param runtimeClasspath the runtime classpath: the modules, never a reactor project's output
     * @param compileClasspath the compile classpath, the modules only
     * @param processorPath the annotation processor path
     * @param evaluator what evaluates the expressions of the compiler plugin's configuration
     * @return the manifest
     */
    public static DevManifest of(MavenProject project,
                                 List<MavenProject> reactor,
                                 Settings settings,
                                 List<File> runtimeClasspath,
                                 List<File> compileClasspath,
                                 List<File> processorPath,
                                 ExpressionEvaluator evaluator) {
        DevManifest manifest = new DevManifest();
        Path build = Path.of(project.getBuild().getDirectory());
        manifest.entries.put(PREFIX + "main-class", settings.mainClass());
        manifest.entries.put(PREFIX + "project-dir", project.getBasedir().getAbsolutePath());
        manifest.entries.put(PREFIX + "strategy", settings.strategy());
        manifest.entries.put(PREFIX + "runtime-classpath", manifest.argumentFile("runtime.argfile", paths(runtimeClasspath)));
        // the runnable project's output first: a dependency's source compiles into it, and the generation reads the
        // roots in order, so the new class is found before the dependency's own copy
        List<String> reloadable = new ArrayList<>();
        reloadable.add(project.getBuild().getOutputDirectory());
        for (MavenProject reactorProject : reactor) {
            if (!reloadable.contains(reactorProject.getBuild().getOutputDirectory())) {
                reloadable.add(reactorProject.getBuild().getOutputDirectory());
            }
        }
        manifest.entries.put(PREFIX + "reloadable", String.join(File.pathSeparator, reloadable));
        manifest.entries.put(PREFIX + "compile-classpath", manifest.argumentFile("compile.argfile", paths(compileClasspath)));
        manifest.entries.put(PREFIX + "processor-path", manifest.argumentFile("processors.argfile", paths(processorPath)));
        // the sources of every reloadable project, the runnable one and the reactor projects it depends on: a
        // change in a dependency compiles into the runnable project's output, which the generation reads first
        List<String> javaSources = new ArrayList<>();
        List<String> groovySources = new ArrayList<>();
        List<String> resources = new ArrayList<>();
        for (MavenProject reactorProject : reactor) {
            javaSources.addAll(existing(userSourceRoots(reactorProject)));
            groovySources.addAll(existing(List.of(groovyRoot(reactorProject))));
            resources.addAll(liveResourceRoots(reactorProject));
        }
        if (!javaSources.isEmpty()) {
            manifest.entries.put(PREFIX + "sources.java", String.join(File.pathSeparator, javaSources));
        }
        if (!groovySources.isEmpty()) {
            manifest.entries.put(PREFIX + "sources.groovy", String.join(File.pathSeparator, groovySources));
        }
        if (!resources.isEmpty()) {
            manifest.entries.put(PREFIX + "resources.config", String.join(File.pathSeparator, resources));
            putResourceKind(manifest.entries, "views", resources, "views");
            putResourceKind(manifest.entries, "static", resources, "static", "public");
            putResourceKind(manifest.entries, "i18n", resources, "i18n");
        }
        manifest.entries.put(PREFIX + "compile.mode", settings.compile());
        manifest.entries.put(PREFIX + "compile.incremental", String.valueOf(settings.incremental()));
        String output = project.getBuild().getOutputDirectory();
        if (!javaSources.isEmpty()) {
            manifest.entries.put(PREFIX + "compile.java.output", output);
            manifest.entries.put(PREFIX + "compile.java.generated-sources", build.resolve(GENERATED_SOURCES).toString());
            List<String> options = javacOptions(project, evaluator);
            if (!options.isEmpty()) {
                manifest.entries.put(PREFIX + "compile.java.options", manifest.argumentFile("java-options.argfile", options));
            }
        }
        if (!groovySources.isEmpty()) {
            manifest.entries.put(PREFIX + "compile.groovy.output", output);
        }
        manifest.entries.put(PREFIX + "build-tool", "maven");
        manifest.entries.put(PREFIX + "build-tool.trigger", build.resolve(DIRECTORY_NAME).resolve(TRIGGER_FILE_NAME).toString());
        if (!settings.retain().isEmpty()) {
            manifest.entries.put(PREFIX + "retain", String.join(",", settings.retain()));
        }
        manifest.entries.put(PREFIX + "livereload.port", String.valueOf(settings.liveReloadPort()));
        manifest.entries.put(PREFIX + "livereload.inject-script", String.valueOf(settings.liveReloadInjectScript()));
        return manifest;
    }

    /**
     * @return the entries of the manifest
     */
    public Map<String, String> entries() {
        return Map.copyOf(entries);
    }

    /**
     * Writes the manifest and its argument files.
     *
     * @param directory the directory, {@code target/micronaut-dev}
     * @return the manifest file
     * @throws IOException if a file cannot be written
     */
    public Path writeTo(Path directory) throws IOException {
        Files.createDirectories(directory);
        for (Map.Entry<String, List<String>> argumentFile : argumentFiles.entrySet()) {
            Files.write(directory.resolve(argumentFile.getKey()), argumentFile.getValue(), StandardCharsets.UTF_8);
        }
        Properties properties = new Properties();
        properties.putAll(entries);
        Path file = directory.resolve(FILE_NAME);
        try (OutputStream out = Files.newOutputStream(file)) {
            properties.store(out, "Written by the Micronaut Maven Plugin for io.micronaut.dev.MicronautDevMain");
        }
        return file;
    }

    /**
     * The annotation processor path the compiler plugin is configured with: every {@code <path>} of
     * {@code annotationProcessorPaths}, as dependencies to resolve with the exclusions the path declares,
     * versioned by the dependency management when {@code annotationProcessorPathsUseDepMgmt} is set or the
     * path names no version.
     *
     * @param project the project
     * @param evaluator what evaluates expressions
     * @param types the session's artifact types, which map a path's {@code type} to its artifact
     * @return the artifacts, and whether the dependency management applies
     * @throws ExpressionEvaluationException if an expression cannot be evaluated
     */
    public static ProcessorPaths processorPaths(MavenProject project, ExpressionEvaluator evaluator, ArtifactTypeRegistry types) throws ExpressionEvaluationException {
        Xpp3Dom configuration = compilerConfiguration(project);
        if (configuration == null) {
            return new ProcessorPaths(List.of(), false);
        }
        boolean managed = Boolean.parseBoolean(childValue(configuration, "annotationProcessorPathsUseDepMgmt", evaluator));
        List<Dependency> dependencies = new ArrayList<>();
        Xpp3Dom paths = configuration.getChild("annotationProcessorPaths");
        if (paths != null) {
            for (Xpp3Dom path : paths.getChildren()) {
                Dependency dependency = processorPath(path, evaluator, types);
                if (dependency != null) {
                    // a path without a version takes its own from the dependency management, which manages what
                    // the paths depend on only with annotationProcessorPathsUseDepMgmt
                    dependencies.add(dependency);
                }
            }
        }
        return new ProcessorPaths(dependencies, managed);
    }

    /**
     * A {@code <path>} of {@code annotationProcessorPaths} as a dependency to resolve, or null when it names
     * no group or artifact.
     */
    private static Dependency processorPath(Xpp3Dom path, ExpressionEvaluator evaluator, ArtifactTypeRegistry types) throws ExpressionEvaluationException {
        String groupId = childValue(path, "groupId", evaluator);
        String artifactId = childValue(path, "artifactId", evaluator);
        if (groupId == null || artifactId == null) {
            return null;
        }
        String version = childValue(path, "version", evaluator);
        String classifier = childValue(path, "classifier", evaluator);
        String type = childValue(path, "type", evaluator);
        String typeId = type == null ? "jar" : type;
        ArtifactType artifactType = types.get(typeId);
        // the type gives the extension and, unless the path names one, the classifier: test-jar is a jar classified tests
        Artifact artifact = new DefaultArtifact(groupId, artifactId, classifier, null, version == null ? "" : version,
            Map.of(DECLARED_TYPE, typeId, DECLARED_CLASSIFIER, classifier == null ? "" : classifier),
            artifactType == null ? new DefaultArtifactType(typeId) : artifactType);
        return new Dependency(artifact, JavaScopes.RUNTIME, false, exclusions(path, evaluator));
    }

    /**
     * The key the dependency management versions a processor path entry by: its group, artifact, type and classifier
     * as the path declares them, as Maven keys a managed dependency.
     *
     * @param dependency the processor path entry, from {@link #processorPaths}
     * @return the key
     */
    public static String managementKey(Dependency dependency) {
        Artifact artifact = dependency.getArtifact();
        return managementKey(artifact.getGroupId(), artifact.getArtifactId(), artifact.getProperty(DECLARED_TYPE, "jar"), artifact.getProperty(DECLARED_CLASSIFIER, ""));
    }

    /**
     * The key the dependency management versions a dependency by.
     *
     * @param groupId the group
     * @param artifactId the artifact
     * @param type the type, {@code jar} when null
     * @param classifier the classifier, none when null
     * @return the key
     */
    public static String managementKey(String groupId, String artifactId, String type, String classifier) {
        return groupId + ":" + artifactId + ":" + (type == null ? "jar" : type) + ":" + (classifier == null ? "" : classifier);
    }

    /**
     * The exclusions of a processor path entry, as Maven applies them: every classifier and extension of the
     * excluded module, and a {@code *} matching any group or artifact.
     */
    private static List<Exclusion> exclusions(Xpp3Dom path, ExpressionEvaluator evaluator) throws ExpressionEvaluationException {
        Xpp3Dom exclusions = path.getChild("exclusions");
        if (exclusions == null) {
            return List.of();
        }
        List<Exclusion> result = new ArrayList<>();
        for (Xpp3Dom exclusion : exclusions.getChildren("exclusion")) {
            String groupId = childValue(exclusion, "groupId", evaluator);
            String artifactId = childValue(exclusion, "artifactId", evaluator);
            result.add(new Exclusion(groupId == null ? "*" : groupId, artifactId == null ? "*" : artifactId, "*", "*"));
        }
        return result;
    }

    /**
     * The javac options as the compiler plugin is configured: {@code -parameters}, the release or the
     * source and target, the encoding, and the compiler arguments.
     */
    static List<String> javacOptions(MavenProject project, ExpressionEvaluator evaluator) {
        List<String> options = new ArrayList<>();
        Xpp3Dom configuration = compilerConfiguration(project);
        try {
            if (Boolean.parseBoolean(setting(configuration, "parameters", "maven.compiler.parameters", project, evaluator))) {
                options.add("-parameters");
            }
            String release = setting(configuration, "release", "maven.compiler.release", project, evaluator);
            if (isPresent(release)) {
                addOption(options, "--release", release);
            } else {
                addOption(options, "-source", setting(configuration, "source", "maven.compiler.source", project, evaluator));
                addOption(options, "-target", setting(configuration, "target", "maven.compiler.target", project, evaluator));
            }
            addOption(options, "-encoding", setting(configuration, "encoding", "project.build.sourceEncoding", project, evaluator));
            if (configuration != null) {
                options.addAll(compilerArguments(configuration, evaluator));
            }
        } catch (ExpressionEvaluationException e) {
            throw new IllegalStateException("Cannot read the compiler plugin's configuration: " + e.getMessage(), e);
        }
        return options;
    }

    /**
     * The {@code compilerArgs} of the compiler plugin's configuration, then its {@code compilerArgument}.
     */
    private static List<String> compilerArguments(Xpp3Dom configuration, ExpressionEvaluator evaluator) throws ExpressionEvaluationException {
        List<String> arguments = new ArrayList<>();
        Xpp3Dom compilerArgs = configuration.getChild("compilerArgs");
        if (compilerArgs != null) {
            for (Xpp3Dom arg : compilerArgs.getChildren()) {
                addArgument(arguments, evaluate(arg.getValue(), evaluator));
            }
        }
        addArgument(arguments, childValue(configuration, "compilerArgument", evaluator));
        return arguments;
    }

    private static void addOption(List<String> options, String option, String value) {
        if (isPresent(value)) {
            options.add(option);
            options.add(value);
        }
    }

    private static void addArgument(List<String> arguments, String value) {
        if (value != null && !value.isBlank()) {
            arguments.add(value.trim());
        }
    }

    private static boolean isPresent(String value) {
        return value != null && !value.isEmpty();
    }

    /**
     * The source and resource roots of a project as configured: the compile source roots, a build-helper's
     * included, the resource directories, and {@code src/main/groovy}.
     *
     * @param project the project
     * @return the roots, which may not exist
     */
    public static List<String> sourceRoots(MavenProject project) {
        Set<String> roots = new LinkedHashSet<>(userSourceRoots(project));
        for (Resource resource : project.getResources()) {
            roots.add(resource.getDirectory());
        }
        roots.add(groovyRoot(project));
        return new ArrayList<>(roots);
    }

    /**
     * The compile source roots a build declares, without those under the build directory: the compiler
     * plugin registers the generated-sources directory as a root once it ran, and what the processors
     * generated is an output of the embedded compilation, not an input to it.
     */
    private static List<String> userSourceRoots(MavenProject project) {
        Path build = Path.of(project.getBuild().getDirectory()).toAbsolutePath().normalize();
        return project.getCompileSourceRoots().stream()
            .filter(root -> !Path.of(root).toAbsolutePath().normalize().startsWith(build))
            .toList();
    }

    private static String groovyRoot(MavenProject project) {
        return new File(project.getBasedir(), "src/main/groovy").getAbsolutePath();
    }

    /**
     * The resource roots read live: a filtered one is not, since the build expands it and its copy is in the output,
     * nor one that selects files or copies them under a target path, whose copies are where the build put them.
     */
    private static List<String> liveResourceRoots(MavenProject project) {
        return project.getResources().stream()
            .filter(resource -> !resource.isFiltering())
            .filter(resource -> resource.getIncludes().isEmpty() && resource.getExcludes().isEmpty()
                && (resource.getTargetPath() == null || resource.getTargetPath().isBlank()))
            .map(resource -> new File(resource.getDirectory()))
            .filter(File::isDirectory)
            .map(File::getAbsolutePath)
            .toList();
    }

    /**
     * The compiler plugin's configuration as the main compilation sees it: the {@code default-compile} execution's,
     * where a build commonly puts the processor paths, the release or the compiler arguments, which the effective
     * model holds with the plugin-level configuration merged in already; else the plugin-level configuration.
     */
    private static Xpp3Dom compilerConfiguration(MavenProject project) {
        Plugin plugin = project.getPlugin(COMPILER_PLUGIN);
        if (plugin == null) {
            return null;
        }
        Xpp3Dom configuration = plugin.getConfiguration() instanceof Xpp3Dom dom ? dom : null;
        for (PluginExecution execution : plugin.getExecutions()) {
            if (DEFAULT_COMPILE_EXECUTION.equals(execution.getId()) && execution.getConfiguration() instanceof Xpp3Dom executionDom) {
                // merging the plugin-level configuration again would repeat the arguments of a list it appends to
                configuration = executionDom;
            }
        }
        return configuration;
    }

    /**
     * A setting of the compiler plugin: its configuration, then the property its parameter defaults to, as Maven
     * evaluates it, a user property such as {@code -Dmaven.compiler.release=21} before the project's.
     */
    private static String setting(Xpp3Dom configuration, String child, String property, MavenProject project, ExpressionEvaluator evaluator) throws ExpressionEvaluationException {
        String value = configuration == null ? null : childValue(configuration, child, evaluator);
        if (value == null) {
            String expression = "${" + property + "}";
            value = evaluate(expression, evaluator);
            if (value == null || value.equals(expression)) {
                value = project.getProperties().getProperty(property);
            }
        }
        return value;
    }

    private static String childValue(Xpp3Dom parent, String name, ExpressionEvaluator evaluator) throws ExpressionEvaluationException {
        Xpp3Dom child = parent.getChild(name);
        return child == null ? null : evaluate(child.getValue(), evaluator);
    }

    private static String evaluate(String value, ExpressionEvaluator evaluator) throws ExpressionEvaluationException {
        if (value == null) {
            return null;
        }
        Object evaluated = evaluator.evaluate(value);
        return evaluated == null ? null : evaluated.toString();
    }

    private static void putResourceKind(Map<String, String> entries, String kind, List<String> resources, String... names) {
        Set<String> found = new LinkedHashSet<>();
        for (String resourceDir : resources) {
            for (String name : names) {
                File candidate = new File(resourceDir, name);
                if (candidate.isDirectory()) {
                    found.add(candidate.getAbsolutePath());
                }
            }
        }
        if (!found.isEmpty()) {
            entries.put(PREFIX + "resources." + kind, String.join(File.pathSeparator, found));
        }
    }

    private static List<String> existing(List<String> directories) {
        return directories.stream()
            .map(File::new)
            .filter(File::isDirectory)
            .map(File::getAbsolutePath)
            .toList();
    }

    private static List<String> paths(List<File> files) {
        return files.stream().map(File::getAbsolutePath).toList();
    }

    private String argumentFile(String name, List<String> lines) {
        argumentFiles.put(name, lines);
        return "@" + name;
    }

    /**
     * The settings of the goal that go into the manifest.
     *
     * @param mainClass the application's main class
     * @param strategy the reload strategy
     * @param compile the compile mode
     * @param incremental whether compilation is incremental
     * @param retain the types retained across a restart
     * @param liveReloadPort the LiveReload port
     * @param liveReloadInjectScript whether the LiveReload script is injected
     */
    public record Settings(String mainClass, String strategy, String compile, boolean incremental, List<String> retain, int liveReloadPort, boolean liveReloadInjectScript) {
    }

    /**
     * The annotation processor path to resolve.
     *
     * @param dependencies the dependencies, some without a version, with their exclusions
     * @param managed whether the dependency management supplies versions
     */
    public record ProcessorPaths(List<Dependency> dependencies, boolean managed) {
    }
}
