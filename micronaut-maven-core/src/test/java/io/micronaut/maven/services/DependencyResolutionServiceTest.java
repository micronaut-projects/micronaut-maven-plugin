package io.micronaut.maven.services;

import org.apache.maven.execution.MavenSession;
import org.apache.maven.model.DependencyManagement;
import org.apache.maven.project.MavenProject;
import org.eclipse.aether.DefaultRepositorySystemSession;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.artifact.ArtifactProperties;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.graph.Dependency;
import org.eclipse.aether.graph.Exclusion;
import org.eclipse.aether.repository.RemoteRepository;
import org.eclipse.aether.resolution.DependencyRequest;
import org.eclipse.aether.resolution.DependencyResult;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class DependencyResolutionServiceTest {

    @Test
    void artifactResultsForTreatsMissingDependencyManagementAsEmpty() throws Exception {
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        MavenSession session = mock(MavenSession.class);
        MavenProject project = mock(MavenProject.class);
        when(session.getRepositorySession()).thenReturn(new DefaultRepositorySystemSession());
        when(project.getRemoteProjectRepositories()).thenReturn(List.of(new RemoteRepository.Builder("central", "default", "https://repo.maven.apache.org/maven2").build()));
        when(repositorySystem.resolveDependencies(any(), any())).thenReturn(new DependencyResult(new DependencyRequest()));

        DependencyResolutionService service = new DependencyResolutionService(session, project, repositorySystem);
        service.artifactResultsFor(Stream.of(new DefaultArtifact("io.micronaut", "micronaut-runtime", "jar", "")), true);

        ArgumentCaptor<DependencyRequest> requestCaptor = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), requestCaptor.capture());
        assertTrue(requestCaptor.getValue().getCollectRequest().getManagedDependencies().isEmpty());
        assertTrue(requestCaptor.getValue().getCollectRequest().getDependencies().isEmpty());
    }

    @Test
    void artifactResultsForUsesManagedVersionForVersionlessArtifacts() throws Exception {
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        MavenSession session = mock(MavenSession.class);
        MavenProject project = mock(MavenProject.class);
        DependencyManagement dependencyManagement = new DependencyManagement();
        org.apache.maven.model.Dependency managedDependency = new org.apache.maven.model.Dependency();
        managedDependency.setGroupId("io.micronaut");
        managedDependency.setArtifactId("micronaut-runtime");
        managedDependency.setType("jar");
        managedDependency.setVersion("4.0.0");
        dependencyManagement.addDependency(managedDependency);

        when(session.getRepositorySession()).thenReturn(new DefaultRepositorySystemSession());
        when(project.getRemoteProjectRepositories()).thenReturn(List.of());
        when(project.getDependencyManagement()).thenReturn(dependencyManagement);
        when(repositorySystem.resolveDependencies(any(), any())).thenReturn(new DependencyResult(new DependencyRequest()));

        DependencyResolutionService service = new DependencyResolutionService(session, project, repositorySystem);
        service.artifactResultsFor(Stream.of(new DefaultArtifact("io.micronaut", "micronaut-runtime", "jar", "")), true);

        ArgumentCaptor<DependencyRequest> requestCaptor = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), requestCaptor.capture());
        List<Dependency> dependencies = requestCaptor.getValue().getCollectRequest().getDependencies();
        assertEquals(1, dependencies.size());
        assertEquals("4.0.0", dependencies.get(0).getArtifact().getVersion());
    }

    @Test
    void artifactResultsForKeepsTheExclusionsOfManagedDependencies() throws Exception {
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        MavenSession session = mock(MavenSession.class);
        MavenProject project = mock(MavenProject.class);
        DependencyManagement dependencyManagement = new DependencyManagement();
        org.apache.maven.model.Dependency managedDependency = new org.apache.maven.model.Dependency();
        managedDependency.setGroupId("io.micronaut");
        managedDependency.setArtifactId("micronaut-runtime");
        managedDependency.setType("jar");
        managedDependency.setVersion("4.0.0");
        org.apache.maven.model.Exclusion exclusion = new org.apache.maven.model.Exclusion();
        exclusion.setGroupId("example");
        exclusion.setArtifactId("excluded");
        managedDependency.addExclusion(exclusion);
        dependencyManagement.addDependency(managedDependency);

        when(session.getRepositorySession()).thenReturn(new DefaultRepositorySystemSession());
        when(project.getRemoteProjectRepositories()).thenReturn(List.of());
        when(project.getDependencyManagement()).thenReturn(dependencyManagement);
        when(repositorySystem.resolveDependencies(any(), any())).thenReturn(new DependencyResult(new DependencyRequest()));

        DependencyResolutionService service = new DependencyResolutionService(session, project, repositorySystem);
        service.artifactResultsFor(Stream.of(new DefaultArtifact("io.micronaut", "micronaut-runtime", "jar", "")), true);

        ArgumentCaptor<DependencyRequest> requestCaptor = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), requestCaptor.capture());
        Exclusion expected = new Exclusion("example", "excluded", "*", "*");
        List<Dependency> dependencies = requestCaptor.getValue().getCollectRequest().getDependencies();
        assertEquals(1, dependencies.size());
        assertEquals(List.of(expected), List.copyOf(dependencies.get(0).getExclusions()));
        List<Dependency> managed = requestCaptor.getValue().getCollectRequest().getManagedDependencies();
        assertEquals(1, managed.size());
        assertEquals(List.of(expected), List.copyOf(managed.get(0).getExclusions()));
    }

    @Test
    void artifactResultsForMatchesManagedDependenciesByClassifierAndExtension() throws Exception {
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        MavenSession session = mock(MavenSession.class);
        MavenProject project = mock(MavenProject.class);
        DependencyManagement dependencyManagement = new DependencyManagement();
        // the tests JAR comes first, with exclusions of its own
        dependencyManagement.addDependency(managed("test-jar", null, "test-only"));
        dependencyManagement.addDependency(managed("jar", null, "main-only"));

        when(session.getRepositorySession()).thenReturn(new DefaultRepositorySystemSession());
        when(project.getRemoteProjectRepositories()).thenReturn(List.of());
        when(project.getDependencyManagement()).thenReturn(dependencyManagement);
        when(repositorySystem.resolveDependencies(any(), any())).thenReturn(new DependencyResult(new DependencyRequest()));

        DependencyResolutionService service = new DependencyResolutionService(session, project, repositorySystem);
        service.artifactResultsFor(Stream.of(
            new DefaultArtifact("io.micronaut", "micronaut-runtime", "jar", ""),
            new DefaultArtifact("io.micronaut", "micronaut-runtime", "tests", "jar", "")
        ), true);

        ArgumentCaptor<DependencyRequest> requestCaptor = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), requestCaptor.capture());
        List<Dependency> dependencies = requestCaptor.getValue().getCollectRequest().getDependencies();
        assertEquals(2, dependencies.size());
        Dependency main = dependencies.get(0);
        assertEquals("", main.getArtifact().getClassifier());
        assertEquals("4.0.0", main.getArtifact().getVersion());
        assertEquals(List.of(new Exclusion("example", "main-only", "*", "*")), List.copyOf(main.getExclusions()));
        Dependency tests = dependencies.get(1);
        assertEquals("tests", tests.getArtifact().getClassifier());
        assertEquals("jar", tests.getArtifact().getExtension());
        assertEquals("4.0.0", tests.getArtifact().getVersion());
        assertEquals(List.of(new Exclusion("example", "test-only", "*", "*")), List.copyOf(tests.getExclusions()));
        // both reach the resolver's dependency management, each under its own classifier
        List<Dependency> managed = requestCaptor.getValue().getCollectRequest().getManagedDependencies();
        assertEquals(2, managed.size());
        assertTrue(managed.stream().anyMatch(dependency -> dependency.getArtifact().getClassifier().equals("tests")
            && dependency.getArtifact().getExtension().equals("jar")));
    }

    @Test
    void artifactResultsForKeepsThePropertiesOfTheTypeOfAVersionlessArtifact() throws Exception {
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        MavenSession session = mock(MavenSession.class);
        MavenProject project = mock(MavenProject.class);
        DependencyManagement dependencyManagement = new DependencyManagement();
        dependencyManagement.addDependency(managed("jar", null, "excluded"));

        when(session.getRepositorySession()).thenReturn(new DefaultRepositorySystemSession());
        when(project.getRemoteProjectRepositories()).thenReturn(List.of());
        when(project.getDependencyManagement()).thenReturn(dependencyManagement);
        when(repositorySystem.resolveDependencies(any(), any())).thenReturn(new DependencyResult(new DependencyRequest()));

        // an archive that bundles its dependencies, whose own dependencies are not to be added
        DefaultArtifact bundled = new DefaultArtifact("io.micronaut", "micronaut-runtime", null, "jar", "",
            Map.of(ArtifactProperties.INCLUDES_DEPENDENCIES, "true"), (java.io.File) null);
        DependencyResolutionService service = new DependencyResolutionService(session, project, repositorySystem);
        service.artifactResultsFor(Stream.of(bundled), true);

        ArgumentCaptor<DependencyRequest> requestCaptor = ArgumentCaptor.forClass(DependencyRequest.class);
        verify(repositorySystem).resolveDependencies(any(), requestCaptor.capture());
        List<Dependency> dependencies = requestCaptor.getValue().getCollectRequest().getDependencies();
        assertEquals(1, dependencies.size());
        assertEquals("4.0.0", dependencies.get(0).getArtifact().getVersion());
        assertEquals("true", dependencies.get(0).getArtifact().getProperty(ArtifactProperties.INCLUDES_DEPENDENCIES, null));
    }

    private static org.apache.maven.model.Dependency managed(String type, String classifier, String excluded) {
        org.apache.maven.model.Dependency dependency = new org.apache.maven.model.Dependency();
        dependency.setGroupId("io.micronaut");
        dependency.setArtifactId("micronaut-runtime");
        dependency.setType(type);
        dependency.setClassifier(classifier);
        dependency.setVersion("4.0.0");
        org.apache.maven.model.Exclusion exclusion = new org.apache.maven.model.Exclusion();
        exclusion.setGroupId("example");
        exclusion.setArtifactId(excluded);
        dependency.addExclusion(exclusion);
        return dependency;
    }
}
