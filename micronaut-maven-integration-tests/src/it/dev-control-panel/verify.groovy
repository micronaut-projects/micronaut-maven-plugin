import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.time.Duration
import java.util.concurrent.TimeUnit

// mn:dev with Control Panel: on Micronaut Platform 5.2.4 the goal adds it, the launcher prints the link to it with its
// token, the link opens it, and the server listens on the loopback interface only, as the generated defaults have it

File base = basedir as File
File log = new File(base, 'build.log')
assert log.text.contains("BUILD SUCCESS")

File mvnw = new File(base, '../../../mvnw').canonicalFile
assert mvnw.exists()
String testsRepo = new File(base, '../../../target/local-repo').canonicalPath
// mn:dev resolves into a repository of its own: the plugin under test from the tests' repository, and everything else,
// Micronaut Core 5.3 with micronaut-dev included, from Maven Central, which the super POM declares
String localRepo = new File(base, 'target/dev-control-panel-repo').path
File settings = new File(base, 'target/dev-control-panel-settings.xml')
def repository = { String id, File directory ->
    """        <repository>
          <id>$id</id>
          <url>${directory.toURI()}</url>
          <releases><enabled>true</enabled><checksumPolicy>ignore</checksumPolicy></releases>
          <snapshots><enabled>true</enabled><checksumPolicy>ignore</checksumPolicy></snapshots>
        </repository>"""
}
settings.text = """<settings>
  <profiles>
    <profile>
      <id>dev-control-panel</id>
      <repositories>
${repository('tests', new File(testsRepo))}
      </repositories>
      <pluginRepositories>
${repository('tests', new File(testsRepo)).replace('repository>', 'pluginRepository>')}
      </pluginRepositories>
    </profile>
  </profiles>
  <activeProfiles><activeProfile>dev-control-panel</activeProfile></activeProfiles>
</settings>
"""

int port = new ServerSocket(0).withCloseable { it.localPort }
File devLog = new File(base, 'dev.log')
// the link's token opens a session, which the redirect it answers with carries in a cookie
HttpClient browser = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2))
        .followRedirects(HttpClient.Redirect.NORMAL).cookieHandler(new CookieManager()).build()
HttpClient stranger = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2)).build()

def status = { HttpClient client, String url ->
    try {
        client.send(HttpRequest.newBuilder(URI.create(url)).timeout(Duration.ofSeconds(10)).build(), HttpResponse.BodyHandlers.ofString())
    } catch (IOException ignored) {
        null
    }
}

Process mvn = new ProcessBuilder(mvnw.path, '-ntp', '-B', "-Dmaven.repo.local=$localRepo", '-s', settings.path,
        'mn:dev', '-Dmn.dev.livereload=false', "-Dmn.jvmArgs=-Dmicronaut.server.port=$port")
        .directory(base)
        .redirectErrorStream(true)
        .redirectOutput(devLog)
        .start()

ProcessHandle maven = mvn.toHandle()
// the launcher and the goal, retained as soon as they run, so that a failure leaves neither behind
Set<ProcessHandle> processes = new LinkedHashSet<>([maven])
def matcher = null
try {
    long deadline = System.nanoTime() + Duration.ofMinutes(4).toNanos()
    while (matcher == null && System.nanoTime() < deadline) {
        processes.addAll(maven.descendants().toList())
        assert mvn.alive : "mn:dev ended before the launcher printed its link:\n" + devLog.text
        def found = devLog.text =~ /Development pages: (http\S+)/
        matcher = found.find() ? found : null
        if (matcher == null) {
            Thread.sleep(250)
        }
    }
    assert matcher != null : "the launcher printed no link to the development pages:\n" + devLog.text
    processes.addAll(maven.descendants().toList())
    URI link = URI.create(matcher.group(1))
    println "Control Panel link: ${link.scheme}://${link.host}:${link.port}${link.path}"

    String text = devLog.text
    assert text.contains("Adding Micronaut Control Panel to the development runtime")
    // the link opens Control Panel, on the loopback host, with the launch's token
    assert link.host == 'localhost' && link.port == port
    assert link.path == '/control-panel'
    assert link.query?.startsWith('token=')
    HttpResponse<String> panel = status(browser, link.toString())
    assert panel != null && panel.statusCode() == 200 : "Control Panel did not open: ${panel?.statusCode()}"
    assert panel.uri().path.startsWith('/control-panel')
    assert panel.body().contains('Control Panel')
    // without the token the development pages stay closed
    HttpResponse<String> withoutToken = status(stranger, "http://localhost:$port/control-panel")
    assert withoutToken != null && withoutToken.statusCode() != 200

    // the server listens on the loopback interface only: the launcher does not warn of other machines, and an address
    // of another interface refuses the connection
    assert !text.contains('reachable from other machines')
    InetAddress other = NetworkInterface.networkInterfaces()
            .filter { it.up && !it.loopback }
            .flatMap { it.inetAddresses() }
            .filter { it instanceof Inet4Address && !it.loopbackAddress && !it.linkLocalAddress }
            .findFirst().orElse(null)
    if (other != null) {
        try (Socket socket = new Socket()) {
            socket.connect(new InetSocketAddress(other, port), 2000)
            assert false : "the server accepted a connection on ${other.hostAddress}"
        } catch (IOException expected) {
            println "the server refused ${other.hostAddress}:$port as expected"
        }
    }

    // Maven is stopped as Ctrl+C would: the JVM running the goal is signalled, the process whose child, the launcher,
    // has no child of its own; the wrapper script, when the JVM is not it, is the goal's parent
    ProcessHandle goal = ([maven] + maven.descendants().toList()).find { process ->
        process.children().anyMatch { child -> child.children().count() == 0 }
    }
    assert goal != null : "no goal process among " + processes.collect { it.pid() }
    goal.destroy()
    assert mvn.waitFor(60, TimeUnit.SECONDS) : "Maven did not stop"
    long stopped = System.nanoTime() + Duration.ofSeconds(30).toNanos()
    while (processes.any { it.alive } && System.nanoTime() < stopped) {
        Thread.sleep(250)
    }
    Collection<ProcessHandle> leftover = processes.findAll { it.alive }
    assert leftover.isEmpty() : "processes left running: " + leftover.collect { it.pid() + " " + it.info().command().orElse('') }
    assert !devLog.text.contains("BUILD FAILURE") && !devLog.text.contains("Exception in thread")
} finally {
    // a failed run leaves nothing behind
    processes.addAll(maven.descendants().toList())
    processes.toList().reverse().each { it.destroyForcibly() }
}
