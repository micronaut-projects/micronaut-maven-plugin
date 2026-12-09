import java.time.Duration
import java.util.concurrent.TimeUnit

// mn:test in continuous mode: the tests run at start, an edit of the application while the goal runs compiles and
// runs the affected test again, whose result changes; stopping Maven leaves no process behind

File base = basedir as File
File log = new File(base, 'build.log')
assert log.text.contains("BUILD SUCCESS")

File mvnw = new File(base, '../../../mvnw').canonicalFile
assert mvnw.exists()
// mn:test resolves into a repository of its own, which falls back to the tests' repository for the plugin under test;
// everything else, Micronaut Core 5.3 with micronaut-dev included, comes from the repositories the user's settings name
String testsRepo = new File(base, '../../../target/local-repo').canonicalPath
String localRepo = new File(base, 'target/test-continuous-repo').path
int liveReloadPort = new ServerSocket(0).withCloseable { it.localPort }
File testLog = new File(base, 'test.log')

Process mvn = new ProcessBuilder(mvnw.path, '-ntp', '-B', "-Dmaven.repo.local=$localRepo", "-Dmaven.repo.local.tail=$testsRepo",
        'mn:test', "-Dmn.dev.livereload.port=$liveReloadPort")
        .directory(base)
        .redirectErrorStream(true)
        .redirectOutput(testLog)
        .start()
ProcessHandle maven = mvn.toHandle()
// every process the run started, as soon as it is seen: one that outlived its parent is no longer a descendant of Maven
Set<ProcessHandle> seen = new LinkedHashSet<>([maven])
def track = { seen.addAll(maven.descendants().toList()) }

File report = new File(base, 'target/surefire-reports/TEST-testcontinuous.CalculatorTest.xml')
// the counts of the report's one test, or null while there is none
def counts = {
    if (!report.exists()) {
        return null
    }
    try {
        def suite = new groovy.xml.XmlSlurper().parse(report)
        if (suite.@tests.toInteger() != 1) {
            return null
        }
        [failures: suite.@failures.toInteger(), errors: suite.@errors.toInteger(), skipped: suite.@skipped.toInteger()]
    } catch (Exception ignored) {
        // written while read
        null
    }
}
// the test ran and passed: no failure, and no error or skip, which also leave the failures at zero
def passed = { def c = counts(); c != null && c.failures == 0 && c.errors == 0 && c.skipped == 0 }
def failed = { def c = counts(); c != null && c.failures == 1 && c.errors == 0 && c.skipped == 0 }

def await = { String what, Closure<Boolean> accept, Duration timeout ->
    long deadline = System.nanoTime() + timeout.toNanos()
    while (System.nanoTime() < deadline) {
        track()
        assert mvn.alive : "mn:test ended before $what:\n" + testLog.text
        if (accept()) {
            return
        }
        Thread.sleep(250)
    }
    assert false : "$what did not happen within $timeout\n" + testLog.text
}

def edit = { String body ->
    File source = new File(base, 'src/main/java/testcontinuous/Calculator.java')
    long previous = source.lastModified()
    source.text = """package testcontinuous;

public class Calculator {

    public int add(int a, int b) {
        return $body;
    }
}
"""
    // a watcher comparing modification times sees the edit even within the file system's resolution
    if (source.lastModified() <= previous) {
        source.setLastModified(previous + 2000)
    }
}

def seconds = { long since -> String.format('%.1f', (System.nanoTime() - since) / 1e9d) }

Duration rerun = Duration.ofSeconds(90)
try {
    long started = System.nanoTime()
    await('the initial run passed', passed, Duration.ofMinutes(4))
    println "the initial run reported after ${seconds(started)}s"

    long edited = System.nanoTime()
    edit('a * b + 1')
    await('the edit failed the affected test', failed, rerun)
    println "the breaking edit reported after ${seconds(edited)}s"
    def failure = new groovy.xml.XmlSlurper().parse(report).testcase.failure
    assert failure.@message.text().contains('two and two make four')

    long fixed = System.nanoTime()
    edit('a + b')
    await('the fix passed the affected test', passed, rerun)
    println "the fix reported after ${seconds(fixed)}s"

    // Maven is stopped as Ctrl+C would: the JVM running the goal, the parent of the launcher, is signalled
    track()
    ProcessHandle goal = seen.find { p -> p.alive && p.children().anyMatch { c -> c.children().count() == 0 } }
    assert goal != null : "no goal process among " + seen.collect { it.pid() }
    goal.destroy()
    assert mvn.waitFor(60, TimeUnit.SECONDS) : "Maven did not stop"
    long deadline = System.nanoTime() + Duration.ofSeconds(30).toNanos()
    while (seen.any { it.alive } && System.nanoTime() < deadline) {
        Thread.sleep(250)
    }
    Collection<ProcessHandle> leftover = seen.findAll { it.alive }
    assert leftover.isEmpty() : "processes left running: " + leftover.collect { it.pid() + " " + it.info().command().orElse('') }
    String text = testLog.text
    assert !text.contains("BUILD FAILURE") && !text.contains("Exception in thread")
    println "mn:test ran for ${seconds(started)}s"
} finally {
    // a failed run leaves nothing behind
    track()
    seen.toList().reverse().each { it.destroyForcibly() }
}
