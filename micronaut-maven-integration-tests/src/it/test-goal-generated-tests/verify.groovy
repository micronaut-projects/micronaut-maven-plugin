// every test source is generated under the build directory: the tests are still found, and a failing one fails the build
File log = new File(basedir, 'build.log')
assert log.exists()
assert log.text.contains("BUILD FAILURE")
assert log.text.contains("The tests did not pass (status 1)")

Properties manifest = new Properties()
new File(basedir, 'target/micronaut-dev/test/dev.properties').withInputStream { manifest.load(it) }
String sep = File.separator
String root = manifest.'micronaut.dev.test.sources.java'
assert root.endsWith('target' + sep + 'generated-test-sources')
assert manifest.'micronaut.dev.test.compile.java.output'.endsWith('target' + sep + 'test-classes')
// the root holds the build's processor output: the embedded compilation writes what the processors generate elsewhere
String processorOutput = manifest.'micronaut.dev.test.compile.java.generated-sources'
assert !processorOutput.startsWith(root + sep) : processorOutput

File report = new File(basedir, 'target/surefire-reports/TEST-testgenerated.GeneratedCalculatorTest.xml')
assert report.exists()
def suite = new groovy.xml.XmlSlurper().parse(report)
assert suite.@tests.toInteger() == 2
assert suite.@failures.toInteger() == 1
assert suite.testcase.find { it.failure.size() > 0 }.failure.@message.text().contains('two and two make four')
