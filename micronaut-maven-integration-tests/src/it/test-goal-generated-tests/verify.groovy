// every test source is generated under the build directory: the tests are still found, and a failing one fails the build
File log = new File(basedir, 'build.log')
assert log.exists()
assert log.text.contains("BUILD FAILURE")
assert log.text.contains("The tests did not pass (status 1)")

Properties manifest = new Properties()
new File(basedir, 'target/micronaut-dev/test/dev.properties').withInputStream { manifest.load(it) }
String sep = File.separator
assert manifest.'micronaut.dev.test.sources.java'.endsWith('generated-test-sources' + sep + 'copied')
assert manifest.'micronaut.dev.test.compile.java.output'.endsWith('target' + sep + 'test-classes')

File report = new File(basedir, 'target/surefire-reports/TEST-testgenerated.GeneratedCalculatorTest.xml')
assert report.exists()
def suite = new groovy.xml.XmlSlurper().parse(report)
assert suite.@tests.toInteger() == 2
assert suite.@failures.toInteger() == 1
assert suite.testcase.find { it.failure.size() > 0 }.failure.@message.text().contains('two and two make four')
