File log = new File(basedir, 'build.log')
assert log.exists()
String text = log.text
// mn:run from an aggregator without the Test Resources version: the application it selects is configured and runs
assert text.contains("BUILD SUCCESS") : "Build did not succeed"
assert !text.contains("testResourcesVersion") : "the aggregator's missing Test Resources version failed the goal"
assert text.contains("test resources server uri=null") : "The application did not run"
