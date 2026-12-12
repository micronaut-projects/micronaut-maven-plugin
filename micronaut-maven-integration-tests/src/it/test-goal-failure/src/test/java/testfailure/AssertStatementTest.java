package testfailure;

import org.junit.jupiter.api.Test;

class AssertStatementTest {

    @Test
    void failsOnAnAssertStatement() {
        int sum = new Calculator().add(2, 2);
        assert sum == 5 : "an assert statement runs in the tests";
    }
}
