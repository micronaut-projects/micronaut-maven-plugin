package testgenerated;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class GeneratedCalculatorTest {

    @Test
    void adds() {
        assertEquals(4, new Calculator().add(2, 2));
    }

    @Test
    void addsWrongly() {
        assertEquals(5, new Calculator().add(2, 2), "two and two make four");
    }
}
