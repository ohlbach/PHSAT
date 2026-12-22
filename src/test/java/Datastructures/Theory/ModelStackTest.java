package Datastructures.Theory;

import junit.framework.TestCase;

import java.util.function.Consumer;

public class ModelStackTest extends TestCase {
    private Consumer<String>  monitor = (message -> System.out.println(message)); ;


    public void testSet() {
        System.out.println("set, read, true, false");
        ModelStack mstack = new ModelStack(100,true,null,monitor);
        mstack.set(1,3); // true
        assertTrue(mstack.isTrue(1));
        assertFalse(mstack.isTrue(-1));
        assertFalse(mstack.isFalse(1));
        assertTrue(mstack.isFalse(-1));
        assertFalse(mstack.isUndefined(1));
        assertTrue(mstack.isUndefined(2));

        mstack.set(50,2); // false
        assertFalse(mstack.isTrue(50));
        assertTrue(mstack.isTrue(-50));
        assertTrue(mstack.isFalse(50));
        assertFalse(mstack.isFalse(-50));
        assertFalse(mstack.isUndefined(50));
        assertFalse(mstack.isUndefined(-50));

        mstack.set(31,2); // false
        mstack.set(32,3); // true
        assertFalse(mstack.isTrue(31));
        assertTrue(mstack.isTrue(32));
        assertTrue(mstack.isFalse(31));
        assertFalse(mstack.isFalse(32));
        assertFalse(mstack.isUndefined(31));
        assertFalse(mstack.isUndefined(32));

        mstack.set(100,3);
        assertTrue(mstack.isTrue(100));
        assertFalse(mstack.isTrue(-100));
        assertFalse(mstack.isFalse(100));
        assertTrue(mstack.isFalse(-100));

        System.out.println(mstack.toString());
    }

    public void testMakePush() {
        System.out.println("push, pop");
        ModelStack mstack = new ModelStack(50,false,null,null);
        mstack.set(5,3);
        assertTrue(mstack.isTrue(5));
        mstack.pushModel();
        assertTrue(mstack.isTrue(5));
        mstack.set(50,3);
        assertTrue(mstack.isTrue(50));
        mstack.popModel();
        assertTrue(mstack.isTrue(5));
        assertFalse(mstack.isTrue(50));
        assertTrue(mstack.isUndefined(50));

        mstack.pushModel();
        mstack.set(10,2);
        mstack.pushModel();
        mstack.set(32,2);
        assertTrue(mstack.isTrue(5));
        assertTrue(mstack.isFalse(10));
        assertTrue(mstack.isFalse(32));
        mstack.popModel();
        assertTrue(mstack.isTrue(5));
        assertTrue(mstack.isFalse(10));
        assertTrue(mstack.isUndefined(32));
        mstack.popModel();
        assertTrue(mstack.isTrue(5));
        assertTrue(mstack.isUndefined(10));
        assertTrue(mstack.isUndefined(32));
    }



    public void testMakeTrue() {
    }

    public void testTestMakeTrue() {
    }

    public void testGetInferenceStep() {
    }

    public void testAddTruthPropagator() {
    }

    public void testPropagate() {
    }

    public void testHasTruthPropagator() {
    }
}