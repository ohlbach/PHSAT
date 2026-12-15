package Algorithms.Propagators.AndPropagators;

import Datastructures.Theory.ModelStack;
import it.unimi.dsi.fastutil.ints.IntArrayList;
import junit.framework.TestCase;

import java.util.function.Consumer;

public class AndPropagatorTest extends TestCase {
    private Consumer<String> monitor = (message -> System.out.println(message));

    public void testIsEquivalence() {
    }

    public void testPropagatePosRight() {
        System.out.println("PropagatePosRight");
        ModelStack mstack = new ModelStack(100,true,null,monitor);
        AndPropagator andPropagator = new AndPropagator(5,new int[]{6,7},mstack,null);
        assertTrue(mstack.hasTruthPropagator(5));
        assertTrue(mstack.hasTruthPropagator(6));
        assertTrue(mstack.hasTruthPropagator(7));
        assertFalse(mstack.hasTruthPropagator(8));
        IntArrayList trueLiterals = new IntArrayList();
        System.out.println("MKA");
        mstack.makeTrue(5,null, trueLiterals);
        //assertEquals("",trueLiterals.toString());
        assertTrue(mstack.isTrue(5));
        assertTrue(mstack.isTrue(6));
        assertTrue(mstack.isTrue(7));


    }

    public void testPropagateNegRight() {
    }

    public void testPropagateLeft() {
    }
}