package Algorithms.Propagators.AndPropagators;

import Datastructures.Theory.ModelStack;
import it.unimi.dsi.fastutil.ints.IntArrayList;
import junit.framework.TestCase;

import java.util.function.Consumer;

public class AndPropagatorTest extends TestCase {
    private Consumer<String> monitor = (message -> System.out.println(message));

    public void testIsEquivalence() {
    }

    public void testPropagatePosRight1() {
        System.out.println("PropagatePosRight1");
        ModelStack mstack = new ModelStack(100,true,null,monitor);
        AndPropagator andPropagator = new AndPropagator(5,new int[]{6,7},mstack,null);
        assertTrue(mstack.hasTruthPropagator(5));
        assertTrue(mstack.hasTruthPropagator(6));
        assertTrue(mstack.hasTruthPropagator(7));
        assertFalse(mstack.hasTruthPropagator(8));
        IntArrayList trueLiterals = new IntArrayList();
        mstack.makeTrue(5,null, trueLiterals);
        assertEquals("[6, 7]",trueLiterals.toString());
        assertTrue(mstack.isTrue(5));
        assertTrue(mstack.isTrue(6));
        assertTrue(mstack.isTrue(7));


    }
    public void testPropagatePosRight2() {
        System.out.println("PropagatePosRight2");
        ModelStack mstack = new ModelStack(100, true, null, monitor);
        AndPropagator andPropagator = new AndPropagator(1, new int[]{31, 32}, mstack, null);
        andPropagator = new AndPropagator(31, new int[]{61, 62}, mstack, null);
        andPropagator = new AndPropagator(32, new int[]{99, -100}, mstack, null);
        IntArrayList trueLiterals = new IntArrayList();
        mstack.makeTrue(1,null, trueLiterals);
        assertEquals("1,31,32,61,62,99,-100",mstack.toString());
    }
        public void testPropagateNegRight1() {
            System.out.println("PropagateNegRight1");
            ModelStack mstack = new ModelStack(100,true,null,monitor);
            AndPropagator andPropagator = new AndPropagator(5,new int[]{6,7},mstack,null);
            IntArrayList trueLiterals = new IntArrayList();
            assertNull(mstack.makeTrue(-5,null, trueLiterals));
            assertEquals("-5",mstack.toString());
            assertNull(mstack.makeTrue(6,null, trueLiterals));
            assertEquals("-5,6,-7",mstack.toString());
    }

    public void testPropagateLeft1() {
        System.out.println("PropagateLeft1");
        ModelStack mstack = new ModelStack(100, true, null, monitor);
        AndPropagator andPropagator = new AndPropagator(1, new int[]{10, 11}, mstack, null);
        IntArrayList trueLiterals = new IntArrayList();
        mstack.makeTrue(11,null, trueLiterals);
        assertTrue(trueLiterals.isEmpty());
        assertEquals("11",mstack.toString());
        mstack.makeTrue(10,null, trueLiterals);
        assertFalse(trueLiterals.isEmpty());
        assertEquals("1,10,11",mstack.toString());
        mstack.pushModel();
        andPropagator = new AndPropagator(20, new int[]{21, 22}, mstack, null);
        trueLiterals = new IntArrayList();
        mstack.makeTrue(-22,null, trueLiterals);
        assertFalse(trueLiterals.isEmpty());
        assertEquals("1,10,11,-20,-22",mstack.toString());
    }

    public void testPropagateLiterals() {
        System.out.println("PropagateLiterals2");
        ModelStack mstack = new ModelStack(10, true, null, monitor);
        AndPropagator andPropagator = new AndPropagator(1, new int[]{2, 3}, mstack, null);
        andPropagator = new AndPropagator(2, new int[]{4, 5}, mstack, null);
        andPropagator = new AndPropagator(5, new int[]{6, 7}, mstack, null);
        IntArrayList trueLiterals = new IntArrayList();
        mstack.makeTrue(-7, null, trueLiterals);
        assertEquals("-1,-2,-5,-7", mstack.toString());
        assertEquals("[-5, -2, -1]", trueLiterals.toString());
    }
    }