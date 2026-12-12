package Datastructures.Theory;

import Algorithms.Propagators.TruthPropagator;
import Datastructures.Symboltable;
import InferenceSteps.Conflict;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.function.Function;

/** Stores pairs of bits (values 0..3) compactly in a long[] array.
 * <br>
 * Each long holds 32 bit pairs. Pair i is located in the long at index i/32,
 * at bit position 2*(i%32).
 */
public class ModelStack {

    private int predicates;
    private int modelSize;
    private int level = 0;
    public long startTime = 0;
    public Symboltable symboltable;

    private ArrayList<long[]> modelStack = new ArrayList<long[]>();



    public ModelStack(int predicates) {
        assert predicates > 0;
        this.predicates = predicates;
        this.modelSize = (predicates + 32) >>> 5;   // predicates are 1-based: indices 0..predicates
        modelStack.add(new long[modelSize]);
    }
    /** pushes a new level onto the stack. The new level starts as a copy of the current model.
     * <br>
     * Arrays of previously popped levels are reused.
     */
    public void push() {
        long[] current = modelStack.get(level);
        ++level;
        if(level == modelStack.size())
            modelStack.add(Arrays.copyOf(current, modelSize));
        else System.arraycopy(current, 0, modelStack.get(level), 0, modelSize);}

    /** removes the top level. The model of the level below becomes current again. */
    public void pop() {
        assert level > 0 : "pop on empty ModelStack";
        level--;}

    /** sets the bit pair at the given predicate to the given value.
     *
     * @param predicate the predicate of the bit pair (0 &le; predicate &lt; size).
     * @param value the new value (only the lowest two bits are used: 0..3).
     */
    public void set(int predicate, int value) {
        int arrayIndex = predicate >>> 5;          // predicate / 32
        int shift      = (predicate & 31) << 1;    // 2 * (predicate % 32)
        long[] model = modelStack.get(level);
        model[arrayIndex] = (model[arrayIndex] & ~(3L << shift)) | (((long)(value & 3)) << shift);
    }

    /** reads the bit pair at the given predicate.
     *
     * @param predicate the predicate of the bit pair (0 &le; predicate &lt; size).
     * @return the value of the bit pair (0..3).
     */
    private int read(int predicate) {
        return (int)((modelStack.get(level)[predicate >>> 5] >>> ((predicate & 31) << 1)) & 3L);
    }
    private int read(long[] model, int predicate) {
        return (int)((model[predicate >>> 5] >>> ((predicate & 31) << 1)) & 3L);
    }

    public Conflict makeTrue(int literal, InferenceStep inferenceStep) {
        set(Math.abs(literal), literal > 0 ? 3 : 2);
        return null;
    }

    public boolean isTrue(int literal) {
        return literal > 0 ? read(literal) == 3 : read(-literal) == 2;}

    public boolean isFalse(int literal) {
        return literal > 0 ? read(literal) == 2 : read(-literal) == 3;}


    public boolean isUndefined (int literal) {
        return literal > 0 ? read(literal) < 2 : read(-literal) < 2;}

    public int sign(int literal) {
        int status = read(Math.abs(literal));
        if(status == 0) return 0;
        if(literal > 0) return status == 3 ? 1 : -1;
        else            return status == 3 ? -1 : 1;}

    /** @return a string with the values of all bit pairs. */
   public String toString(Symboltable symboltable) {
        StringBuilder st = new StringBuilder();
        long[] model = modelStack.get(level);
        for(int predicate = 1; predicate <= predicates; ++predicate) {
            int value = read(model,predicate);
            if(value > 1) {
                if(st.length() > 0) st.append(",");
                st.append(Symboltable.toString(value == 3 ? predicate:-predicate,symboltable));}}
        return st.toString();
    }

    private HashMap<Integer, TruthPropagator> truthPropagators = new HashMap<>();

    public void addTruthPropagator(int literal, TruthPropagator truthPropagator) {
        truthPropagators.put(Math.abs(literal), truthPropagator);
    }

    public void addTruthPropagator(int literal, Function<IntArrayList, Conflict> truthPropagator) {

    }

    public boolean hasTruthPropagator(int literal) {
        return false;
    }

    public InferenceStep getInferenceStep(int literal) {return null;}

    private void propagateTruth(int literal, IntArrayList trueLiterals) {
        TruthPropagator truthPropagator = truthPropagators.get(Math.abs(literal));
        if(truthPropagator != null) truthPropagator.propagateTruth(literal,trueLiterals);
    }


}
