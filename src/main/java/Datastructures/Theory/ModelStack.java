package Datastructures.Theory;

import Algorithms.Propagators.TruthPropagator;
import Datastructures.Symboltable;
import InferenceSteps.Conflict;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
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
    private long[] currentModel;

    private ArrayList<HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>>> propagatorStack = null;
    private HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>> currentPropagators = null;


    /**
     * Registers a truth propagator for the specified literal at the current model stack level.
     * The propagator is invoked when the literal is made true and may return a conflict if
     * propagation detects an inconsistency.
     * <br>
     * The stack is a list of maps, one for each level.
     * Each map maps a literal to a list of propagators for this literal.
     * Storage is allocated only when a propagator is actually added.
     *
     * @param literal the literal whose truth assignment should trigger the propagator
     * @param propagator the function to run for propagation, receiving the accumulated true literals
     *                   and returning a conflict when propagation fails
     */
    public void addTruthPropagator(int literal, Function<IntArrayList, Conflict> propagator) {
        ArrayList<Function<IntArrayList, Conflict>> list;
        if(propagatorStack == null) {
            for(int lev = 0; lev < level; lev++) propagatorStack.add(null);
            propagatorStack.add(new HashMap<>());
            currentPropagators = propagatorStack.get(level);
            list = new ArrayList<>();
            currentPropagators.put(literal, list);
            list.add(propagator);
            return;}
        if(currentPropagators == null) {
            currentPropagators =  new HashMap<>();
            propagatorStack.set(level, currentPropagators);
            list = new ArrayList<>();
            currentPropagators.put(literal, list);}
        else list = currentPropagators.get(literal);
        if(list == null) {
            list = new ArrayList<>();
            currentPropagators.put(literal, list);}
        list.add(propagator);}


    public ModelStack(int predicates) {
        assert predicates > 0;
        this.predicates = predicates;
        this.modelSize = (predicates + 32) >>> 5;   // predicates are 1-based: indices 0..predicates
        currentModel = new long[modelSize];
        modelStack.add(currentModel);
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

    public Conflict makeTrue(int literal, InferenceStep inferenceStep, IntArrayList trueLiterals) {
        set(Math.abs(literal), literal > 0 ? 3 : 2);
        return null;
    }
    public void makeTrue(int literal, InferenceStep inferenceStep) {
        set(Math.abs(literal), literal > 0 ? 2 : 3);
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


    private void popPropagators() {
        assert level > 0;
        currentPropagators = propagatorStack.get(level-1);}

    /**
     * Saves the current set of truth propagators for the current stack level.
     *
     * If propagator stack storage is unavailable, no action is taken. If there are
     * no current propagators, a null entry is stored for the current level. Otherwise,
     * the current propagator map is copied and stored at the current level, with each
     * literal's propagator list cloned so later changes to the current level do not
     * mutate the saved lists for that level.
     */
    private void pushPropagators() {
        if(propagatorStack == null) return;
        if(currentPropagators == null) {
            if(propagatorStack.size() <= level) propagatorStack.add(null);
            else propagatorStack.set(level,null);
            return;}
        HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>>
                newPropagators = (HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>>)
                currentPropagators.clone();
        if(propagatorStack.size() <= level) propagatorStack.add(newPropagators);
        else propagatorStack.set(level,newPropagators);
        for(Map.Entry<Integer, ArrayList<Function<IntArrayList, Conflict>>> entry :
                currentPropagators.entrySet())
            newPropagators.put(entry.getKey(),
                    (ArrayList<Function<IntArrayList, Conflict>>) entry.getValue().clone());
        currentPropagators = newPropagators;}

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



    public boolean hasTruthPropagator(int literal) {
        return false;
    }

    public InferenceStep getInferenceStep(int literal) {return null;}


}
