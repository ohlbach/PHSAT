package Datastructures.Theory;

import Datastructures.Symboltable;
import InferenceSteps.Conflict;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Consumer;
import java.util.function.Function;

/** Stores pairs of bits (values 0..3) compactly in a long[] array.
 * <br>
 * Each long holds 32 bit pairs. Pair i is located in the long at index i/32,
 * at bit position 2*(i%32).
 */
public class ModelStack {

    private final int predicates;
    private final int modelSize; // (predicates/32)+1
    private int level = 0;
    public Symboltable symboltable;
    public boolean trackReasoning;
    public Consumer<String> monitor;
    private final ArrayList<long[]> modelStack = new ArrayList<>();
    private long[] currentModel;

    private ArrayList<HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>>> propagatorStack = null;
    private HashMap<Integer, ArrayList<Function<IntArrayList, Conflict>>> currentPropagators = null;

    private InferenceStep[] inferenceSteps = null;


    public ModelStack(int predicates, boolean trackReasoning, Symboltable symboltable, Consumer<String> monitor) {
        assert predicates > 0;
        this.predicates = predicates;
        this.trackReasoning = trackReasoning;
        this.symboltable = symboltable;
        this.monitor = monitor;
        this.modelSize = (predicates >>> 5) + 1; // (predicates/32)+1
        currentModel = new long[modelSize];
        if(trackReasoning) inferenceSteps = new InferenceStep[predicates+1];
    }

    /** pushes the current model onto the stack.
     * The current model is copied such that it can be modified without affecting the previous models.
     * Arrays of previously popped levels are reused.<br>
     * The propagators are pushed as well.
     */
    public void push() {
        currentModel =  Arrays.copyOf(currentModel, modelSize);
        if(level == modelStack.size()) modelStack.add(currentModel );
        else modelStack.set(level,currentModel);
        pushPropagators();
        ++level;}

    /** The last model at the modelStack becomes the new current model.
     * The level is decremented.
     * The modelStack itself is not modified in order to reuse the storage space.
     * The propagators are popped as well.*/
    public void pop() {
        assert level > 0 :
        currentModel = modelStack.get(level-1);
        popPropagators();
        --level;}

    /** sets the bit pair at the given predicate to the given value.
     *
     * @param predicate the predicate of the bit pair (1 &le; predicate &lt; size).
     * @param value the new value &le; 1 undecided, 2: false, 3: true
     */
    public void set(int predicate, int value) {
        assert predicate > 0;
        assert value <= 3;
        int arrayIndex = predicate >>> 5;          // predicate / 32
        int shift      = (predicate & 31) << 1;    // shift to the predicate's position in the array element.
        currentModel[arrayIndex] = (currentModel[arrayIndex] & ~(3L << shift)) | (((long)value) << shift);
    }

    /** reads the bit pair at the given predicate.
     *
     * @param predicate the predicate of the bit pair (0 &le; predicate &lt; size).
     * @return the value of the bit pair (0..3).
     */
    private int read(int predicate) {
        return (int)((currentModel[predicate >>> 5] >>> ((predicate & 31) << 1)) & 3L);
    }

    public Conflict makeTrue(int literal, InferenceStep inferenceStep, IntArrayList trueLiterals) {
        assert isUndefined(literal);
        set(Math.abs(literal), literal > 0 ? 3 : 2);
        if(trackReasoning) inferenceSteps[Math.abs(literal)] = inferenceStep;
        return propagate(literal, trueLiterals);
    }
    public void makeTrue(int literal, InferenceStep inferenceStep) {
        assert isUndefined(literal);
        set(Math.abs(literal), literal > 0 ? 2 : 3);
        if(trackReasoning) inferenceSteps[Math.abs(literal)] = inferenceStep;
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

    public InferenceStep getInferenceStep(int literal) {
        if(trackReasoning) { // inferenceSteps may contain irrelevant steps
            return isUndefined(literal)?  null : inferenceSteps[Math.abs(literal)];}
        return null;}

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
        int predicate = Math.abs(literal);
        ArrayList<Function<IntArrayList, Conflict>> list;
        if(propagatorStack == null) {
            propagatorStack = new ArrayList<>();
            for(int lev = 0; lev < level; lev++) propagatorStack.add(null);
            propagatorStack.add(new HashMap<>());
            currentPropagators = propagatorStack.get(level);
            list = new ArrayList<>();
            currentPropagators.put(predicate, list);
            list.add(propagator);
            return;}
        if(currentPropagators == null) {
            currentPropagators =  new HashMap<>();
            propagatorStack.set(level, currentPropagators);
            list = new ArrayList<>();
            currentPropagators.put(predicate, list);}
        else list = currentPropagators.get(predicate);
        if(list == null) {
            list = new ArrayList<>();
            currentPropagators.put(predicate, list);}
        list.add(propagator);}


    public Conflict propagate(int literal, IntArrayList trueLiterals) {
        if(propagatorStack == null || currentPropagators == null) return null;
        ArrayList<Function<IntArrayList, Conflict>> propagators = currentPropagators.get(Math.abs(literal));
        if(propagators == null) return null;
        for(Function<IntArrayList, Conflict> propagator : propagators) {
            Conflict conflict = propagator.apply(trueLiterals);
            if(conflict != null) return conflict;}
        return null;}

    public boolean hasTruthPropagator(int literal) {
        if(propagatorStack == null || currentPropagators == null) return false;
        return currentPropagators.get(Math.abs(literal)) != null;}


    private void popPropagators() {
        assert level > 0;
        currentPropagators = propagatorStack.get(level-1);}

    /**
     * Saves the current set of truth propagators for the current stack level.
     * <br>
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
        for(int predicate = 1; predicate <= predicates; ++predicate) {
            int value = read(predicate);
            if(value > 1) {
                if(!st.isEmpty()) st.append(",");
                st.append(Symboltable.toString(value == 3 ? predicate:-predicate,symboltable));}}
        return st.toString();
    }



}
