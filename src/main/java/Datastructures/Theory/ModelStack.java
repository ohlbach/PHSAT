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
import java.util.function.Consumer;

/** maintains a stack of models.
 * Each model is stored as pairs of bits (values 0..3) in a long[] array.
 * Each long holds 32 bit pairs. Pair i is located in the long[] array at index i/32,
 * at bit position 2*(i%32).
 * <br>
 * Each predicate may be associated with a list of so-called propagators.
 * (Equivalences, and-gates, or-gate, xor-gates).
 * The propagators are used to derive new true literals from given truth assignments for literals.
 * Models and propagators are stored in a stack with push and pop operations.
 * This way on can assume the truth of a literal and after detecting a conflict, the truth assignment can be undone.
 * It is even possible to derive in new truth propagators at every level of a search
 * and later remove them in a pop-operation.
 * <br>
 * In addition, the class supports the recording of inference steps.
 */
public class ModelStack {
    /** the total number of predicates */
    private final int predicates;
    /** the size of the long[] model array */
    private final int modelSize; // (predicates/32)+1
    //** the recursion level */
    private int level = 0;
    /** optionally a symbol table */
    public Symboltable symboltable;
    /** if extendModel is true then the model is extended to satisfy the equivalences. */
    public boolean extendModel = false;
    /** if true then the reasoning steps are stored */
    public boolean trackReasoning;
    /** if non-null then  the reasoning steps are printed */
    public Consumer<String> monitor;
    /** the stack of models */
    private final ArrayList<long[]> modelStack = new ArrayList<>();
    /** the current model */
    private long[] currentModel;
    /** the stack of propagator functions */
    private ArrayList<HashMap<Integer, ArrayList<TruthPropagator>>> propagatorStack = null;
    /** maps predicates to lists of propagator functions */
    private HashMap<Integer, ArrayList<TruthPropagator>> currentPropagators = null;
    /** optionally stores the inference steps */
    private InferenceStep[] inferenceSteps = null;


    /**
     * Creates a model stack for the specified number of predicates and initializes
     * the current model storage. When reasoning tracking is enabled, storage for
     * inference steps is allocated for predicate assignments.
     *
     * @param predicates the number of predicates supported by this model stack; must be greater than zero
     * @param trackReasoning whether inference steps should be recorded for assignments
     * @param symboltable the symbol table used to resolve symbols associated with predicates
     * @param monitor the consumer used for monitoring or diagnostic messages
     */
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

    /**
     * Pushes the current model and propagators onto the stack.
     */
    public void push() {
        pushModel();
        pushPropagators();}

    /**
     * Pops the current model and propagators from the stack.
     */
    public void pop() {
        popModel();
        popPropagators();}


    /** pushes the current model onto the stack.
     * The current model is copied such that it can be modified without affecting the previous models.
     * Arrays of previously popped levels are reused.
     */
    public void pushModel() {
        if(level < modelStack.size()) modelStack.set(level,currentModel);
        else modelStack.add(currentModel);
        currentModel =  Arrays.copyOf(currentModel, modelSize);
        ++level;}

    /** The last model at the modelStack becomes the new current model.
     * The level is decremented.
     * The modelStack itself is not modified in order to reuse the storage space.*/
    public void popModel() {
        assert level > 0;
        currentModel = modelStack.get(--level);}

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
     * 0 or 1: undefined<br>
     * 2: false<br>
     * 3: true<br>
     *
     * @param predicate the predicate
     * @return the value of the bit pair (0..3).
     */
    private int read(int predicate) {
        return (int)((currentModel[predicate >>> 5] >>> ((predicate & 31) << 1)) & 3L);
    }

    /**
     * Makes the specified undefined literal true in the current model, optionally records
     * the inference step that justifies the assignment, and propagates the assignment to
     * registered truth propagators.
     *
     * @param literal the literal to assign as true; must currently be undefined
     * @param inferenceStep the inference step explaining the assignment, recorded when reasoning tracking is enabled
     * @param trueLiterals the list collecting literals made true during propagation
     * @return a conflict if propagation detects an inconsistency, otherwise null
     */
    public Conflict makeTrue(int literal, InferenceStep inferenceStep, IntArrayList trueLiterals) {
         int predicate = Math.abs(literal);
        assert isUndefined(predicate);
        set(predicate, literal > 0 ? 3 : 2);
        if(trackReasoning) inferenceSteps[predicate] = inferenceStep;
        return propagate(predicate, trueLiterals);}

    /**
     * Makes the specified undefined literal true in the current model, optionally records
     * the inference step that justifies the assignment, <br>
     * No truth propagation is done.
     *
     * @param literal the literal to assign as true; must currently be undefined
     * @param inferenceStep the inference step explaining the assignment, recorded when reasoning tracking is enabled
     */
    public void makeTrue(int literal, InferenceStep inferenceStep) {
        assert isUndefined(literal);
        set(Math.abs(literal), literal > 0 ? 3 : 2);
        if(trackReasoning && inferenceStep != null) inferenceSteps[Math.abs(literal)] = inferenceStep;
    }

    public Conflict makeTrue(int literal) {
        assert isUndefined(literal);
        set(Math.abs(literal), literal > 0 ? 3 : 2);
        return null;
    }

    /**
     * Determines whether the specified literal is true in the current model.
     * False as result may also indicate that the literal is undefined.
     *
     * @param literal the literal to test;
     * @return true if the literal is true in the current model, otherwise false
     */
    public boolean isTrue(int literal) {
        return literal > 0 ? read(literal) == 3 : read(-literal) == 2;}

    /**
     * Determines whether the specified literal is false in the current model.
     * False as result may also indicate that the literal is undefined.
     *
     * @param literal the literal to test;
     * @return true if the literal is false in the current model, otherwise false
     */
    public boolean isFalse(int literal) {
        return literal > 0 ? read(literal) == 2 : read(-literal) == 3;}

    /**
     * Determines whether the specified literal is undefined in the current model.
     *
     * @param literal the literal to test;
     * @return true if the literal is false in the current model, otherwise false
     */
    public boolean isUndefined (int literal) {
        return literal > 0 ? read(literal) < 2 : read(-literal) < 2;}

    /**
     * Returns the truth sign of the specified literal in the current model.
     * A positive result indicates that the literal is true, a negative result indicates
     * that the literal is false, and zero indicates that the underlying predicate has
     * no stored value.
     *
     * @param literal the literal whose truth sign is to be determined
     * @return 1 if the literal is true, -1 if the literal is false, or 0 if it is undefined
     */
    public int sign(int literal) {
        int status = read(Math.abs(literal));
        if(status == 0) return 0;
        if(literal > 0) return status == 3 ? 1 : -1;
        else            return status == 3 ? -1 : 1;}

    /**
     * Returns the inference step that led to the assignment of the specified literal.
     *
     * @param literal the literal whose inference step is to be determined
     * @return the inference step that led to the assignment of the specified literal, or null if the literal is undefined
     */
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
    public void addTruthPropagator(int literal, TruthPropagator propagator) {
        int predicate = Math.abs(literal);
        ArrayList<TruthPropagator> list;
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

    /**
     * Runs all truth propagators registered for the specified literal.
     *
     * @param literal the literal whose registered propagators should be invoked
     * @param trueLiterals the list of literals made true during propagation, passed to each propagator
     * @return the first conflict returned by a propagator, or null if no propagator is registered or no conflict is detected
     */
    public Conflict propagate(int literal, IntArrayList trueLiterals) {
        if(propagatorStack == null || currentPropagators == null) return null;
        ArrayList<TruthPropagator> propagators = currentPropagators.get(Math.abs(literal));
        if(propagators == null) return null;
        for(TruthPropagator propagator : propagators) {
            Conflict conflict = propagator.propagate(literal,trueLiterals);
            if(conflict != null) return conflict;}
        return null;}

    /**
     * Determines whether a truth propagator is registered for the predicate of the specified literal
     * in the current propagator set.
     *
     * @param literal the literal whose predicate is checked for a registered truth propagator
     * @return true if a truth propagator is registered for the predicate of the literal, otherwise false
     */
    public boolean hasTruthPropagator(int literal) {
        if(propagatorStack == null || currentPropagators == null) return false;
        return currentPropagators.get(Math.abs(literal)) != null;}

    /** the number of truth propagators registered for the predicate of the specified literal
     *
     * @param literal a literal
     * @return the number of truth propagators registered for the predicate of the specified literal
     */
    public int truthPropagatorsSize(int literal) {
        if(propagatorStack == null || currentPropagators == null) return 0;
        return currentPropagators.get(Math.abs(literal)).size();}

    /**
     * returns the assignment of  truth propagators to the previous level.
     */
    private void popPropagators() {
        assert level > 0;
        if(propagatorStack == null) return;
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
        HashMap<Integer, ArrayList<TruthPropagator>>
                newPropagators = (HashMap<Integer, ArrayList<TruthPropagator>>)
                currentPropagators.clone();
        if(propagatorStack.size() <= level) propagatorStack.add(newPropagators);
        else propagatorStack.set(level,newPropagators);
        for(Map.Entry<Integer, ArrayList<TruthPropagator>> entry :
                currentPropagators.entrySet())
            newPropagators.put(entry.getKey(),(ArrayList<TruthPropagator>) entry.getValue().clone());
        currentPropagators = newPropagators;}


    /**
     * Extends the current model by invoking matching truth propagators.
     *
     * Enables model extension and iterates over the current propagators, calling for
     * each propagator the extendModel() method.
     * <br>
     * The extendModel flag is set to true such that the propagator actually do model extension.
     *
     * @return the first conflict encountered during model extension, or null if no
     *         conflict occurs or the propagator stack is unavailable
     */
    public Conflict extendModel() {
        if(currentPropagators == null) return null;
        extendModel = true;
        Conflict conflict;
        for(Map.Entry<Integer, ArrayList<TruthPropagator>> entry : currentPropagators.entrySet()) {
            for(TruthPropagator propagator: entry.getValue()) {
                if(Math.abs(entry.getKey()) == propagator.predicate) {
                        conflict = propagator.extendModel();
                        if(conflict != null) return conflict;}}}
        return null;}

    /**
     * Checks the current propagators for a matching propagator that is not satisfied.
     *
     * @return the first matching unsatisfied truth propagator, or {@code null} if no such propagator is found or the propagator stack is unavailable
     */
    public TruthPropagator isSatisfied() {
        if(currentPropagators == null) return null;
        for(Map.Entry<Integer, ArrayList<TruthPropagator>> entry : currentPropagators.entrySet()) {
            for(TruthPropagator propagator: entry.getValue()) {
                if(Math.abs(entry.getKey()) == propagator.predicate) {
                    if(!propagator.isSatisfied()); return propagator;}}}
        return null;}


    /**  generates the model as a string.
     *
     * @return a string with the values of all bit pairs. */
   public String toString() {
        StringBuilder st = new StringBuilder();
        for(int predicate = 1; predicate <= predicates; ++predicate) {
            int value = read(predicate);
            if(value > 1) {
                if(!st.isEmpty()) st.append(",");
                st.append(Symboltable.toString(value == 3 ? predicate:-predicate,symboltable));}}
        return st.toString();
    }

    /**
     * Returns a newline-separated string representation of the current truth propagators
     * whose predicate matches the absolute value of their associated entry key.
     *
     * @return the formatted propagator descriptions, or an empty string if no propagator
     * stack is available
     */
    public String toStringPropagators() {
        if(currentPropagators == null) return "";
        StringBuilder st = new StringBuilder();
        for(Map.Entry<Integer, ArrayList<TruthPropagator>> entry : currentPropagators.entrySet()) {
            for(TruthPropagator propagator: entry.getValue()) {
                if(Math.abs(entry.getKey()) == propagator.predicate) {
                    st.append(propagator.toString()).append("\n");}}}
        return st.toString();
    }



}
