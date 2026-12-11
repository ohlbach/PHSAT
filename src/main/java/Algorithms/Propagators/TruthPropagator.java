package Algorithms.Propagators;

import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import InferenceSteps.InfConflict;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

import static InferenceSteps.Conflict.CONFLICT;

/**
 * Abstract base class for propagators that derive truth assignments from a
 * logical relationship between a predicate and its associated literals.
 * <br>
 * Examples are:
 * <ul>
 *     <li>AND propagator like p = q_1 &amp; ... &amp; q_n or just equality p = q </li>
 *     <li>OR propagator like p = q_1 or ... or q_n </li>
 *     <li>XOR propagator like p = q xor r</li>
 * </ul>
 * Once the left side predicate becomes true or false in the {@link ModelStack},
 * corresponding right-side literals also are made true or false.
 * <br>
 * If enough literals or the right side become true or false,
 * the left side predicate is also made true or false.
 * <br>
 * If, for example in an OR-propagator a literal on the right side is
 * yet unassigned in the {@link ModelStack}, but is forced to be true just by the other
 * equivalences, this is also propagated.
 * <br>
 * A truth propagator is registered with a {@link ModelStack} for a specific
 * predicate and is invoked when relevant literals become true. Concrete
 * subclasses define how truth is propagated when the predicate is true, when
 * the predicate is false, and when one of the related literals is true.
 *
 * Propagation methods add newly derived true literals to the supplied
 * {@code trueLiterals} list and return {@code 0} when propagation succeeds
 * without contradiction. A nonzero return value indicates a detected conflict
 * according to the concrete propagator implementation.
 *
 * The propagator may optionally retain source inference information for
 * reasoning and diagnostic output.
 *
 * Notice that a new truth-propagator may be inconsistent with the other
 * truth propagators (example: p = q; q = r; r = -p).
 * Therefore after creation of a TruthPropagator, {@code checkByPropagators} should be called.
 */
public abstract class TruthPropagator {
    final protected ModelStack modelStack;
    final protected boolean trackReasoning;
    final protected InferenceStep sourceStep;
    public final int predicate;
    public final Consumer<String> monitor ;
    public final Symboltable symboltable;
    public String connective;


    public TruthPropagator(int predicate, ModelStack modelStack, boolean trackReasoning,
                           InferenceStep sourceStep, Consumer<String> monitor, Symboltable symboltable) {
        this.predicate = predicate;
        this.modelStack = modelStack;
        this.trackReasoning = trackReasoning;
        this.sourceStep = sourceStep;
        this.monitor = monitor;
        this.symboltable = symboltable;
        modelStack.addTruthPropagator(predicate,(IntArrayList literals) -> {
            return modelStack.isTrue(predicate) ? propagatePosRight(literals) : propagateNegRight(literals);});

    }
    protected abstract Conflict propagatePosRight(IntArrayList trueLiterals);
    protected abstract Conflict propagateNegRight(IntArrayList trueLiterals);
    protected abstract Conflict propagateLeft(IntArrayList trueLiterals);


    public Conflict propagateTruth(int trueLiteral, IntArrayList trueLiterals) {
        assert(modelStack.isTrue(trueLiteral));
        if(trueLiteral == predicate) return propagatePosRight(trueLiterals);
        if(trueLiteral == -predicate) return propagateNegRight(trueLiterals);
        return propagateLeft(trueLiterals);
    }

    public Conflict checkByPropagators(int literal, IntArrayList trueLiterals) {
        IntArrayList posDerived = new IntArrayList();
        IntArrayList negDerived = new IntArrayList();
        InferenceStep[] posSteps = null; InferenceStep[] negSteps = null;
        modelStack.push();
        Conflict posResult = propagateTruth(literal, posDerived);
        if(posResult == null && trackReasoning) { // save inference steps before pop
            posSteps = new InferenceStep[posDerived.size()];
            for(int i = 0; i < posDerived.size(); i++) {
                posSteps[i] = modelStack.getInferenceStep(posDerived.get(i));}}
        modelStack.pop();

        modelStack.push();
        Conflict negResult = propagateTruth(-literal, negDerived);
        if(negResult == null && trackReasoning) { // save inference steps before pop
            negSteps = new InferenceStep[negDerived.size()];
            for(int i = 0; i < negDerived.size(); i++) {
                negSteps[i] = modelStack.getInferenceStep(negDerived.get(i));}}
        modelStack.pop();

        if(posResult != null && negResult != null) // contradiction
            return trackReasoning ? new ConfBothValues(literal, posResult, negResult) : CONFLICT;
        if(posResult == null && negResult == null) { // commonly derived literals become true
            for(int i = 0; i < posDerived.size(); ++i) {
                int derivedLiteral = posDerived.getInt(i);
                if(negDerived.contains(derivedLiteral)) {
                    modelStack.makeTrue(derivedLiteral, trackReasoning ?  posSteps[i] : null);
                    trueLiterals.add(derivedLiteral);}}}
        if(posResult == null)  { // only -literal causes contradiction
            makeTrue(literal,posDerived,negResult,trueLiterals,posSteps);}
        if(negResult == null)  { // only +literal causes contradiction
            makeTrue(-literal,negDerived,posResult,trueLiterals,negSteps);}
        return null;}

    private void makeTrue(int literal, IntArrayList derivedLiterals, Conflict conflict,
                          IntArrayList trueLiterals, InferenceStep[] inferenceSteps) {
        modelStack.makeTrue(literal,
                trackReasoning ? new InfConflict(literal, conflict) : null);
        trueLiterals.add(literal);
        for(int i = 0; i < derivedLiterals.size(); ++i) {
            int derivedLiteral = derivedLiterals.getInt(i);
            modelStack.makeTrue(derivedLiteral,
                    inferenceSteps != null ? inferenceSteps[i] : null);
            trueLiterals.add(derivedLiteral);}
    }

    public static int[] getTruths(int[] literals, ModelStack modelStack) {
        int[] truths = new int[literals.length];
        for(int i = 0; i < literals.length; ++i) {
            if(modelStack.isUndefined(literals[i])) truths[i] = 0;
            else truths[i] = modelStack.isTrue(literals[i]) ? 1 : -1;}
        return truths;}

    public static String getTruthString(int predTruth, int[] literals, int[] litTruths,
                                        TruthPropagator propagator) {
        StringBuilder st = new StringBuilder();
        if(predTruth == 0) st.append(Symboltable.toString(propagator.predicate,propagator.symboltable));
        else st.append(predTruth == 1 ? "⊤(" : "⊥(").append(Symboltable.toString(propagator.predicate,propagator.symboltable)).append(") == ");
        for(int i = 0; i < literals.length; ++i) {
            int literal = literals[i];
            if(litTruths[i] == 0)
                st.append(Symboltable.toString(literal,propagator.symboltable));
            else
                st.append(litTruths[i] == 1 ? "⊤(" : "⊥(").
                    append(Symboltable.toString(literal,propagator.symboltable)).append(")");
            st.append(propagator.connective);}
        return st.toString().substring(0,st.length()-propagator.connective.length());
    }

    /**
     * Returns a string representation of this equivalence.
     *
     * @return the string representation of this equivalence.
     */
    public String toString(int[] literals) {
        StringBuilder st = new StringBuilder();
        st.append(Symboltable.toString(predicate,symboltable)).append(") == ");
        for(int i = 0; i < literals.length; ++i) {
            int literal = literals[i];
            st.append(Symboltable.toString(literal,symboltable));
            st.append(connective);}
        return st.toString().substring(0,st.length()-connective.length());}

    /**
     * Returns an extended string representation of this equivalence using the specified
     * symbol table to resolve the predicate and literal symbols. If inference and
     * equivalence information is available, it is appended as source information.
     *
     * @return an extended string representation of this equivalence, including source information when available
     */
    public String toStringWithSource() {
        String st = toString();
        if(sourceStep != null)
            st += "\nSource:\n" + sourceStep.toString(symboltable);
        return st;}
}
