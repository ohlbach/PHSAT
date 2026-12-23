package Algorithms.Propagators.XorPropagators;

import Algorithms.Propagators.ConflictAtPropagation;
import Algorithms.Propagators.ConflictTrueFalse;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import static InferenceSteps.Conflict.CONFLICT;

/**
 * Propagates truth assignments for a predicate defined as the exclusive disjunction of two operand literals.
 * <br>
 * The represented constraint is that the predicate is true exactly when one, and
 * only one, of the two operand literals is true. When the predicate or either
 * operand becomes assigned, this propagator derives any logically forced
 * assignments for the remaining literals and reports conflicts when the current
 * model state violates the XOR relation.
 * <br>
 * The propagator supports propagation in both directions. A known predicate value
 * can force one operand from the other, and known operand values can force the
 * predicate. When reasoning tracking is enabled, inferred assignments are
 * accompanied by XOR-specific inference objects so that the derivation can be
 * explained later.
 * <br>
 * Conflicts are reported when the predicate value is incompatible with the
 * current truth values of the operand literals, or when delegated propagation
 * through dependent truth propagators detects an inconsistency.
 */
public class XorPropagator extends TruthPropagator {
    /** a literal of the XOR relation */
    private final int literal1;
    /** a literal of the XOR relation */
    private final int literal2;
    /** used to return a second result from a method to the calling method.*/
    private final boolean[] ready = new boolean[]{false};

    /**
     * Creates a propagator for an XOR equivalence whose predicate is defined by the
     * exclusive disjunction of two operand literals. The propagator is registered
     * with the model stack for the predicate and both operand literals so that truth
     * assignments can trigger the corresponding XOR propagation logic.
     *
     * @param predicate the positive predicate identifier representing the XOR expression
     * @param literal1 the first operand literal of the XOR expression
     * @param literal2 the second operand literal of the XOR expression
     * @param modelStack the model stack used to query and update literal truth values
     * @param xorEquivalence the inference step used as the source for XOR-based reasoning
      */
    public XorPropagator(int predicate, int literal1, int literal2, ModelStack modelStack,
                         InfXorEquivalence xorEquivalence) {
        assert predicate > 0;
        super(predicate, new int[]{literal1,literal2}, modelStack, xorEquivalence);
        connective = " ⊕ ";
        this.literal1 = literal1;
        this.literal2 = literal2;
        modelStack.addTruthPropagator(literal1, this::propagateEqLiterals);
        modelStack.addTruthPropagator(literal2, this::propagateEqLiterals);
    }

    /**
     * Propagates the consequences of the XOR predicate being true to its operand literals.
     * When the predicate is true, the two operand literals must have opposite truth values.
     * If one operand is already assigned, this method infers the opposite assignment for
     * the other operand when possible. If both operands are assigned inconsistently with
     * the XOR constraint, a conflict is returned.
     *
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return the detected conflict, or {@code null} if propagation completes without conflict
     */
    @Override
    protected Conflict propagatePosPredicate(IntArrayList trueLiterals) {
        assert modelStack.isTrue(predicate);
        if(blockMe) return null;
        Conflict conflict;
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        if (sign1 == -sign2) return null; // condition satisfied
        if(sign1 != 0 && sign1 == sign2) // both true or both false: conflict
            return trackReasoning ? new ConflictAtPropagation(1, eqLiterals, new int[]{sign1,sign2},this) : CONFLICT;

        if(sign1 != 0 || sign2 != 0) {
            int literal = sign1 == 0 ? -sign2*literal1 : -sign1*literal2;
            blockMe = true;
            trueLiterals.add(literal);
            conflict = modelStack.makeTrue(literal,
                    trackReasoning ? new InfPropagator(1, eqLiterals, new int[]{sign1, sign2}, literal, this) : null, trueLiterals);
            blockMe = false;
            return conflict;}
        blockMe = true; // both literals are unassigned. Try propagator-internal inferences.
        conflict = findInteralTruths(1,-1,trueLiterals);
        blockMe = false;
        return conflict;}

    /**
     * Searches for truth assignments that can be derived by comparing the consequences of
     * two complementary assignments for the operand literals. Each case is propagated
     * tentatively, and any resulting conflict is used to determine whether the opposite
     * case must hold or whether both cases make the predicate inconsistent.
     *
     * @param sign1 the sign to apply to the first operand literal for the first tentative case
     * @param sign2 the sign to apply to the second operand literal for the first tentative case
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return a conflict if both complementary cases are inconsistent, or {@code null} if no conflict is found or propagation commits inferred truths
     */
    private Conflict findInteralTruths(int sign1, int sign2,IntArrayList trueLiterals) {
        if(modelStack.truthPropagatorsSize(literal1) <= 1 || modelStack.truthPropagatorsSize(literal2) <= 1)
            return null;
        ready[0] = false;
        IntArrayList internalTrueLiterals1 = new IntArrayList(new int[]{sign1*literal1,sign2*literal2});
        Conflict conflict1 = tryCase(sign1*literal1, sign2*literal2, trueLiterals,internalTrueLiterals1);
        if(ready[0]) return null; // singleModelSearch
        IntArrayList internalTrueLiterals2 = new IntArrayList(new int[]{-sign1*literal1,-sign2*literal2});
        Conflict conflict2 = tryCase(-sign1*literal1, -sign2*literal2,trueLiterals, internalTrueLiterals2);
        if(ready[0]) return null; // singleModelSearch

        if(conflict1 != null && conflict2 != null)  return new ConflictTrueFalse(predicate, conflict1, conflict2);
        if(conflict1 == null && conflict2 == null) {
            for(int literal : internalTrueLiterals1) {
                if(internalTrueLiterals2.contains(literal))
                    trueLiterals.add(literal);
                modelStack.makeTrue(literal,null);}
            return null;}
        IntArrayList internalTrueLiterals = (conflict1 == null) ? internalTrueLiterals1 : internalTrueLiterals2;
        trueLiterals.addAll(internalTrueLiterals);
        for(int literal : internalTrueLiterals) modelStack.makeTrue(literal,null);
        return null;}

    /**
     * Tests whether assigning the two specified literals to true leads to a conflict in a
     * temporary model. The assignments are propagated in that temporary model and then
     * discarded. If propagation finds a conflict, the conflict is returned. If no conflict
     * is found and single-model search is active, the internally inferred literals are
     * committed to the current model, added to the provided collection of true literals,
     * and the propagator is marked as ready.
     *
     * @param literal1 the first literal to tentatively assign as true
     * @param literal2 the second literal to tentatively assign as true
     * @param trueLiterals the collection to which committed inferred true literals are added
     * @param internalTrueLiterals the collection used to store literals inferred during the temporary propagation
     * @return the detected conflict, or {@code null} if the tentative assignments and propagation do not produce a conflict
     */
    private Conflict tryCase(int literal1, int literal2, IntArrayList trueLiterals, IntArrayList internalTrueLiterals) {
        modelStack.pushModel();
        modelStack.makeTrue(literal1,null);
        modelStack.makeTrue(literal2,null);
        Conflict conflict1 = modelStack.propagate(literal1,internalTrueLiterals);
        Conflict conflict2 = modelStack.propagate(literal2,internalTrueLiterals);
        modelStack.popModel();
        if(conflict1 != null) return conflict1;
        if(conflict2 != null) return conflict2;
        if(singleModelSearch) {
            for(int literal : internalTrueLiterals) {
                if(!trueLiterals.contains(literal)) trueLiterals.add(literal);
                modelStack.makeTrue(literal,null);}
            ready[0] = true;
            return null;}
        return null;}


    /**
     * Propagates the consequences of the XOR predicate being false to its operand literals.
     * <br>
     * When the predicate is false, the two operand literals must have the same truth value.
     * If one operand is assigned, this method infers the matching assignment for the other
     * operand when possible. If both operands are assigned with opposite truth values, a
     * conflict is returned.
     *
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return the detected conflict, or {@code null} if propagation completes without conflict
     */
    @Override
    protected Conflict propagateNegPredicate(IntArrayList trueLiterals) {
        assert modelStack.isFalse(predicate);
        if(blockMe) return null;
        Conflict conflict;
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        if(sign1 == -sign2) // different signs: conflict
            return trackReasoning ? new ConflictAtPropagation(-1, eqLiterals, new int[]{sign1,sign2},this) : CONFLICT;
        if(sign1 != 0  && sign1 == sign2) return null; // condition  satisfied

        if(sign1 != 0 || sign2 != 0) {
            int literal = sign1 == 0 ? sign2*literal1 : sign1*literal2;
            blockMe = true;
            trueLiterals.add(literal);
            conflict = modelStack.makeTrue(literal,
                    trackReasoning ? new InfPropagator(-1, eqLiterals, new int[]{sign1, sign2}, literal, this) : null, trueLiterals);
            blockMe = false;
            return conflict;}
        blockMe = true;
        conflict = findInteralTruths(1,1,trueLiterals);
        blockMe = false;
        return conflict;}



    /**
     * Propagates the value of the XOR predicate from the current assignments of its
     * operand literals. If the operands have opposite truth values, the predicate is
     * inferred to be true. If the operands have the same truth value, the predicate is
     * inferred to be false. If the predicate is already assigned inconsistently with
     * the operand values, a conflict is returned.
     *
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return the detected conflict, or {@code null} if no conflict is found or no propagation is possible
     */
    protected Conflict propagateEqLiterals(IntArrayList trueLiterals) {
        if(blockMe) return null; // right propagation has already been done
        switch(modelStack.sign(predicate)) {
            case  1: return propagatePosPredicate(trueLiterals);
            case -1: return propagateNegPredicate(trueLiterals);}

        Conflict conflict;
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        if(sign1 == 0 && modelStack.truthPropagatorsSize(literal1) > 1) {
            conflict = checkByPropagators(literal1,trueLiterals);
            if(conflict == null) sign1 = modelStack.sign(literal1);
            else return conflict;}
        if(sign2 == 0 && modelStack.truthPropagatorsSize(literal2) > 1) {
            conflict = checkByPropagators(literal2,trueLiterals);
            if(conflict == null) sign2 = modelStack.sign(literal2);
            else return conflict;}

        if(sign1 == 0 || sign2 == 0) return null; // no decision possible
        int pred = sign1 == -sign2 ? predicate : -predicate;
        blockMe = true;
        trueLiterals.add(pred);
        conflict = modelStack.makeTrue(pred,
                        trackReasoning ? new InfPropagator(0, eqLiterals, new int[]{sign1, sign2}, pred, this) : null, trueLiterals);
        blockMe = false;
        return conflict;}


}
