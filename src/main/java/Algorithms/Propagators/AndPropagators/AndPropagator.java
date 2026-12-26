package Algorithms.Propagators.AndPropagators;

import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

/**
 * Propagates truth assignments for an AND-style equivalence between a predicate
 * and a set of component literals (and-gate).<br>
 * Examples:  p == q  (equivalence)<br>
 * p = q &amp; r  (conjunction)<br>
 * The left-side predicate must be positive.
 * <br>
 * The propagator reacts to newly assigned true literals and derives additional assignments
 * according to the stored relationship:
 * If the predicate is true, each component literal is forced true.
 * If the predicate is false, at least one component literal must be false.
 * If all but one of the component literals are true, the remaining literal is forced false.
 * <br>
 * If all component literals are true, the predicate is forced true.
 * If at least one component literal is false, the predicate is forced false.
 * <br>
 * Any attempted propagation that conflicts with the current model produces a
 * {@link Conflict} result. Non-conflicting derived literals are written to the
 * associated {@link ModelStack} and appended to the provided list of newly true literals.
 * <br>
 */
public class AndPropagator extends TruthPropagator {

     /**
     * Creates a propagator for an equivalence between a predicate and a
     * conjunction of literals.
     * <p>
     * Examples:  p == q (equivalence) or  p == -q <br>
     *            p == q &amp; r (and-gate) or even longer and-gates. <br>
     * The predicate must be positive, otherwise it would be an or-gate.
     *<br>
     * The propagator is attached at the given literals in the current model.
     *
     * @param predicate the positive predicate represented by this propagator
     * @param andLiterals the literals that form the conjunction associated with the predicate
     * @param modelStack the model stack used to query and update literal truth values during propagation
     * @param andEquivalence the inference step recorded or associated with propagations caused by this equivalence
      */
    public AndPropagator(int predicate, int[] andLiterals, ModelStack modelStack,
                         InfAndEquivalence andEquivalence) {
        assert predicate > 0;
        super(predicate,andLiterals,modelStack, andEquivalence);
        connective = " & ";}

    /**
     * Indicates whether this propagator represents a direct equivalence between the
     * predicate and a single literal rather than a conjunction of multiple literals.
     *
     * @return true if the conjunction contains exactly one literal, false otherwise
     */
    public boolean isEquivalence() {
            return eqLiterals.length == 1;}

    /**
     * Propagates truth from the positive predicate to the literals in the conjunction.
     * Any conjunction literal that is not already true is made true and added to the
     * supplied list of propagated literals. If a conjunction literal is already false,
     * propagation stops and that literal is returned as the conflicting literal.
     * <br>
     * It is assumed that a literal without assigned truth value can't get a truth value
     * by the other propagators, because these propagators should have propagated it already.
     * <br>
     * Example:
     * p = q &amp; r, r = -s. <br>
     * r could only become false if s is true. <br>
     * But in this case the propagator for r would have propagated it already.
     *
     * @param trueLiterals the list to which newly propagated true literals are added
     * @return a Conflict object if one of the literals is false, otherwise null
     */
    @Override
    protected Conflict propagatePredicate(IntArrayList trueLiterals) {
        assert(!modelStack.isUndefined(predicate));
        return modelStack.isTrue(predicate) ?
                propagateConjunctively(1,trueLiterals) :
                propagateDisjunctively(-1,trueLiterals);}



    /**
     * Propagates truth assignments from the right-hand side of the represented
     * equivalence to the left-hand predicate.
     *
     * @param trueLiterals collects the newly assigned true literals.
     * @return a conflict if propagation detects an inconsistent assignment, or null
     *         if no conflict is found
     */
    @Override
    protected Conflict propagateEqLiterals(IntArrayList trueLiterals) {
        if (!modelStack.isUndefined(predicate)) return propagatePredicate(trueLiterals);
        for(int literal : eqLiterals) {
            switch(modelStack.sign(literal)) {
                case 1: continue;
                case 0: return null;
                case -1: { // one false literal forces the predicate to be false.
                    blockMe = true;
                    Conflict conflict = modelStack.makeTrue(-predicate,
                            trackReasoning ? new InfPropagator(0, eqLiterals, TruthPropagator.getTruths(eqLiterals,modelStack), -predicate, this) : null, trueLiterals);
                    blockMe = false;
                    return conflict;}}}
        blockMe = true; // all literals are true, so the predicate must be true.
        Conflict conflict = modelStack.makeTrue(predicate,
                trackReasoning ? new InfPropagator(0, eqLiterals, TruthPropagator.getTruths(eqLiterals,modelStack), predicate, this) : null, trueLiterals);
        blockMe = false;
        return conflict;}

    /**
     * Determines whether the represented equivalence between the predicate and the
     * conjunction of literals is satisfied by the current model. The equivalence is
     * satisfied when the predicate is true and all conjunction literals are true, or
     * when the predicate is false and at least one conjunction literal is false.
     * Undefined predicate values, or insufficient literal assignments to establish
     * satisfaction, result in false.
     *
     * @return true if the current model satisfies this propagator's equivalence, otherwise false
     */
    @Override
    public boolean isSatisfied() {
        switch(modelStack.sign(predicate)) {
            case 1:
                for(int literal : eqLiterals) if(!modelStack.isTrue(literal)) return false;
                return true;
            case -1:
                for(int literal : eqLiterals) if(modelStack.isFalse(literal)) return true;
                return false;
            default: return false;}}

        /**
         * Returns a string representation of this equivalence using the specified symbol table
         * to resolve the predicate and literal symbols.
         *
         * @return a string representation of this equivalence
         */
    public String toString() {
        return toString(eqLiterals);}



}
