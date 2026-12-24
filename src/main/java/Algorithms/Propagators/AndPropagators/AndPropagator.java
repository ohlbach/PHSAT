package Algorithms.Propagators.AndPropagators;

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
    protected Conflict propagatePosPredicate(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        return propagateConjunctively(1,trueLiterals);}

    /**
     * Propagates consequences of the predicate being false to the literals in the conjunction.
     * If any conjunction literal is already false, the negated conjunction is already satisfied
     * and no further propagation is performed. If more than one conjunction literal is not true,
     * no single literal can be forced and propagation stops. If exactly one conjunction literal is
     * not true while all others are true, that literal is made false and its negation is added to
     * the supplied list of propagated literals.
     * <br>
     * If all and-literals are true, while the predicate is false,
     * there is a conflict with the meaning of a conjunction.
     * <br>
     * The collection of all propagators represents a theory, which itself may force a literal
     * to be true or false. Since this might not yet been discovered, it is necessary to check
     * it before the truth values of the disjunction are examined.
     * <br>
     * @param trueLiterals the list to which newly propagated true literals are added
     * @return a Conflict object if all of the literals are true, otherwise null
     */
    protected Conflict propagateNegPredicate(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        return propagateDisjunctively(-1,trueLiterals);}


    /**
     * Returns a string representation of this equivalence using the specified symbol table
     * to resolve the predicate and literal symbols.
     *
     * @return a string representation of this equivalence
     */
    public String toString() {
        return toString(eqLiterals);}



}
