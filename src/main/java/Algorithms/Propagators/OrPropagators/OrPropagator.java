package Algorithms.Propagators.OrPropagators;

import Algorithms.Propagators.TruthPropagator;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

/**
 * Propagates truth assignments for an OR-style equivalence between a predicate
 * and a set of component literals (and-gate).
 * <p>
 * Example:  p = q | r  (disjunction)<br>
 * The left-side predicate must be positive.
 * <br>
 * The propagator reacts to newly assigned true literals and derives additional assignments
 * according to the stored relationship:
 * If the predicate is true, one component literal is forced true. <br>
 * If the predicate is false, all component literal must be false.
 * <br>
 * If one component literal is true, the predicate is forced true.
 * If all component literal are false, the predicate is forced false.
 * <br>
 * Any attempted propagation that conflicts with the current model produces a
 * {@link Conflict} result. Non-conflicting derived literals are written to the
 * associated {@link ModelStack} and appended to the provided list of newly true literals.
 * <br>
 */
public class OrPropagator extends TruthPropagator {

     /**
     * Creates a new OrPropagator.
     * The propagator is automatically added to the corresponding literals in the model stack.
     *
     * @param predicate the left side predicate of the disjunction
     * @param orLiterals the right side literals of the disjunction
     * @param modelStack the model stack to which derived literals are written
     * @param orEquivalence the source of the disjunction
     */
    public OrPropagator(int predicate, int[] orLiterals, ModelStack modelStack,
                        InfOrEquivalence orEquivalence) {
        assert predicate > 0;
        assert orLiterals.length > 1;  // otherwise it is just an equivalence p = q
        super(predicate,orLiterals,modelStack, orEquivalence);
        connective = " | ";}

    /**
     * Propagates truth assignments on the right side of the disjunction when the
     * left side predicate is known to be true.
     * <br>
     * Checks the right side literals of the disjunction. If any literal is already
     * true, propagation succeeds without deriving a new assignment. If all literals
     * are false, a conflict is reported. If exactly one literal is still unassigned
     * and all others are false, that literal is made true and recorded in the given
     * collection of newly true literals. Undefined literals with registered truth
     * propagators may also be checked for implied conflicts or derived assignments.
     *
     * @param trueLiterals the collection to which literals made true during
     *                     propagation are added
     * @return a conflict if propagation detects an inconsistency; otherwise
     *         {@code null}
     */
    protected Conflict propagatePosPredicate(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        return propagateDisjunctively(1,trueLiterals);}


    /**
     * Propagates truth assignments on the right side of the disjunction when the
     * left side predicate is known to be false.
     *<br>
     * Since a false disjunction requires every right side literal to be false, this
     * method checks each right side literal for consistency. If a literal is already
     * true, a conflict is reported. If a literal is undefined, its negation is made
     * true and recorded in the supplied collection of newly true literals.
     *
     * @param trueLiterals the collection to which negated right side literals made
     *                     true during propagation are added
     * @return a conflict if propagation detects an inconsistency; otherwise
     *         {@code null}
     */
    protected Conflict propagateNegPredicate(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        return propagateConjunctively(-1,trueLiterals);}




    /**
     * Returns a string representation of this equivalence
     *
      * @return a string representation of this equivalence
     */
    public String toString() {
        return toString(eqLiterals);}
}
