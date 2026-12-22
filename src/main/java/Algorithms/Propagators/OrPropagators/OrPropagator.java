package Algorithms.Propagators.OrPropagators;

import Algorithms.Propagators.InfPropagator;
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

    /** the right side literals of the disjunction */
    private final int[] orLiterals;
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
        connective = " | ";
        this.orLiterals = orLiterals;
        for(int literal : orLiterals)
            modelStack.addTruthPropagator(literal, this::propagateEqLiterals);}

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
     * Propagates truth assignments from the right side of the disjunction to the
     * left side predicate.
     * <br>
     * Checks the disjunction literals for a known true value. If an undefined
     * literal has registered truth propagators, those propagators are consulted for
     * implied conflicts or derived assignments. When any right side literal is true,
     * the left side predicate must also be true. If the predicate is already false,
     * a conflict is returned.
     * If all right side literals are false, the predicate must be false.<br>
     * If the predicate is undefined, it is made true/false and
     * added to the supplied collection of newly true literals.
     *
     * @param trueLiterals the collection to which the predicate and any literals
     *                     derived during propagation are added when made true
     * @return a conflict if propagation detects an inconsistency; otherwise
     *         {@code null}
     */
    protected Conflict propagateEqLiterals(IntArrayList trueLiterals) {
        if(blockMe) return null; // right propagation has already been done
        switch(modelStack.sign(predicate)) {
            case 1: return propagatePosPredicate(trueLiterals);
            case -1: return propagateNegPredicate(trueLiterals);}

        Conflict conflict;
        boolean undefined = false;

        for(int literal : eqLiterals) { // a first cheap check
            switch(modelStack.sign(literal)) {
                case 1: return null; // one true literal is enough
                case 0: undefined = true;}}

        if(!undefined) {  // all literals are false
            blockMe = true;
            trueLiterals.add(-predicate);
            conflict = modelStack.makeTrue(-predicate, // predicate must be false as well
                    trackReasoning ? new InfPropagator(0, eqLiterals, TruthPropagator.getTruths(eqLiterals,modelStack), -predicate,this) : null,trueLiterals);
            blockMe = false;
            return conflict;}

        undefined = false;
        for(int literal: eqLiterals) { // truth values possibly derivable by other equivalences
            if(modelStack.isUndefined(literal) && modelStack.truthPropagatorsSize(literal) > 1) {
                conflict = checkByPropagators(literal,trueLiterals);
                if(conflict != null) return conflict;}
            switch(modelStack.sign(literal)) {
                case 1: return null; // one true literal is enough
                case 0: undefined = true;}}
        if(!undefined) {     // all literals are false
            blockMe = true;
            trueLiterals.add(-predicate);
            conflict = modelStack.makeTrue(-predicate, // predicate must be false as well
                    trackReasoning ? new InfPropagator(0, eqLiterals, TruthPropagator.getTruths(eqLiterals,modelStack), -predicate,this) : null,trueLiterals);
            blockMe = false;
            return conflict;}
        return null;}




    /**
     * Returns a string representation of this equivalence
     *
      * @return a string representation of this equivalence
     */
    public String toString() {
        return toString(orLiterals);}
}
