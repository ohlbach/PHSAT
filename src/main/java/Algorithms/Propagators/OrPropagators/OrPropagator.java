package Algorithms.Propagators.OrPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

import static InferenceSteps.Conflict.CONFLICT;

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
     * @param trackReasoning whether to track the reasoning steps
     * @param monitor a monitor for progress reporting
     */
    public OrPropagator(int predicate, int[] orLiterals, ModelStack modelStack,
                        InfOrEquivalence orEquivalence, boolean trackReasoning,
                        Consumer<String> monitor) {
        assert predicate > 0;
        assert orLiterals.length > 1;  // otherwise it is just an equivalence p = q
        super(predicate,modelStack, trackReasoning, orEquivalence,monitor);
        connective = " | ";
        this.orLiterals = orLiterals;
        modelStack.addTruthPropagator(predicate,this);
        for(int literal : orLiterals)
            modelStack.addTruthPropagator(literal, this::propagateLeft);}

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
    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        int unassigned = 0;
        for(int lit : orLiterals) {
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}
            if(modelStack.isTrue(lit)) return null; // one true literal is enough
            if(modelStack.isFalse(lit)) continue;
            if(unassigned != 0) return null;
            unassigned = lit;} // two unassigned literals, no decision possible

        if(unassigned == 0) // all are false; contradiction
            return trackReasoning ? new ConfPropagator(1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
        Conflict conflict =
            modelStack.makeTrue(unassigned, // the only unassigned literal must be true.
                    trackReasoning ? new InfPropagator(1,orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),unassigned,this) : null);
        if(conflict != null) return conflict;
        trueLiterals.add(unassigned);
        trueLiterals.add(unassigned);
        return null;}

    /**
     * Propagates truth assignments on the right side of the disjunction when the
     * left side predicate is known to be false.
     *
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
    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        for(int lit : orLiterals) {
            if(modelStack.isTrue(lit)) // all literals must be false.
                return trackReasoning ? new ConfPropagator(-1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
            if(modelStack.isFalse(lit)) continue;
            Conflict conflict = modelStack.makeTrue(-lit, // all literals must be false.
                trackReasoning ? new InfPropagator(-1, orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),-lit,this) : null);
            if(conflict != null) return conflict;
            trueLiterals.add(-lit);}
        return null;}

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
    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        boolean allFalse = true;
        for(int lit : orLiterals) { // one of them is true.
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}

            if(modelStack.isTrue(lit)) {
                if(modelStack.isFalse(predicate))  // should be true
                    return trackReasoning ? new ConfPropagator(-1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
                if(modelStack.isTrue(predicate)) return null; // nothing new
                Conflict conflict = modelStack.makeTrue(predicate,
                        trackReasoning ? new InfPropagator(0, orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),predicate,this) : null);
                if(conflict != null) return conflict;
                trueLiterals.add(predicate);
                return null;}
            if(!modelStack.isFalse(lit)) allFalse = false;}
        if(allFalse)  {
            if(modelStack.isFalse(predicate)) return null;
            if(modelStack.isTrue(predicate))
                return trackReasoning ? new ConfPropagator(1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
            Conflict conflict = modelStack.makeTrue(-predicate,
                    trackReasoning ? new InfPropagator(0, orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),-predicate,this) : null);
            if(conflict != null) return conflict;
            trueLiterals.add(-predicate);}
        return null;}



    /**
     * Returns a string representation of this equivalence
     *
      * @return a string representation of this equivalence
     */
    public String toString() {
        return toString(orLiterals);}
}
