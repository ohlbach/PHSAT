package Algorithms.Propagators.AndPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import static InferenceSteps.Conflict.CONFLICT;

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

    /** the right hand side literals of the and-gate */
   final int[] andLiterals;
   boolean blockLeft = false;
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
        super(predicate,modelStack, andEquivalence);
        connective = " & ";
        this.andLiterals = andLiterals;
        for(int literal : andLiterals)
            modelStack.addTruthPropagator(literal, this::propagateLeft);}

    /**
     * Indicates whether this propagator represents a direct equivalence between the
     * predicate and a single literal rather than a conjunction of multiple literals.
     *
     * @return true if the conjunction contains exactly one literal, false otherwise
     */
    public boolean isEquivalence() {
            return andLiterals.length == 1;}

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
    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        blockLeft = true;
        for(int lit : andLiterals) {
            if(modelStack.isTrue(lit)) continue;
            if(modelStack.isFalse(lit)) {// all conjuncts mut be true.
                blockLeft = false;
                return trackReasoning ? new ConfPropagator(1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;}
            Conflict conflict = modelStack.makeTrue(lit, // this may trigger other propagators
                        trackReasoning ? new InfPropagator(1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack), lit,this) : null,trueLiterals);
            if(conflict != null) {blockLeft = false; return conflict;}
            trueLiterals.add(lit);}
        blockLeft = false;
        return null;}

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
    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        int unassigned = 0;
        for(int lit : andLiterals) {
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;} // the set of equivalences is unsatisfiable
            if(modelStack.isFalse(lit)) return null;   // one false literal is sufficient.
            if(modelStack.isTrue(lit)) continue;
            if(unassigned != 0) return null; // at least two unassigned literals. No decision can be made.
            unassigned = lit;}

        if(unassigned == 0)  // all literals are true, but the predicate is false.
            return trackReasoning ? new ConfPropagator(-1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;
        // there is exactly one unassigned literal and all others are true.
        Conflict conflict = modelStack.makeTrue(-unassigned, // this may trigger other propagators
                trackReasoning ? new InfPropagator(-1, andLiterals, TruthPropagator.getTruths(andLiterals,modelStack), -unassigned,this) : null,
                trueLiterals);
        if(conflict != null) return conflict;
        trueLiterals.add(-unassigned);
        return null;}

    /**
     * Propagates truth from the conjunction literals to the predicate.
     * If all literals in the conjunction are true, the predicate must also be true.<br>
     * If at least one literal is false the predicate must also be false.<br>
     * If the predicate is unassigned, it is made true/false and added to the supplied
     * list of propagated literals. If the predicate has already the wrong value, a Conflict
     * object is returned.
     *
     * @param trueLiterals the list to which the predicate is added when it is newly propagated as true
     * @return a Conflict object if the predicate has the wrong value, otherwise null
     */
    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        System.out.println("PL");
        if(blockLeft) return null;
        boolean allTrue = true;
        for(int lit : andLiterals) {
            System.out.println("PLL " + lit);
            System.out.println(modelStack.sign(lit));
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}
            if(modelStack.isFalse(lit)) { // predicate must be false
                if(modelStack.isFalse(predicate)) return null; //stops loops
                if(modelStack.isTrue(predicate))  // conflict: should be false.
                    return trackReasoning ? new ConfPropagator(1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;
                Conflict conflict = modelStack.makeTrue(predicate,
                        trackReasoning ? new InfPropagator(-1, andLiterals, TruthPropagator.getTruths(andLiterals,modelStack), predicate,this) : null,trueLiterals);
                if(conflict != null) return conflict;
                trueLiterals.add(predicate);}
            if(modelStack.isUndefined(lit)) allTrue = false;} // not enough true literals.

        if(allTrue) {
            if(modelStack.isTrue(predicate)) return null; //stops loops
            if(modelStack.isFalse(predicate))  // conflict: should be true.
                return trackReasoning ? new ConfPropagator(-1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;
            Conflict conflict = modelStack.makeTrue(predicate,
                trackReasoning ? new InfPropagator(-1, andLiterals, TruthPropagator.getTruths(andLiterals,modelStack), predicate,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(predicate);}
        return null;}

    /**
     * Returns a string representation of this equivalence using the specified symbol table
     * to resolve the predicate and literal symbols.
     *
     * @return a string representation of this equivalence
     */
    public String toString() {
        return toString(andLiterals);}



}
