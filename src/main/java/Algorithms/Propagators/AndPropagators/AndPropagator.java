package Algorithms.Propagators.AndPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Results.ContradictoryTruths;
import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

/**
 * Propagates truth assignments for an AND-style equivalence between a controlling literal
 * and a set of component literals.<br>
 * Examples:  p == q  (equivalence)<br>
 * p = q &amp; r  (conjunction)<br>
 *
 * The propagator reacts to newly assigned true literals and derives additional assignments
 * according to the stored relationship:
 * If the controlling literal is true, each component literal is forced true.
 * If the negation of the controlling literal is true, each component literal is forced false.
 * If a component literal becomes true and all component literals are true, the controlling
 * literal is forced true.
 * If a component literal becomes false and all component literals are false, the controlling
 * literal is forced false.
 * <br>
 * Any attempted propagation that conflicts with the current model produces a
 * {@link ContradictoryTruths} result. Non-conflicting derived literals are written to the
 * associated {@link ModelStack} and appended to the provided list of newly true literals.
 * <br>
 * The instance assumes that the literal passed to propagation has already been made true
 * in the model stack.
 */
public class AndPropagator extends TruthPropagator {

   final int[] andLiterals;

    /**
     * Creates a propagator for an equivalence between a predicate and a
     * conjunction of literals.
     * <br>
     * Examples:  p == q (equivalence) or  p == -q <br>
     *            p == q &amp; r (and-gate) or even longer and-gates. <br>
     * The predicate must be positive, otherwise it would be an or-gate.
     *<br>
     * The propagator is attached at the given literals in the current model.
     * <br>
     * If p becomes true or false, corresponding consequences are computed for the
     * literals. If one of the literals becomes true corresponding consequences are also
     * computed for the predicate and the other literals.
     *
     * @param predicate the positive predicate represented by this propagator
     * @param andLiterals the literals that form the conjunction associated with the predicate
     * @param modelStack the model stack used to query and update literal truth values during propagation
     * @param andEquivalence the inference step recorded or associated with propagations caused by this equivalence
     */
    public AndPropagator(int predicate, int[] andLiterals, ModelStack modelStack,
                         InfAndEquivalence andEquivalence, boolean trackReasoning,
                         Consumer<String> monitor, Symboltable symboltable) {
        assert predicate > 0;
        super(predicate,modelStack, trackReasoning, andEquivalence,monitor,symboltable);
        connective = " & ";
        this.andLiterals = andLiterals;
        for(int literal : andLiterals) modelStack.addTruthPropagator(literal,this);
        }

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
     * @return the false conjunction literal that causes a conflict, or 0 if propagation succeeds
     */
    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        for(int lit : andLiterals) {
            if(modelStack.isTrue(lit)) continue;
            if(modelStack.isFalse(lit))
                return trackReasoning ? new ConfPropagator(1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;
            modelStack.makeTrue(lit,
                    trackReasoning ? new InfPropagator(1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack), lit,this) : null);
            trueLiterals.add(lit);}
        return null;}

    /**
     * Propagates consequences of the predicate being false to the literals in the conjunction.
     * If any conjunction literal is already false, the negated conjunction is already satisfied
     * and no further propagation is performed. If more than one conjunction literal is not true,
     * no single literal can be forced and propagation stops. If exactly one conjunction literal is
     * not true while all others are true, that literal is made false and its negation is added to
     * the supplied list of propagated literals.
     * <br>
     * If all and-literals are true, but the predicate is false,
     * there is a conflict with the  truth value of the predicate.
     *
     * @param trueLiterals the list to which newly propagated true literals are added
     * @return 0 or the negated predicate, which indicates a conflict.
     */
    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        int unassigned = 0;
        for(int lit : andLiterals) {
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}
            if(modelStack.isFalse(lit)) return null;
            if(modelStack.isTrue(lit)) continue;
            if(unassigned != 0) return null; // at least two unassigned literals. No decision can be made.
            unassigned = lit;}

        if(unassigned == 0)  // all literals are true, but the predicate is false.
            return trackReasoning ? new ConfPropagator(-1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;

        modelStack.makeTrue(-unassigned,
                trackReasoning ? new InfPropagator(-1, andLiterals, TruthPropagator.getTruths(andLiterals,modelStack), -unassigned,this) : null);
        trueLiterals.add(-unassigned);
        return null;}

    /**
     * Propagates truth from the conjunction literals to the positive predicate.
     * If all literals in the conjunction are true, the predicate must also be true.
     * If the predicate is unassigned, it is made true and added to the supplied
     * list of propagated literals. If the predicate is already false, the predicate
     * is returned to indicate a conflict. If at least one conjunction literal is not
     * true, no propagation is performed.
     *
     * @param trueLiterals the list to which the predicate is added when it is newly propagated as true
     * @return the predicate if it is false and therefore conflicts with the true conjunction, or 0 if no conflict occurs
     */
    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        for(int lit : andLiterals) {
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}
            if(!modelStack.isTrue(lit)) return null;} // not enough true literals.
        if(modelStack.isTrue(predicate)) return null; //stops loops
        if(modelStack.isFalse(predicate))  // conflict: should be true.
            return trackReasoning ? new ConfPropagator(-1, andLiterals,TruthPropagator.getTruths(andLiterals,modelStack),this) : CONFLICT;
        modelStack.makeTrue(predicate,
                trackReasoning ? new InfPropagator(0, andLiterals, TruthPropagator.getTruths(andLiterals,modelStack), predicate,this) : null);
        trueLiterals.add(predicate);
        return null;}



    /**
     * Returns a string representation of this equivalence using the specified symbol table
     * to resolve the predicate and literal symbols.
     *
     * @param symboltable the symbol table used to convert the predicate and literals to strings
     * @return a string representation of this equivalence
     */
    public String toString(Symboltable symboltable) {
        StringBuilder st = new StringBuilder();
        st.append(Symboltable.toString(predicate,symboltable)).append(" <=> ");
        st.append(Symboltable.toString(andLiterals[0],symboltable));
        for(int i = 1; i < andLiterals.length; i++) {
            st.append(" & ").append(Symboltable.toString(andLiterals[i],symboltable));}
        return st.toString();}



}
