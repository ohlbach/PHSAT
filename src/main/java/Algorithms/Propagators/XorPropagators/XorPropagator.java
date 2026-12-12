package Algorithms.Propagators.XorPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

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
    final int literal1;
    /** a literal of the XOR relation */
    final int literal2;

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
     * @param trackReasoning whether inferred assignments should retain reasoning information
     * @param monitor the consumer used to receive propagation or reasoning trace messages
     */
    public XorPropagator(int predicate, int literal1, int literal2, ModelStack modelStack,
                         InfXorEquivalence xorEquivalence, boolean trackReasoning,
                         Consumer<String> monitor) {
        assert predicate > 0;
        super(predicate,modelStack, trackReasoning, xorEquivalence,monitor);
        connective = " ⊕ ";
        this.literal1 = literal1;
        this.literal2 = literal2;
        modelStack.addTruthPropagator(literal1, this::propagateLeft);
        modelStack.addTruthPropagator(literal2, this::propagateLeft);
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
    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert modelStack.isTrue(predicate);
        Conflict conflict = checkLiterals(trueLiterals);
        if(conflict != null) return conflict;
        if(modelStack.isTrue(literal1)) {
            if(modelStack.isTrue(literal2))
                return trackReasoning ? new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{1,1},this) : CONFLICT;
            if(modelStack.isFalse(literal2)) return null;
            conflict = modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, -literal2,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(-literal2);
            return null;}
        if(modelStack.isTrue(literal2)) {
            if(modelStack.isTrue(literal1))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{1,1},this);
            if(modelStack.isFalse(literal1)) return null;
            conflict = modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, -literal1,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(-literal1);
            return null;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isFalse(literal2))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,-1},this);
            if(modelStack.isTrue(literal2)) return null;
            conflict = modelStack.makeTrue(literal2,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,1}, literal2,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(literal2);
            return null;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isFalse(literal1))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,-1},this);
            if(modelStack.isTrue(literal1)) return null;
            conflict = modelStack.makeTrue(literal1,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, literal1,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(literal1);
            return null;}
        return null;}

    /**
     * Propagates the consequences of the XOR predicate being false to its operand literals.
     * When the predicate is false, the two operand literals must have the same truth value.
     * If one operand is assigned, this method infers the matching assignment for the other
     * operand when possible. If both operands are assigned with opposite truth values, a
     * conflict is returned.
     *
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return the detected conflict, or {@code null} if propagation completes without conflict
     */
    @Override
    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert modelStack.isFalse(predicate);
        Conflict conflict = checkLiterals(trueLiterals);
        if(conflict != null) return conflict;
        if(modelStack.isTrue(literal1)) { // false = true xor true is required
            if(modelStack.isFalse(literal2))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,-1},this);
            if(modelStack.isTrue(literal2)) return null;
            conflict = modelStack.makeTrue(literal2,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,1}, literal2,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(literal2);
            return null;}
        if(modelStack.isTrue(literal2)) { // false = true xor true is required
            if(modelStack.isFalse(literal1))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,1},this);
            if(modelStack.isTrue(literal1)) return null;
            conflict = modelStack.makeTrue(literal1,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,1}, literal1,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(literal1);
            return null;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isTrue(literal2))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,1},this);
            if(modelStack.isFalse(literal2)) return null;
            conflict = modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,-1}, -literal2,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(-literal2);
            return null;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isTrue(literal1))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,-1},this);
            if(modelStack.isFalse(literal1)) return null;
            conflict = modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,-1}, -literal1,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(-literal1);
            return null;}
        return null;}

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
    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        Conflict conflict = checkLiterals(trueLiterals); // may derive new true literals
        if(conflict != null) return conflict;
        if((modelStack.isTrue(literal1) & modelStack.isFalse(literal2)) ||      // true xor false
                (modelStack.isFalse(literal1) & modelStack.isTrue(literal2))) { // false xor true
            if(modelStack.isTrue(predicate)) return null;                       // yields true
            if(modelStack.isFalse(predicate))                                   // can't be
                return new ConfPropagator(-1, new int[]{literal1,literal2},
                        new int[]{modelStack.sign(literal1),modelStack.sign(literal2)},this);
            conflict = modelStack.makeTrue(predicate,
                    trackReasoning ? new InfPropagator(0,new int[]{literal1,literal2}, new int[]{modelStack.sign(literal1),modelStack.sign(literal2)}, predicate,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(predicate);}
        if((modelStack.isTrue(literal1) & modelStack.isTrue(literal2)) ||       // true xor true
                (modelStack.isFalse(literal1) & modelStack.isFalse(literal2))) {// false xor false
            if(modelStack.isFalse(predicate)) return null;                      // yields false
            if(modelStack.isTrue(predicate))                                    // can't be
                return trackReasoning ? new ConfPropagator(-1, new int[]{literal1,literal2},
                        new int[]{modelStack.sign(literal1),modelStack.sign(literal2)},this) : CONFLICT;
            conflict = modelStack.makeTrue(-predicate,
                    trackReasoning ? new InfPropagator(0,new int[]{literal1,literal2}, new int[]{modelStack.sign(literal1),modelStack.sign(literal2)}, -predicate,this) : null,trueLiterals);
            if(conflict != null) return conflict;
            trueLiterals.add(-predicate);}
        return null;}  // no decision possible

    /**
     * Checks the configured XOR operand literals for additional propagation opportunities.
     * For each operand literal that is currently undefined and has an associated truth
     * propagator, this method delegates to the propagator-based check. If that check
     * detects a conflict, the conflict is returned immediately. Any literals inferred
     * during the check are added to the supplied collection.
     * <br>
     * Example: p == q xor r, q == s, s == r<br>
     * When p and r are true, q must be false. But then r must also be false, which is a conflict.
     * Therefore, a choice p = true must be revised.
     *
     * @param trueLiterals the collection to which newly inferred true literals are added
     * @return the detected conflict, or {@code null} if no conflict is found
     */
    private Conflict checkLiterals(IntArrayList trueLiterals) {
        if(modelStack.isUndefined(literal1) && modelStack.hasTruthPropagator(literal1)) {
            Conflict conflict = checkByPropagators(literal1,trueLiterals);
            if(conflict != null) return conflict;}
        if(modelStack.isUndefined(literal2) && modelStack.hasTruthPropagator(literal2)) {
            return checkByPropagators(literal2,trueLiterals);}
        return null;}

    /**
     * Returns a string representation of this expression using the specified symbol table
     * to resolve the predicate and literal values.<br>
     * Example: "p == x xor y"
     *
    * @return a string representation of the predicate equality with the XOR of the two literals
     */
    @Override
    public String toString() {
        return Symboltable.toString(predicate,symboltable) + " == " +
                Symboltable.toString(literal1,symboltable) + " ⊕ " +
                Symboltable.toString(literal2,symboltable)
                ;}
}
