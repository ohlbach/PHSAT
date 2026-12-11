package Algorithms.Propagators.XorPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

/**
 * Propagates truth assignments for a predicate defined as the exclusive disjunction
 * of two operand literals.
 *
 * The represented constraint is that the predicate is true exactly when one, and
 * only one, of the two operand literals is true. When the predicate or either
 * operand becomes assigned, this propagator derives any logically forced
 * assignments for the remaining literals and reports conflicts when the current
 * model state violates the XOR relation.
 *
 * The propagator supports propagation in both directions. A known predicate value
 * can force one operand from the other, and known operand values can force the
 * predicate. When reasoning tracking is enabled, inferred assignments are
 * accompanied by XOR-specific inference objects so that the derivation can be
 * explained later.
 *
 * Conflicts are reported when the predicate value is incompatible with the
 * current truth values of the operand literals, or when delegated propagation
 * through dependent truth propagators detects an inconsistency.
 */
public class XorPropagator extends TruthPropagator {
    final int literal1;
    final int literal2;

    public XorPropagator(int predicate, int literal1, int literal2, ModelStack modelStack,
                         InfXorEquivalence xorEquivalence, boolean trackReasoning,
                         Consumer<String> monitor, Symboltable symboltable) {
        assert predicate > 0;
        super(predicate,modelStack, trackReasoning, xorEquivalence,monitor,symboltable);
        connective = " ⊕ ";
        this.literal1 = literal1;
        this.literal2 = literal2;
        modelStack.addTruthPropagator(literal1,this);
        modelStack.addTruthPropagator(literal2,this);
    }
    @Override
    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert modelStack.isTrue(predicate);
        Conflict conflict = checkLiterals(trueLiterals);
        if(conflict != null) return conflict;
        if(modelStack.isTrue(literal1)) {
            if(modelStack.isTrue(literal2))
                return trackReasoning ? new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{1,1},this) : CONFLICT;
            if(modelStack.isFalse(literal2)) return null;
            modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, -literal2,this) : null);
            trueLiterals.add(-literal2);
            return null;}
        if(modelStack.isTrue(literal2)) {
            if(modelStack.isTrue(literal1))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{1,1},this);
            if(modelStack.isFalse(literal1)) return null;
            modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, -literal1,this) : null);
            trueLiterals.add(-literal1);
            return null;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isFalse(literal2))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,-1},this);
            if(modelStack.isTrue(literal2)) return null;
            modelStack.makeTrue(literal2,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,1}, literal2,this) : null);
            trueLiterals.add(literal2);
            return null;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isFalse(literal1))
                return new ConfPropagator(1, new int[]{literal1,literal2}, new int[]{-1,-1},this);
            if(modelStack.isTrue(literal1)) return null;
            modelStack.makeTrue(literal1,
                    trackReasoning ? new InfPropagator(1, new int[]{literal1,literal2}, new int[]{1,-1}, literal1,this) : null);
            trueLiterals.add(literal1);
            return null;}
        return null;}

    @Override
    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert modelStack.isFalse(predicate);
        Conflict conflict = checkLiterals(trueLiterals);
        if(conflict != null) return conflict;
        if(modelStack.isTrue(literal1)) { // false = true xor true is required
            if(modelStack.isFalse(literal2))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,-1},this);
            if(modelStack.isTrue(literal2)) return null;
            modelStack.makeTrue(literal2,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,1}, literal2,this) : null);
            trueLiterals.add(literal2);
            return null;}
        if(modelStack.isTrue(literal2)) { // false = true xor true is required
            if(modelStack.isFalse(literal1))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,1},this);
            if(modelStack.isTrue(literal1)) return null;
            modelStack.makeTrue(literal1,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,1}, literal1,this) : null);
            trueLiterals.add(literal1);
            return null;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isTrue(literal2))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,1},this);
            if(modelStack.isFalse(literal2)) return null;
            modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,-1}, -literal2,this) : null);
            trueLiterals.add(-literal2);
            return null;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isTrue(literal1))
                return new ConfPropagator(-1, new int[]{literal1,literal2}, new int[]{1,-1},this);
            if(modelStack.isFalse(literal1)) return null;
            modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfPropagator(-1, new int[]{literal1,literal2}, new int[]{-1,-1}, -literal1,this) : null);
            trueLiterals.add(-literal1);
            return null;}
        return null;}

    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        Conflict conflict = checkLiterals(trueLiterals); // may derive new true literals
        if(conflict != null) return conflict;
        if((modelStack.isTrue(literal1) & modelStack.isFalse(literal2)) ||      // true xor false
                (modelStack.isFalse(literal1) & modelStack.isTrue(literal2))) { // false xor true
            if(modelStack.isTrue(predicate)) return null;                       // yields true
            if(modelStack.isFalse(predicate))                                   // can't be
                return new ConfPropagator(-1, new int[]{literal1,literal2},
                        new int[]{modelStack.sign(literal1),modelStack.sign(literal2)},this);
            modelStack.makeTrue(predicate,
                    trackReasoning ? new InfPropagator(0,new int[]{literal1,literal2}, new int[]{modelStack.sign(literal1),modelStack.sign(literal2)}, predicate,this) : null);
            trueLiterals.add(predicate);}
        if((modelStack.isTrue(literal1) & modelStack.isTrue(literal2)) ||       // true xor true
                (modelStack.isFalse(literal1) & modelStack.isFalse(literal2))) {// false xor false
            if(modelStack.isFalse(predicate)) return null;                      // yields false
            if(modelStack.isTrue(predicate))                                    // can't be
                return trackReasoning ? new ConfPropagator(-1, new int[]{literal1,literal2},
                        new int[]{modelStack.sign(literal1),modelStack.sign(literal2)},this) : CONFLICT;
            modelStack.makeTrue(-predicate,
                    trackReasoning ? new InfPropagator(0,new int[]{literal1,literal2}, new int[]{modelStack.sign(literal1),modelStack.sign(literal2)}, -predicate,this) : null);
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
            Conflict conflict = checkByPropagators(literal2,trueLiterals);
            if(conflict != null) return conflict;}
        return null;}

    /**
     * Returns a string representation of this expression using the specified symbol table
     * to resolve the predicate and literal values.<br>
     * Example: "p == x xor y"
     *
     * @param symboltable the symbol table used to convert the predicate and literals to strings
     * @return a string representation of the predicate equality with the XOR of the two literals
     */
    @Override
    public String toString(Symboltable symboltable) {
        return Symboltable.toString(predicate,symboltable) + " == " +
                Symboltable.toString(literal1,symboltable) + " ⊕ " +
                Symboltable.toString(literal2,symboltable)
                ;}
}
