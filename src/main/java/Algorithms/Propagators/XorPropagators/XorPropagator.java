package Algorithms.Propagators.XorPropagators;

import Algorithms.Propagators.ConflictAtPropagation;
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
    }


    /**
     * Propagates the current truth assignment of the XOR predicate to its operand literals.
     * If the predicate and both operands are already assigned incompatibly with the XOR
     * equivalence, a conflict is returned. If exactly one operand is assigned, the other
     * operand is assigned to the value required by the predicate. If both operands are
     * undefined and model extension is enabled, this method attempts to find and commit
     * a consistent assignment for both operands.
     *
     * @param trueLiterals the collection to which newly assigned true literals are added
     * @return a conflict if the predicate assignment cannot be satisfied by the operand
     *         assignments, or null if propagation succeeds or no propagation is possible
     */
    protected Conflict propagatePredicate(IntArrayList trueLiterals) {
        assert !modelStack.isUndefined(predicate);
        if(blockMe) return null;
        Conflict conflict;
        int sign = modelStack.sign(predicate);
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        if(sign1 == sign2*sign)
            return trackReasoning ? new ConflictAtPropagation(sign, eqLiterals, new int[]{sign1,sign2},this) : CONFLICT;
        if(sign1 != 0  && sign1 != sign2*sign) return null; // condition  satisfied

        if(sign1 != 0 || sign2 != 0) {
            int literal = -(sign1 == 0 ? sign2*literal1 : sign1*literal2)*sign;
            blockMe = true;
            trueLiterals.add(literal);
            conflict = modelStack.makeTrue(literal,
                    trackReasoning ? new InfPropagator(sign, eqLiterals, new int[]{sign1, sign2}, literal, this) : null, trueLiterals);
            blockMe = false;
            return conflict;}

        // both literals are undefined. We try to find a consistent model extension
        if(modelStack.extendModel) {
            for(int i = 1; i >= -1; i -=2) {
                if(sign == 1) {sign1 = i; sign2 = -i;} // predicate true: opposite signs
                else          {sign1 = i; sign2 = i;}  // predicate false: same signs
                modelStack.push();
                trueLiterals = new IntArrayList(new int[]{sign1*literal1, sign2*literal2});
                modelStack.makeTrue(sign1*literal1, null);
                modelStack.makeTrue(sign2*literal2, null);
                Conflict conflict1 = modelStack.propagate(sign1*literal1, trueLiterals);
                Conflict conflict2 = modelStack.propagate(sign2*literal2, trueLiterals);
                modelStack.pop();
                if(conflict1 == null && conflict2 == null) {
                    for(int literal : trueLiterals)
                        modelStack.makeTrue(literal, null);
                    return null;}}
            return CONFLICT;} // both potential models are inconsistent. Should not happen.
        return null;}

    /**
     * Propagates truth assignments from the right-hand side of the represented
     * equivalence to the left-hand predicate.
     *
     * @param trueLiterals collects the newly assigned true literals.
     * @return a conflict if propagation detects an inconsistent assignment, or null
     *         if no conflict is found
     */
    @Override
    protected Conflict propagateEqLiterals(IntArrayList trueLiterals){
        if(!modelStack.isUndefined(predicate)) return propagatePredicate(trueLiterals);
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        if(sign1 != 0 && sign2 != 0) {
            blockMe = true;
            int sign = -sign1 * sign2; // if both literals are positive then the predicate must become negative.
            int literal = sign*predicate;
            trueLiterals.add(literal);
            Conflict conflict = modelStack.makeTrue(literal,
                    trackReasoning ? new InfPropagator(sign, eqLiterals, new int[]{sign1, sign2}, literal, this) : null, trueLiterals);
            blockMe = false;
            return conflict;}
        return null;}

    /**
     * Determines whether the current assignments satisfy the represented XOR equivalence.
     * The equivalence is satisfied when the predicate is true and the operand literals have
     * opposite truth signs, or when the predicate is false and the operand literals have the
     * same truth sign. If the predicate or either operand is undefined, the equivalence is
     * not considered satisfied.
     *
     * @return true if the current model satisfies the XOR equivalence, otherwise false
     */
    @Override
    public boolean isSatisfied() {
        int sign1 = modelStack.sign(literal1);
        int sign2 = modelStack.sign(literal2);
        switch(modelStack.sign(predicate)) {
            case 1:  return sign1 != 0 && sign1 == -sign2;
            case -1: return sign1 != 0 && sign1 == sign2;}
        return false;}

}
