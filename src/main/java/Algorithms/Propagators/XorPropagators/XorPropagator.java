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
