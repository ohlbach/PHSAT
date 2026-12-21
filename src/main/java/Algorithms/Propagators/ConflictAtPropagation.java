package Algorithms.Propagators;

import InferenceSteps.Conflict;

/** Represents a conflict detected during truth propagation for an equivalence:<br>
 * and-equivalence (p = q_1 &amp; ... &amp; q_n) (special case: n = 1) <br>
 * or-equivalence (p = q_1 | ... | q_n) <br>
 * xor-equivalence (p = q_1 ⊕ q_2)
 * <br>
`* The conflict records the truth value of the predicate, the participating
 * literals, their truth values. The propagator is used for formatting
 * the conflict description.
 */
public class ConflictAtPropagation extends Conflict {
    /** the truth value of the predicate +1 (true),-1(false) or 0 (unknown) */
    private final int predTruth;
    /** the right hand side literals of the equivalence */
    private final int[] literals;
    /** the truth values of the literals on the right hand side of the equivalence +1 (true),-1(false) or 0 (unknown) */
    private final int[] litTruths;
    /** the propagator. It is used for formatting the conflict description */
    private final TruthPropagator propagator;

    /**
     * Creates a conflict record for a propagated equivalence or related constraint.
     *
     * @param predTruth the truth value of the predicate, where {@code 1} represents true,
     *                  {@code -1} represents false, and {@code 0} represents unknown
     * @param literals the literals participating in the propagated constraint
     * @param litTruths the truth values corresponding to the literals, where {@code 1}
     *                  represents true, {@code -1} represents false, and {@code 0}
     *                  represents unknown
     * @param propagator the truth propagator used to format or describe the conflict
     */
    public ConflictAtPropagation(int predTruth, int[] literals, int[] litTruths, TruthPropagator propagator) {
        this.predTruth = predTruth;
        this.literals = literals;
        this.litTruths = litTruths;
        this.propagator = propagator;
        if(propagator.monitor != null) propagator.monitor.accept(toString());}

    /**
     * Returns a string representation of the conflict at the equivalence, including
     * the propagated truth information for the predicate and its literals.<br>
     * ⊤(p) means the literal p is true, <br>
     * ⊥(p) means the literal p is false.<br>
     * Just p means literal p is undefined.<br>
     * The propagator's symbol table is used for resolving symbols.
     *
     * @return a string describing the conflict at the equivalence
     */
    public String toString() {
        return "Conflict at equivalence: "+
                TruthPropagator.getTruthString(predTruth, literals, litTruths,  propagator);}

}
