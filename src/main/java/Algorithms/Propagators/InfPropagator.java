package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.InferenceStep;

/** Represents an inference step caused by truth propagation for an equivalence:<br>
 * and-equivalence (p = q_1 &amp; ... &amp; q_n) (special case: n = 1) <br>
 * or-equivalence (p = q_1 | ... | q_n) <br>
 * xor-equivalence (p = q_1 ⊕ q_2)
 * <br>
`* The inference step records the truth value of the predicate, the participating
 * literals, their truth values. The propagator is used for formatting
 * the conflict description.
 */
public class InfPropagator extends InferenceStep {
    /** the truth value of the predicate +1 (true),-1(false) or 0 (unknown) */
    private final int predTruth;
    /** the right hand side literals of the equivalence */
    private final int[] literals;
    /** the truth values of the literals on the right hand side of the equivalence +1 (true),-1(false) or 0 (unknown) */
    private final int[] litTruths;
    /** the newly derived literal */
    private final int newLiteral;
    /** the propagator. It is used for formatting the conflict description */
    private final TruthPropagator propagator;

    /**
     * Creates an inference step record for a propagated equivalence.
     *
     * @param predTruth the truth value of the predicate, where {@code 1} represents true,
     *                  {@code -1} represents false, and {@code 0} represents unknown
     * @param literals the literals participating in the propagated constraint
     * @param litTruths the truth values corresponding to the literals, where {@code 1}
     *                  represents true, {@code -1} represents false, and {@code 0}
     *                  represents unknown
     * @param newLiteral the newly derived literal
     * @param propagator the truth propagator used to format or describe the conflict
     */
    public InfPropagator(int predTruth, int[] literals, int[] litTruths, int newLiteral, TruthPropagator propagator) {
        this.predTruth = predTruth;
        this.literals = literals;
        this.litTruths = litTruths;
        this.newLiteral = newLiteral;
        this.propagator = propagator;
        if(propagator.monitor != null) propagator.monitor.accept(toString(propagator.symboltable));
    }

    /**
     * Returns a string representation of the inference step, optionally using a symbol table.<br>
     * Example: "p == ⊤(q) &amp; ⊤(r) => p"<br>
     * Since q and r are true, p must be true as well.
     * Example: "⊤(p) == q ⊕ ⊥(r) => q"<br>
     * Since p is true and r is false, q must be true to satisfy xor.
     *
     * @param symboltable null or a symbol table
     * @return a string representation of the inference step
     */
    @Override
    public String toString(Symboltable symboltable) {
        return "Derived Literal: "+
                TruthPropagator.getTruthString(predTruth, literals, litTruths,  propagator) +
                " => " + Symboltable.toString(newLiteral,symboltable);}

    /**
     * Returns the title for the propagation of equivalences.
     *
     * @return the title string
     */
    @Override
    public String title() {
        return "Propagation of Equivalences";}

    /**
     * Returns the rule description for the application of the associated truth propagator.
     *
     * @return the rule description identifying the applied propagator
     */
    @Override
    public String rule() {
        return "Application of " + propagator.toString();
    }

}
