package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.InferenceStep;

public class InfAssumed extends InferenceStep {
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
    public InfAssumed(int predTruth, int[] literals, int[] litTruths, int newLiteral, TruthPropagator propagator) {
        this.predTruth = predTruth;
        this.literals = literals;
        this.litTruths = litTruths;
        this.newLiteral = newLiteral;
        this.propagator = propagator;
        if(propagator.monitor != null) propagator.monitor.accept(toString(propagator.symboltable));
    }


    @Override
    public String title() {
        return "";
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
        return "Assumed Literal: "+ Symboltable.toString(newLiteral,symboltable) + " in " +
                TruthPropagator.getTruthString(predTruth, literals, litTruths,  propagator);}
}
