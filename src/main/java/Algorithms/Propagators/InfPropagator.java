package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.InferenceStep;

public class InfPropagator extends InferenceStep {
    private int predTruth;
    private int[] literals;
    private int[] litTruths;
    private int newLiteral;
    private TruthPropagator propagator;

    public InfPropagator(int predTruth, int[] literals, int[] litTruths, int literal, TruthPropagator propagator) {
        this.predTruth = predTruth;
        this.literals = literals;
        this.litTruths = litTruths;
        this.newLiteral = literal;
        this.propagator = propagator;}

    @Override
    public String toString(Symboltable symboltable) {
        StringBuilder st = new StringBuilder();
        return "Derived Literal: "+
                TruthPropagator.getTruthString(predTruth, literals, litTruths,  propagator) +
                " => " + Symboltable.toString(newLiteral,symboltable);}

    @Override
    public String title() {
        return "Propagation of Equivalences";}

    @Override
    public String rule(Symboltable symboltable) {
        return "Application of " + propagator.toString();
    }

}
