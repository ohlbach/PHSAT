package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.Conflict;

public class ConfPropagator extends Conflict {
    private int predTruth;
    private int[] literals;
    private int[] litTruths;
    private TruthPropagator propagator;
    public ConfPropagator(int predTruth, int[] literals, int[] litTruths, TruthPropagator propagator) {
        this.predTruth = predTruth;
        this.litTruths = litTruths;
        this.propagator = propagator;}

    public String toString(Symboltable symboltable) {
        return "Conflict at equivalence: "+
                TruthPropagator.getTruthString(predTruth, literals, litTruths,  propagator);}

}
