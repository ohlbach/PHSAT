package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.Conflict;
import InferenceSteps.InferenceStep;

public class InfRefuted extends InferenceStep {
    int literal;
    Conflict conflict;

    public InfRefuted(int literal, Conflict conflict) {
    this.literal = literal;
    this.conflict = conflict;
    }

    @Override
    public String title() {
        return "Refutation of the Opposite";
    }

    @Override
    public String toString(Symboltable symboltable) {
        return "Refutation of " + Symboltable.toString(-literal,symboltable) +
                "causes truth of " + Symboltable.toString(literal,symboltable)+ "\n"+
                conflict.toString(symboltable);
    }
}
