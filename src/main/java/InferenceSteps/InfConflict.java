package InferenceSteps;

import Datastructures.Symboltable;

public class InfConflict extends InferenceStep{
    public InfConflict(int literal, Conflict conflict) {
        super("literal");
    }
    @Override
    public String title() {
        return "";
    }

    @Override
    public String rule(Symboltable symboltable) {
        return "";
    }

    @Override
    public String toString(Symboltable symboltable) {
        return "";
    }
}
