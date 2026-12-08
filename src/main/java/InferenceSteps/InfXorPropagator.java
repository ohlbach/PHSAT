package InferenceSteps;

import Datastructures.Symboltable;
import Datastructures.Theory.XorPropagator;

public class InfXorPropagator extends InferenceStep {
    int oldTrueLiteral;
    int newTrueLiteral;
    int[] oldTrueLiterals = null;
    XorPropagator propagator;

    public InfXorPropagator(int oldTrueLiteral, int newTrueLiteral, XorPropagator propagator){
        this.oldTrueLiteral = oldTrueLiteral;
        this.newTrueLiteral = newTrueLiteral;
        this.propagator = propagator;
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
