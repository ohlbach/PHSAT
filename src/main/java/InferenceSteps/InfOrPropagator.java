package InferenceSteps;

import Datastructures.Symboltable;
import Datastructures.Theory.OrPropagator;

public class InfOrPropagator  extends InferenceStep {
    int oldTrueLiteral;
    int newTrueLiteral;
    int[] oldTrueLiterals = null;
    OrPropagator propagator;

    public InfOrPropagator(int oldTrueLiteral, int newTrueLiteral, OrPropagator propagator){
        this.oldTrueLiteral = oldTrueLiteral;
        this.newTrueLiteral = newTrueLiteral;
        this.propagator = propagator;
        propagator.monitor.add(toString(propagator.symboltable));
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
