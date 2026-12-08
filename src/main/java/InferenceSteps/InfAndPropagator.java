package InferenceSteps;

import Datastructures.Symboltable;
import Datastructures.Theory.AndPropagator;

public class InfAndPropagator extends InferenceStep{
    int oldTrueLiteral;
    int newTrueLiteral;
    int[] oldTrueLiterals = null;
    AndPropagator propagator;

    public InfAndPropagator(int oldTrueLiteral, int newTrueLiteral, AndPropagator propagator){
        this.oldTrueLiteral = oldTrueLiteral;
        this.newTrueLiteral = newTrueLiteral;
        this.propagator = propagator;
    }
    public InfAndPropagator(int[] oldTrueLiteral, int newTrueLiteral, AndPropagator propagator){
        this.oldTrueLiterals = oldTrueLiterals;
        this.newTrueLiteral = newTrueLiteral;
        this.propagator = propagator;
    }


    @Override
    public String title() {
        return  propagator.isEquivalence() ? "Equivalence" : "And-Gate";}

    @Override
    public String rule(Symboltable symboltable) {
        return "Application of equivalence " +propagator.toString(symboltable);
    }

    @Override
    public String toString(Symboltable symboltable) {
        if(oldTrueLiterals == null)
            return Symboltable.toString(oldTrueLiteral,symboltable) + " and " +
                    propagator.toString(symboltable) + " => " +
                    Symboltable.toString(newTrueLiteral,symboltable);
        StringBuilder st = new StringBuilder();
        for(int i = 0; i < oldTrueLiterals.length; i++){
            st.append(Symboltable.toString(oldTrueLiterals[i],symboltable));
            if(i != oldTrueLiterals.length - 1)
                st.append(" and ");}
        return st.toString() + " => " + Symboltable.toString(newTrueLiteral,symboltable);
    }
}
