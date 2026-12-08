package Datastructures.Theory;

import Datastructures.Symboltable;
import InferenceSteps.InfAndEquivalence;
import InferenceSteps.InfXorPropagator;
import it.unimi.dsi.fastutil.ints.IntArrayList;

public class XorPropagator extends TruthPropagator{
    private final int literal1;
    private final int literal2;

    public XorPropagator(int predicate, int literal1, int literal2, ModelStack modelStack,
                         InfAndEquivalence andEquivalence, boolean trackReasoning) {
        assert predicate > 0;
        super(predicate,modelStack, trackReasoning, andEquivalence);
        this.literal1 = literal1;
        this.literal2 = literal2;
        modelStack.addTruthPropagator(literal1,this);
        modelStack.addTruthPropagator(literal2,this);
    }
    @Override
    protected int propagatePosRight(IntArrayList trueLiterals) {
        assert modelStack.isTrue(predicate);
        if(modelStack.isTrue(literal1)) {
            if(modelStack.isTrue(literal2)) return literal1;
            if(modelStack.isFalse(literal2)) return 0;
            modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfXorPropagator(predicate, -literal2,this) : null);
            trueLiterals.add(-literal2);
            return 0;}
        if(modelStack.isTrue(literal2)) {
            if(modelStack.isTrue(literal1)) return literal2;
            if(modelStack.isFalse(literal1)) return 0;
            modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfXorPropagator(predicate, -literal1,this) : null);
            trueLiterals.add(-literal1);
        return 0;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isFalse(literal2)) return literal1;
            if(modelStack.isTrue(literal2)) return 0;
            modelStack.makeTrue(literal2,
                    trackReasoning ? new InfXorPropagator(predicate, literal2,this) : null);
            trueLiterals.add(literal2);
            return 0;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isFalse(literal1)) return literal1;
            if(modelStack.isTrue(literal1)) return 0;
            modelStack.makeTrue(literal1,
                    trackReasoning ? new InfXorPropagator(predicate, literal1,this) : null);
            trueLiterals.add(literal1);
            return 0;}
        return 0;}

    @Override
    protected int propagateNegRight(IntArrayList trueLiterals) {
        assert modelStack.isFalse(predicate);
        if(modelStack.isTrue(literal1)) {
            if(modelStack.isFalse(literal2)) return literal1;
            if(modelStack.isTrue(literal2)) return 0;
            modelStack.makeTrue(literal2,
                    trackReasoning ? new InfXorPropagator(predicate, literal2,this) : null);
            trueLiterals.add(literal2);
            return 0;}
        if(modelStack.isTrue(literal2)) {
            if(modelStack.isFalse(literal1)) return literal2;
            if(modelStack.isTrue(literal1)) return 0;
            modelStack.makeTrue(literal1,
                    trackReasoning ? new InfXorPropagator(predicate, literal1,this) : null);
            trueLiterals.add(literal1);
            return 0;}
        if(modelStack.isFalse(literal1)) {
            if(modelStack.isTrue(literal2)) return literal1;
            if(modelStack.isFalse(literal2)) return 0;
            modelStack.makeTrue(-literal2,
                    trackReasoning ? new InfXorPropagator(predicate, -literal2,this) : null);
            trueLiterals.add(-literal2);
            return 0;}
        if(modelStack.isFalse(literal2)) {
            if(modelStack.isTrue(literal1)) return literal1;
            if(modelStack.isFalse(literal1)) return 0;
            modelStack.makeTrue(-literal1,
                    trackReasoning ? new InfXorPropagator(predicate, -literal1,this) : null);
            trueLiterals.add(-literal1);
            return 0;}
        return 0;}

    protected int propagateLeft(IntArrayList trueLiterals) {
        if((modelStack.isTrue(literal1) & modelStack.isFalse(literal2)) ||
                (modelStack.isFalse(literal1) & modelStack.isTrue(literal2))) {
            if(modelStack.isTrue(predicate)) return 0;
            if(modelStack.isFalse(predicate)) return -predicate;
            modelStack.makeTrue(predicate,
                    trackReasoning ? new InfXorPropagator(literal1, predicate,this) : null);
            trueLiterals.add(predicate);}
        if((modelStack.isTrue(literal1) & modelStack.isTrue(literal2)) ||
                (modelStack.isFalse(literal1) & modelStack.isFalse(literal2))) {
            if(modelStack.isFalse(predicate)) return 0;
            if(modelStack.isTrue(predicate)) return predicate;
            modelStack.makeTrue(-predicate,
                    trackReasoning ? new InfXorPropagator(literal1, -predicate,this) : null);
            trueLiterals.add(-predicate);}
        return 0;}




    @Override
    public String toString(Symboltable symboltable) {
        return "";
    }
}
