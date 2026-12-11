package Algorithms.Propagators.OrPropagators;

import Algorithms.Propagators.ConfPropagator;
import Algorithms.Propagators.InfPropagator;
import Algorithms.Propagators.TruthPropagator;
import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

import static InferenceSteps.Conflict.CONFLICT;

public class OrPropagator extends TruthPropagator {

    private final int[] orLiterals;


    public OrPropagator(int predicate, int[] orLiterals, ModelStack modelStack,
                        InfOrEquivalence orEquivalence, boolean trackReasoning,
                        Consumer<String> monitor, Symboltable symboltable) {
        assert predicate > 0;
        assert orLiterals.length > 1;  // otherwise it is just an equivalence p = q
        super(predicate,modelStack, trackReasoning, orEquivalence,monitor,symboltable);
        connective = " | ";
        this.orLiterals = orLiterals;
        modelStack.addTruthPropagator(predicate,this);
        for(int literal : orLiterals)
            modelStack.addTruthPropagator(literal,(IntArrayList literals) -> {return propagateLeft(literals);});
    }

    protected Conflict propagatePosRight(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        int unassigned = 0;
        for(int lit : orLiterals) {
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;}
            if(modelStack.isTrue(lit)) return null; // one true literal is enough
            if(modelStack.isFalse(lit)) continue;
            if(unassigned != 0) return null;
            unassigned = lit;} // two unassigned literals, no decision possible

        if(unassigned == 0) // all are false; contradiction
            return trackReasoning ? new ConfPropagator(1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
        modelStack.makeTrue(unassigned, // the only unassigned literal must be true.
                    trackReasoning ? new InfPropagator(1,orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),unassigned,this) : null);
            trueLiterals.add(unassigned);
            trueLiterals.add(unassigned);
        return null;}

    protected Conflict propagateNegRight(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        for(int lit : orLiterals) {
            if(modelStack.isTrue(lit)) // all literals must be false.
                return trackReasoning ? new ConfPropagator(-1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
            if(modelStack.isFalse(lit)) continue;
            modelStack.makeTrue(-lit, // the only unassigned literal must be true.
                trackReasoning ? new InfPropagator(-1, orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),-lit,this) : null);
            trueLiterals.add(-lit);}
        return null;}

    protected Conflict propagateLeft(IntArrayList trueLiterals) {
        for(int lit : orLiterals) { // one of them is true.
            if(modelStack.isUndefined(lit) && modelStack.hasTruthPropagator(lit)) {
                Conflict conflict = checkByPropagators(lit,trueLiterals);
                if(conflict != null) return conflict;};

            if(modelStack.isTrue(lit)) {
                if(modelStack.isFalse(predicate))  // should be true
                    return trackReasoning ? new ConfPropagator(-1, orLiterals,TruthPropagator.getTruths(orLiterals,modelStack),this) : CONFLICT;
                if(modelStack.isTrue(predicate)) return null;
                modelStack.makeTrue(predicate,
                        trackReasoning ? new InfPropagator(0, orLiterals, TruthPropagator.getTruths(orLiterals,modelStack),predicate,this) : null);
                trueLiterals.add(predicate);
                break;}}
        return null;}



    /**
     * Returns a string representation of this equivalence using the specified symbol table
     * to resolve the predicate and literal symbols.
     *
     * @param symboltable the symbol table used to convert the predicate and literals to strings
     * @return a string representation of this equivalence
     */
    public String toString(Symboltable symboltable) {
        StringBuilder st = new StringBuilder();
        st.append(Symboltable.toString(predicate,symboltable)).append(" <=> ");
        st.append(Symboltable.toString(orLiterals[0],symboltable));
        for(int i = 1; i < orLiterals.length; i++) {
            st.append(" | ").append(Symboltable.toString(orLiterals[i],symboltable));}
        return st.toString();}
}
