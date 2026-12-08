package Datastructures.Theory;

import Datastructures.Symboltable;
import InferenceSteps.InfOrEquivalence;
import InferenceSteps.InfOrPropagator;
import it.unimi.dsi.fastutil.ints.IntArrayList;

public class OrPropagator extends TruthPropagator {

    private final int predicate;
    private final int[] orLiterals;


    public OrPropagator(int predicate, int[] orLiterals, ModelStack modelStack,
                        InfOrEquivalence orEquivalence, boolean trackReasoning) {
        assert predicate > 0;
        assert orLiterals.length > 1;  // otherwise it is just an equivalence p = q
        super(modelStack, trackReasoning,orEquivalence);
        this.predicate = predicate;
        this.orLiterals = orLiterals;
        modelStack.addTruthPropagator(predicate,this);
        for(int literal : orLiterals) modelStack.addTruthPropagator(literal,this);
    }

    protected int propagatePosRight(IntArrayList trueLiterals) {
        assert(modelStack.isTrue(predicate));
        int unassigned = 0;
        for(int lit : orLiterals) {
            if(modelStack.isTrue(lit)) return 0; // one true literal is enough
            if(modelStack.isFalse(lit)) continue;
            if(unassigned != 0) return 0;
            unassigned = lit;} // two unassigned literals, no decision possible

        if(unassigned == 0) return predicate; // all are false; contradiction
        modelStack.makeTrue(unassigned, // the only unassigned literal must be true.
                    trackReasoning ? new InfOrPropagator(predicate, unassigned,this) : null);
            trueLiterals.add(unassigned);
            trueLiterals.add(unassigned);
        return 0;}

    protected int propagateNegRight(IntArrayList trueLiterals) {
        assert(modelStack.isFalse(predicate));
        for(int lit : orLiterals) {
            if(modelStack.isTrue(lit)) return lit; // all literals must be false.
            if(modelStack.isFalse(lit)) continue;
            modelStack.makeTrue(-lit, // the only unassigned literal must be true.
                trackReasoning ? new InfOrPropagator(predicate, -lit,this) : null);
            trueLiterals.add(-lit);}
        return 0;}

    protected int propagatePosLeft(IntArrayList trueLiterals) {
        for(int lit : orLiterals) { // one of them is true.
            if(modelStack.isTrue(lit)) {
                if(modelStack.isFalse(predicate)) return predicate; // should be true
                if(modelStack.isTrue(predicate)) return 0;
                modelStack.makeTrue(predicate,
                        trackReasoning ? new InfOrPropagator(lit, predicate,this) : null);
                trueLiterals.add(predicate);}}
        return 0;}

    protected int propagateNegLeft(IntArrayList trueLiterals) {
        for(int lit : orLiterals) { // one of them is false.
            if(modelStack.isTrue(lit)) {
                if(modelStack.isFalse(predicate)) return predicate; // should be true
                if(modelStack.isTrue(predicate)) return 0;
                modelStack.makeTrue(predicate,
                        trackReasoning ? new InfOrPropagator(lit, predicate,this) : null);
                trueLiterals.add(predicate);}}
        // all literals are false.
        if(modelStack.isTrue(predicate)) return predicate; // contradiction
        modelStack.makeTrue(-predicate,
                trackReasoning ? new InfOrPropagator(orLiterals[0], -predicate,this) : null);
        trueLiterals.add(-predicate);
        return 0;}


    @Override
    public int propagateTruth(int trueLiteral, IntArrayList trueLiterals) {
        assert(modelStack.isTrue(trueLiteral));
        if(trueLiteral == predicate) return propagatePosRight(trueLiterals);
        if(trueLiteral == -predicate) return propagateNegRight(trueLiterals);
        for(int lit : orLiterals) {
            if(trueLiteral == lit)  return propagatePosLeft(trueLiterals);
            if(trueLiteral == -lit)  return propagateNegLeft(trueLiterals);}
        return 0;
    }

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
