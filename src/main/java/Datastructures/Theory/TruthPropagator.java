package Datastructures.Theory;

import Datastructures.Symboltable;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

public abstract class TruthPropagator {
    final ModelStack modelStack;
    final boolean trackReasoning;
    final InferenceStep sourceStep;

    public TruthPropagator(ModelStack modelStack, boolean trackReasoning, InferenceStep sourceStep) {
        this.modelStack = modelStack;
        this.trackReasoning = trackReasoning;
        this.sourceStep = sourceStep;
    }
    protected abstract int propagatePosRight(IntArrayList trueLiterals);
    protected abstract int propagateNegRight(IntArrayList trueLiterals);
    protected abstract int propagatePosLeft(IntArrayList trueLiterals);
    protected abstract int propagateNegLeft(IntArrayList trueLiterals);
    public abstract int propagateTruth(int literal, IntArrayList trueLiterals);

    public abstract String toString(Symboltable symboltable);

    /**
     * Returns a string representation of this equivalence.
     *
     * @return the string representation of this equivalence.
     */
    public String toString() {
        return toString(null);}

    /**
     * Returns an extended string representation of this equivalence using the specified
     * symbol table to resolve the predicate and literal symbols. If inference and
     * equivalence information is available, it is appended as source information.
     *
     * @param symboltable the symbol table used to convert the predicate, literals, and origin information to strings
     * @return an extended string representation of this equivalence, including source information when available
     */
    public String toStringWithSource(Symboltable symboltable) {
        String st = toString(symboltable);
        if(sourceStep != null)
            st += "\nSource:\n" + sourceStep.toString(symboltable);
        return st;}
}
