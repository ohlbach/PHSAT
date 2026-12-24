package Algorithms.Propagators;

import Datastructures.Symboltable;
import Datastructures.Theory.ModelStack;
import InferenceSteps.Conflict;
import InferenceSteps.InfConflict;
import InferenceSteps.InferenceStep;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.function.Consumer;

import static InferenceSteps.Conflict.CONFLICT;

/**
 * Abstract base class for propagators that derive truth assignments from a
 * logical relationship between a predicate and its associated literals.
 * <br>
 * Examples are:
 * <ul>
 *     <li>AND propagator like p = q_1 &amp; ... &amp; q_n or just equality p = q </li>
 *     <li>OR propagator like p = q_1 or ... or q_n </li>
 *     <li>XOR propagator like p = q xor r</li>
 * </ul>
 * Once the left side predicate becomes true or false in the {@link ModelStack},
 * corresponding right-side literals also are made true or false.
 * <br>
 * If enough literals or the right side become true or false,
 * the left side predicate is also made true or false.
 * <br>
 * If, for example in an OR-propagator a literal on the right side is
 * yet unassigned in the {@link ModelStack}, but is forced to be true just by the other
 * equivalences, this is also propagated.
 * <br>
 * A truth propagator is registered with a {@link ModelStack} for a specific
 * predicate and is invoked when relevant literals become true. Concrete
 * subclasses define how truth is propagated when the predicate is true, when
 * the predicate is false, and when one of the related literals is true.
 * <br>
 * Propagation methods add newly derived true literals to the supplied
 * {@code trueLiterals} list and return {@code null} when propagation succeeds
 * without contradiction. A {@link Conflict} return value indicates a detected conflict
 * according to the concrete propagator implementation.
 * <br>
 * The propagator may optionally retain source inference information for
 * reasoning and diagnostic output.
 * <p>
 * Notice that a new truth-propagator may be inconsistent with the other
 * truth propagators (example: p = q; q = r; r = -p).
 * Therefore after creation of a TruthPropagator, {@code checkByPropagators} should be called.
 */
public abstract class TruthPropagator {
    /** the corresponding model */
    protected final  ModelStack modelStack;
    /** if true then reasoning information is retained */
    protected final boolean trackReasoning;
    /** the source inference step */
    protected final InferenceStep sourceStep;
    /** the left hand side of the equivalence */
    public final int predicate;
    /** the right hand side of the equivalence */
    public final int[] eqLiterals;
    /** null or a monitor for monitoring the reasoning steps */
    public final Consumer<String> monitor ;
    /** null or a symbol table for the literals */
    public final Symboltable symboltable;
    /** a connective symbol, &amp;, |, ⊕ */
    public String connective;
    protected boolean blockMe = false;

    protected boolean singleModelSearch = false;

    /**
     * Creates a truth propagator for the specified predicate and registers it with the
     * associated model stack. The registered propagator dispatches to the positive or
     * negative right-propagation logic according to the current truth value of the
     * predicate in the model stack.
     *
     * @param predicate the predicate whose truth value is propagated
     * @param modelStack the model stack that stores truth assignments and receives the
     *                   registered propagator
     * @param sourceStep the inference step that serves as the source for this
     *                   propagator, or null if no source step is associated
     */
    public TruthPropagator(int predicate, int[] eqLiterals, ModelStack modelStack,InferenceStep sourceStep) {
        this.predicate = predicate;
        this.eqLiterals = eqLiterals;
        this.modelStack = modelStack;
        this.trackReasoning = modelStack.trackReasoning;
        this.sourceStep = sourceStep;
        this.monitor = modelStack.monitor;
        this.symboltable = modelStack.symboltable;
        modelStack.addTruthPropagator(predicate,(IntArrayList literals) ->
                modelStack.isTrue(predicate) ? propagatePosPredicate(literals) : propagateNegPredicate(literals));
        for(int literal : eqLiterals)
            modelStack.addTruthPropagator(literal, this::propagateEqLiterals);
    }

    /**
     * Propagates truth for a newly created propagator.<br>
     * If one of the literals has already been assigned truth, the propagator is
     * activated and propagation proceeds.
     *
     * @param trueLiterals collects the newly assigned true literals.
     * @return a detected conflict resulting from propagation, or {@code null} if
     *         propagation completes without conflict
     */
    public Conflict propagateActivate(IntArrayList trueLiterals) {
        switch (modelStack.sign(predicate)) {
            case 1: return propagatePosPredicate(trueLiterals);
            case -1: return propagateNegPredicate(trueLiterals);
            default: return propagateEqLiterals(trueLiterals);}}

    /**
     * Propagates truth assignments from a positively true predicate to the right-hand
     * side of the represented equivalence.
     *
     * @param trueLiterals collects the newly assigned true literals.
     * @return a conflict if propagation detects an inconsistent assignment, or null
     *         if no conflict is found
     */
    protected abstract Conflict propagatePosPredicate(IntArrayList trueLiterals);

    /**
     * Propagates truth assignments from a false predicate to the right-hand side of
     * the represented equivalence.
     *
     * @param trueLiterals the literals currently known to be true and available for
     *                     propagation
     * @return a conflict if propagation detects an inconsistent assignment, or null
     *         if no conflict is found
     */
    protected abstract Conflict propagateNegPredicate(IntArrayList trueLiterals);

    /**
     * Propagates truth assignments from the right-hand side of the represented
     * equivalence to the left-hand predicate.
     *
     * @param trueLiterals collects the newly assigned true literals.
     * @return a conflict if propagation detects an inconsistent assignment, or null
     *         if no conflict is found
     */
    protected Conflict propagateEqLiterals(IntArrayList trueLiterals){
        switch(modelStack.sign(predicate)) {
            case  1: return propagatePosPredicate(trueLiterals);
            case -1: return propagateNegPredicate(trueLiterals);}
        return tryCases(predicate,trueLiterals);
    }

    /**
     * Propagates all equivalent literals conjunctively under the supplied sign.
     * <br>
     * Examples: p = q &amp r (conjunction, true(p)   sign = 1) all must be true <br>
     *           p = q | r    (disjunction, false(p) sign = -1) all must be false
     *           <br>
     * All equivalent literals are force to become true (sign = 1) or false (sign = -1) <br>
     * If this causes a conflict then the Conflict object is returned.
     * <br>
     * After all literals have been forced to become true or false,
     * they are propagated by the other propagators.
     *
     * @param sign the polarity used to determine the truth value to assign to each equivalent literal
     * @param trueLiterals the list to which newly forced true literals are appended during propagation
     * @return the detected conflict, or {@code null} if propagation completes without conflict
     */
    protected Conflict propagateConjunctively(int sign,IntArrayList trueLiterals) {
        if(blockMe) return null; // left propagation has already been done
        int predSign = modelStack.sign(predicate);
        int litsStart = trueLiterals.size();
        for(int literal : eqLiterals) {
            switch(modelStack.sign(literal)*sign) {
                case 1: continue;
                case -1:
                    blockMe = false;
                    return trackReasoning ? new ConflictAtPropagation(predSign, eqLiterals,TruthPropagator.getTruths(eqLiterals,modelStack),this) : CONFLICT;}
            modelStack.makeTrue(literal*sign,
                    trackReasoning ? new InfPropagator(predSign, eqLiterals,TruthPropagator.getTruths(eqLiterals,modelStack), literal*sign,this) : null);
            trueLiterals.add(literal*sign);}
        int litsEnd = trueLiterals.size();
        blockMe = true; // left propagation must be stopped
        for(int i = litsStart; i < litsEnd; i++) { // now all propagations are started
            int literal = trueLiterals.getInt(i);
            Conflict conflict = modelStack.propagate(literal,trueLiterals);
            if(conflict != null) {blockMe = false; return conflict;}}
        blockMe = false;
        return null;}


    /**
     * Propagates all equivalent literals disjunctively under the supplied sign.
     * <br>
     * Examples:  p = q | r    (disjunction, true(p) sign = 1) at least one must be true. <br>
     *            p = q &amp; r (conjunction, false(p) sign = -1) at least one must be false.
     *           <br>
     * All unsigned literals are checked to see if they can be forced true/false.<br>
     * If there is only one literal left unsigned, it is forced true/false.<br>
     * <br>
     * After a literal has been forced to become true or false,
     * it is propagated by the other propagators.
     *
     * @param sign the polarity used to determine the truth value to assign to each equivalent literal
     * @param trueLiterals the list to which newly forced true literals are appended during propagation
     * @return the detected conflict, or {@code null} if propagation completes without conflict
     */
    protected Conflict propagateDisjunctively(int sign, IntArrayList trueLiterals) {
        int predSign = modelStack.sign(predicate);
        boolean undefined = false;
        for(int literal : eqLiterals) {
            switch(modelStack.sign(literal)*sign) {
                case 1: return null; // one true/false literal is sufficient.
                case 0: undefined = true;}}
        if(!undefined)  // all literals are false/true, but the predicate is true/false.
            return trackReasoning ? new ConflictAtPropagation(predSign, eqLiterals,TruthPropagator.getTruths(eqLiterals,modelStack),this) : CONFLICT;

        Conflict conflict;
        // one undefined literal must be forced true/false.
        for(int literal : eqLiterals) { // literals may be derivable by the equivalences only
            if(modelStack.isUndefined(literal)) {
                modelStack.pushModel();
                IntArrayList newTrueLiterals = new IntArrayList(new int[]{literal*sign});
                blockMe = true;
                conflict = modelStack.makeTrue(literal*sign, null,newTrueLiterals);
                blockMe = false;
                modelStack.popModel();
                if(conflict == null) {
                    for(int lit:newTrueLiterals) {
                        modelStack.makeTrue(lit,null);} // propagation has already been done
                    return null;}}}

        // all literals are false/true, but the predicate is true/false.
        return trackReasoning ? new ConflictAtPropagation(predSign, eqLiterals,TruthPropagator.getTruths(eqLiterals,modelStack),this) : CONFLICT;
    }

    /**
     * Checks an undefined literal by temporarily propagating both possible truth values.
     * <br>
     * If both assignments lead to conflicts, a conflict is returned. If neither assignment
     * conflicts, literals derived in common by both assignments are made true. If exactly
     * one assignment conflicts, the opposite assignment is made true and its derived
     * literals are propagated. When reasoning tracking is enabled, inference steps are
     * preserved for derived literals and conflicts.
     * <br>
     * If single model search is enabled, the first assignment that does not lead to a
     * conflict is made true and its derived literals are propagated. When reasoning
     * tracking is enabled, inference steps are preserved for derived literals and
     * conflicts.
     * <br>
     * @param literal the undefined literal to test by propagation; must not be the
     *                predicate represented by this propagator
     * @param trueLiterals the collection to which newly proven true literals are added
     * @return a conflict if both truth values for the literal are contradictory, or
     *         null if propagation succeeds without deriving an immediate conflict
     */
    public Conflict tryCases(int literal, IntArrayList trueLiterals) {
        assert modelStack.isUndefined(literal);
        IntArrayList posDerived = new IntArrayList(new int[]{literal});
        InferenceStep[] posSteps = null; InferenceStep[] negSteps = null;
        modelStack.pushModel();
        Conflict posConflict = modelStack.makeTrue(literal, null,posDerived);
        if(posConflict == null && singleModelSearch) { // just one model is sufficient
            modelStack.popModel();
            for(int lit: posDerived) modelStack.makeTrue(lit, null);
            return null;}
        if(posConflict == null && trackReasoning) { // save inference steps before pop
            posSteps = new InferenceStep[posDerived.size()];
            for(int i = 0; i < posDerived.size(); i++) {
                posSteps[i] = modelStack.getInferenceStep(posDerived.getInt(i));}}
        modelStack.popModel();

        IntArrayList negDerived = new IntArrayList(new int[]{-literal});
        modelStack.pushModel();
        Conflict negConflict = modelStack.makeTrue(-literal, null, negDerived);
        if(negConflict == null && singleModelSearch) { // just one model is sufficient
            modelStack.popModel();
            for(int lit: negDerived) modelStack.makeTrue(lit, null);
            return null;}
        if(negConflict == null && trackReasoning) { // save inference steps before pop
            negSteps = new InferenceStep[negDerived.size()];
            for(int i = 0; i < negDerived.size(); i++) {
                negSteps[i] = modelStack.getInferenceStep(negDerived.getInt(i));}}
        modelStack.popModel();
        if(posConflict != null && negConflict != null) // contradiction
            return trackReasoning ? new ConflictTrueFalse(literal, posConflict, negConflict) : CONFLICT;
        if(posConflict == null && negConflict == null) { // commonly derived literals become true
            for(int i = 0; i < posDerived.size(); ++i) {
                int derivedLiteral = posDerived.getInt(i);
                if(negDerived.contains(derivedLiteral)) {
                    modelStack.makeTrue(derivedLiteral, trackReasoning ?  posSteps[i] : null, trueLiterals);
                    trueLiterals.add(derivedLiteral);}}
            return null;}
        if(posConflict == null)  { // only -literal causes contradiction
            makeTrue(literal,posDerived,negConflict,trueLiterals,posSteps); return null;}
        if(negConflict == null)  { // only +literal causes contradiction
            makeTrue(-literal,negDerived,posConflict,trueLiterals,negSteps);}
         return null;}

    /**
     * Marks the specified literal and all derived literals as true in the model stack,
     * records the newly true literals, and attaches reasoning information when available.
     * The primary literal is associated with a conflict-based inference reason when
     * reasoning tracking is enabled. Derived literals are associated with the
     * corresponding inference steps if they are provided.
     *
     * @param literal the literal to mark as true
     * @param derivedLiterals the literals derived from the assignment and to be marked true
     * @param conflict the conflict used to build the inference reason for the primary literal
     * @param trueLiterals the collection to which the newly true literals are added
     * @param inferenceSteps the inference steps for the derived literals, or null if no
     *                       inference steps should be attached
     */
    private void makeTrue(int literal, IntArrayList derivedLiterals, Conflict conflict,
                          IntArrayList trueLiterals, InferenceStep[] inferenceSteps) {
         modelStack.makeTrue(literal,trackReasoning ? new InfConflict(literal, conflict) : null);
        trueLiterals.add(literal);
        for(int i = 0; i < derivedLiterals.size(); ++i) {
            int derivedLiteral = derivedLiterals.getInt(i);
            modelStack.makeTrue(derivedLiteral,inferenceSteps != null ? inferenceSteps[i] : null);
            trueLiterals.add(derivedLiteral);}
    }

    /**
     * Returns the current truth status for each specified literal in the model stack.
     * Each result entry corresponds to the literal at the same index in the input array:
     * 1 indicates true, -1 indicates false, and 0 indicates undefined.
     *
     * @param literals the literals whose truth status is to be queried
     * @param modelStack the model stack containing the current truth assignments
     * @return an array of truth status values corresponding to the specified literals
     */
    public static int[] getTruths(int[] literals, ModelStack modelStack) {
        int[] truths = new int[literals.length];
        for(int i = 0; i < literals.length; ++i) {
            if(modelStack.isUndefined(literals[i])) truths[i] = 0;
            else truths[i] = modelStack.isTrue(literals[i]) ? 1 : -1;}
        return truths;}

    /**
     * Builds a string representation of the propagator predicate and its literals with
     * optional truth annotations. A truth value of 1 is rendered as true, -1 as false,
     * and 0 as unannotated. The predicate is followed by the configured connective-joined
     * literal list, with symbols resolved through the propagator symbol table.
     *
     * @param predTruth the truth status of the predicate; 1 for true, -1 for false,
     *                  and 0 for undefined or unannotated
     * @param literals the literals to include in the generated string
     * @param litTruths the truth statuses corresponding to the literals array; each
     *                  entry is 1 for true, -1 for false, or 0 for undefined or unannotated
     * @param propagator the truth propagator providing the predicate, connective, and
     *                   symbol table used to build the string
     * @return a string representation of the predicate and literals with their truth
     *         annotations when specified
     */
    public static String getTruthString(int predTruth, int[] literals, int[] litTruths,
                                        TruthPropagator propagator) {
        StringBuilder st = new StringBuilder();
        if(predTruth == 0) st.append(Symboltable.toString(propagator.predicate,propagator.symboltable)).append(" == ");
        else st.append(predTruth == 1 ? "⊤(" : "⊥(").append(Symboltable.toString(propagator.predicate,propagator.symboltable)).append(") == ");
        for(int i = 0; i < literals.length; ++i) {
            int literal = literals[i];
            if(litTruths[i] == 0)
                st.append(Symboltable.toString(literal,propagator.symboltable));
            else
                st.append(litTruths[i] == 1 ? "⊤(" : "⊥(").
                    append(Symboltable.toString(literal,propagator.symboltable)).append(")");
            st.append(propagator.connective);}
        return st.substring(0,st.length()-propagator.connective.length());
    }

    /**
     * Returns a string representation of this equivalence.
     *
     * @return the string representation of this equivalence.
     */
    public String toString(int[] literals) {
        StringBuilder st = new StringBuilder();
        st.append(Symboltable.toString(predicate,symboltable)).append(") == ");
        for (int literal : literals) {
            st.append(Symboltable.toString(literal, symboltable));
            st.append(connective);}
        return st.substring(0,st.length()-connective.length());}

    /**
     * Returns an extended string representation of this equivalence using the specified
     * symbol table to resolve the predicate and literal symbols. If inference and
     * equivalence information is available, it is appended as source information.
     *
     * @return an extended string representation of this equivalence, including source information when available
     */
    public String toStringWithSource() {
        String st = toString();
        if(sourceStep != null)
            st += "\nSource:\n" + sourceStep.toString(symboltable);
        return st;}
}
