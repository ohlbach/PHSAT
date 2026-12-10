package Datastructures.Theory;

import Datastructures.Symboltable;
import InferenceSteps.InferenceStep;

/**
 * Represents an inference step that records a consequence derived by XOR propagation.
 *
 * The step describes how an XorPropagator determines the value of one involved
 * literal from the known truth values of the other literals in the XOR relation.
 * It provides a fixed inference title, a rule description based on the associated
 * propagator, and a symbol-table-aware textual explanation of the propagated
 * literal.
 */
public class InfXorPropagator extends InferenceStep {
    String predicate; // "⊤" or "⊥" depending on the predicate's truth value
    String literal1;  // "⊤" or "⊥" depending on literal1's truth value
    String literal2;  // "⊤" or "⊥" depending on literal2's truth value
    int literal;      // the derived literal
    XorPropagator propagator; // the propagator that derived this inference step

    /**
     * Creates an XOR propagation inference step for a derived literal.
     *
     * The supplied truth values are recorded as logical truth symbols and are used
     * together with the associated XOR propagator to describe how the given literal
     * was inferred.
     *
     * @param predicate the truth value assigned to the XOR predicate
     * @param literal1 the truth value assigned to the first literal in the XOR relation
     * @param literal2 the truth value assigned to the second literal in the XOR relation
     * @param literal the literal derived by XOR propagation
     * @param propagator the XOR propagator responsible for deriving this inference step
     */
    public InfXorPropagator(boolean predicate, boolean literal1, boolean literal2, int literal, XorPropagator propagator){
        this.predicate = predicate ? "⊤" : "⊥";
        this.literal1 = literal1 ? "⊤" : "⊥";
        this.literal2 = literal2 ? "⊤" : "⊥";
        this.literal = literal;
        this.propagator = propagator;
        if(propagator.monitor != null) propagator.monitor.accept(toString(propagator.symboltable));
    }

    /**
     * Returns the title of the algorithm or process.
     *
     * @return the title "Xor-Propagation"
     */
    @Override
    public String title() {
        return "Xor-Propagation";
    }

    /**
     * Returns a textual description of the consequences produced by the associated XOR propagator.
     *
     * @param symboltable the symbol table used to resolve predicate and literal names in the propagator description
     * @return a string describing the consequences of the XOR propagator
     */
    @Override
    public String rule(Symboltable symboltable) {
        return "Consequences of " + propagator.toString(symboltable);}

    /**
     * Returns a string representation of this propagation step using the supplied symbol table
     * to resolve literal identifiers to symbolic names. The returned text describes the applicable
     * predicate and literal relationship and the derived literal. If the stored literal does not
     * match the propagated predicate or either propagated operand, an empty string is returned.
     *
     * @param symboltable the symbol table used to convert literal identifiers into their string representations
     * @return a formatted string describing the propagation result, or an empty string if no matching propagated literal is found
     */
    @Override
    public String toString(Symboltable symboltable) {
        if(literal == Math.abs(propagator.predicate)) {
            return literal1 + "("+Symboltable.toString(propagator.literal1,symboltable) + ")"+
                    " ⊕ " + literal2 + "("+Symboltable.toString(propagator.literal2,symboltable) + ") + => " +
                    Symboltable.toString(literal,symboltable);}

        if(literal == Math.abs(propagator.literal1)) {
            return propagator.toString(symboltable) + " and " +
                    predicate + "("+Symboltable.toString(propagator.predicate,symboltable) + ")"+
                    " ⊕ " + literal2 + "("+Symboltable.toString(propagator.literal2,symboltable) + ") + => " +
                    Symboltable.toString(literal,symboltable);}

        if(literal == Math.abs(propagator.literal2)) {
            return propagator.toString(symboltable) + " and " +
                    predicate + "("+Symboltable.toString(propagator.predicate,symboltable) + ")"+
                    " ⊕ " + literal1 + "("+Symboltable.toString(propagator.literal1,symboltable) + ") + => " +
                    Symboltable.toString(literal,symboltable);}
        return "";
    }
}
