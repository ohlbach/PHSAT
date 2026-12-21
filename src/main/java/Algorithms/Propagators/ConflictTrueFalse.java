package Algorithms.Propagators;

import Datastructures.Symboltable;
import InferenceSteps.Conflict;

/**
 * Represents a conflict in which assigning either truth value to the same literal
 * leads to a contradiction.
 *<br>
 * The conflict records the literal involved and the two underlying conflicts
 * produced by the positive and negative assignments. Its textual representation
 * reports that both the true and false values of the literal yield contradictions.
 */
public class ConflictTrueFalse extends Conflict {
    /** the literal involved in the conflict */
    private final int literal;
    /** the conflict produced by assigning the positive truth value */
    private final Conflict positive;
    /** the conflict produced by assigning the negative truth value */
    private final Conflict negative;

    /**
     * Creates a conflict indicating that assigning either truth value to the specified
     * literal results in a contradiction.
     *
     * @param literal the literal for which both positive and negative assignments lead to conflicts
     * @param positive the conflict produced by assigning the positive truth value to the literal
     * @param negative the conflict produced by assigning the negative truth value to the literal
     */
    public ConflictTrueFalse(int literal, Conflict positive, Conflict negative) {
        this.literal = literal;
        this.positive = positive;
        this.negative = negative;
    }

    /**
     * Returns a string representation of the contradiction for the literal resolved
     * through the specified symbol table.
     *
     * @param symboltable the symbol table used to convert the literal to its textual representation
     * @return a string describing the contradictory positive and negative values for the literal
     */
    public String toString(Symboltable symboltable) {
        String lit = Symboltable.toString(Math.abs(literal),symboltable);
        return "Both values: ⊤(" + lit + ") and ⊥(" + lit + ") yield a contradiction:\n" +
        positive.toString() + " and\n" + negative.toString();
    }
}