package Solvers.Backtracker;

import Datastructures.Symboltable;

import java.util.Arrays;
import java.util.Comparator;

import static Utilities.Utilities.shuffleArray;

public class PredicateSequence {
    /** the number of predicates */
    private int predicates;

    /** determines the sequence of predicates which are temporally set to true.*/
    private int[] predicateSequence;

    /** maps each predicate to its position in the predicateSequence array- */
    private int[] predicatePositions;

    /**
     * Constructs a new PredicateSequence with the specified number of predicates.
     *
     * @param predicates the number of predicates for the sequence
     */
    public PredicateSequence(int predicates) {
        this.predicates = predicates;
        predicateSequence = new int[predicates+1];
        predicatePositions = new int[predicates+1];
      }

    /**
     * Creates or reuses a PredicateSequence object with the specified number of predicates.
     * If the provided PredicateSequence object is null, a new instance is created.
     * Otherwise, the existing PredicateSequence object is reused by resetting it with the given predicates.
     *
     * @param predicateSequence the existing PredicateSequence object, or null if a new one is to be created
     * @param predicates the number of predicates for the sequence
     * @return a PredicateSequence instance with the specified number of predicates
     */
    public static PredicateSequence makePredicateSequence(PredicateSequence predicateSequence, int predicates) {
      return (predicateSequence == null) ? new PredicateSequence(predicates):
              predicateSequence.reuseSequence(predicates);}

    /**
     * Reuses the given data structures of the temporary model for a new backtracker with a new global model.
     * @param predicates a new number of predicates
     */
    private PredicateSequence reuseSequence(int predicates) {
        this.predicates = predicates;
        if(predicates > predicateSequence.length) {
            predicateSequence = new int[predicates+1];
            predicatePositions = new int[predicates+1];}
        else {
            Arrays.fill(predicateSequence, 0);
            Arrays.fill(predicatePositions, 0);}
        return this;}

    /**
     * Retrieves the predicate at the specified position in the predicate sequence.
     *
     * @param predicatePosition the position of the predicate to retrieve from the predicate sequence
     * @return the predicate at the given position
     */
    public int getPredicate(int predicatePosition) {
        return predicateSequence[predicatePosition];}

    /** initializes the predicate sequence.
     * <br>
     * The predicates are sorted as follows:<br>
     * - seed &gt;= 0:              randomly<br>
     * - predicateArrangement == 1: just the sequence of natural numbers: 1,2,...<br>
     * - predicateArrangement == 2: just the inverse sequence of natural numbers: n,n-1,...<br>
     * - predicateArrangement == 3: predicates in the order of the comparator.<br>
     * - predicateArrangement == 4: predicates in the reverse order of the comparator.<br>
     * The comparator may be used to sort the predicates according to the number of occurrences in the clauses.<br>
     * For example, predicates 10 &lt; 15 if there are fewer clauses with 10 than with 15. <br>
     * In this case: predicateArrangement = 3: fewer occurrences first.<br>
     *               predicateArrangement = 4: more occurrences first.<br>
     *
     * @param predicateArrangement see above
     * @param seed                 for the random number generator
     * @param comparator           for comparing predicates
     */
     public void initializePredicateSequence(int predicates, int predicateArrangement, int seed,
                                               Comparator<Integer> comparator) {
        reuseSequence(predicates);
        if(seed >= 0) {initializePredicateSequenceRandomly(predicates, seed); return;}

        switch(predicateArrangement) {
            case 1: // up
                for (int predicate = 1; predicate <= predicates; ++predicate) {
                    predicateSequence[predicate] = predicate;
                    predicatePositions[predicate] = predicate;}
                return;
            case 2: // down
                for (int predicate = 1; predicate <= predicates; ++predicate) {
                    predicateSequence[predicates-predicate+1] = predicate;
                    predicatePositions[predicate] = predicates-predicate+1;}
                return;}
        Integer[] sequence = new Integer[predicates +1]; // sorting with a comparator works only with Object-arrays.
        for (int predicate = 1; predicate <= predicates; predicate++) {sequence[predicate] = predicate;}
        Arrays.sort(sequence,1,predicates+1,comparator);
         switch(predicateArrangement) {
             case 3: // comparator up
                 for (int predicate = 1; predicate <= predicates; ++predicate) {
                     predicateSequence[predicate] = sequence[predicate];
                     predicatePositions[predicate] = predicate;}
                 return;
             case 4: // comparator down
                 for (int predicate = 1; predicate <= predicates; ++predicate) {
                     predicateSequence[predicates-predicate+1] = sequence[predicate];
                     predicatePositions[predicate] = predicates-predicate+1;}}}

    /**
     * Initializes the predicate sequence randomly based on the given seed.
     *
     * @param seed The seed for the random number generator.
     */
    private void initializePredicateSequenceRandomly(int predicates,int seed) {
        for(int predicate = 1; predicate <= predicates; ++predicate) predicateSequence[predicate] = predicate;
        shuffleArray(predicateSequence,1,predicates, seed);
        for(int position = 1; position <= predicates; ++position) {
            predicatePositions[predicateSequence[position]] = position;}}

    /**
     * Converts the current predicate sequence to its string representation using the provided symbol table.
     * Each valid predicate in the sequence is converted to a string using the symbol table and appended
     * to the result, separated by commas.
     *
     * @param symboltable the symbol table used for converting predicates to their string representations
     * @return a string representation of the current predicate sequence,
     *         or an empty string if no valid predicates are present
     */
    public String toString(Symboltable symboltable) {
        StringBuilder st = new StringBuilder();
        for(int predicate = 1; predicate <= predicates; ++predicate) {
            if(predicateSequence[predicate] == 0) continue;
            st.append(Symboltable.toString(predicateSequence[predicate],symboltable)).append(",");}
        if(st.length() == 0) return "";
        String str = st.toString();
        return str.substring(0,str.length()-1);}
}
