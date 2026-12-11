package Datastructures.Results;

import Algorithms.Propagators.TruthPropagator;

public class ContradictoryTruths extends Unsatisfiable{
    /**
     * the constructor. It sets the endTime.
     *
     * @param truthPropagator    a name of the result (eg. satisfiable, aborted etc.)
     * @param startTime the time when the reasoning started.
     */
    public ContradictoryTruths(TruthPropagator truthPropagator, int literal, long startTime) {
        super(null, null, startTime);
    }
}
