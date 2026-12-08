package Datastructures.Theory;

import it.unimi.dsi.fastutil.ints.IntArrayList;

public interface TruthPropagator {
    int propagateTruth(int literal, IntArrayList trueLiterals);
}
