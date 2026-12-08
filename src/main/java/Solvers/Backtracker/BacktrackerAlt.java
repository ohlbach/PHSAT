package Solvers.Backtracker;

import Datastructures.*;
import Datastructures.Results.Unsatisfiable;
import Datastructures.Statistics.Statistic;
import InferenceSteps.InferenceStep;
import Management.Parameter;
import Management.Parameters;
import Management.ProblemSupervisor;
import Solvers.Solver;
import it.unimi.dsi.fastutil.ints.IntArrayList;

import java.util.ArrayList;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

import static Utilities.Utilities.addIfNotContained;
import static Utilities.Utilities.removeRange;

/** The Backtracker tries to solve a QSat problem in the style of the Davis-Putnam procedure
 *  by iteratively selecting true predicates and backtracking when a false clause has been found.
 * <br>
 * Several backtrackers can work in parallel. <br>
 * The clauses are kept in a clauseList which is shared by all active backtrackers.
 * Once a globally true literal has been derived all backtrackers are interrupted,
 * the clauseList derives all consequences, and the backtrackers resume their work with the changed clauses.
 * <br>
 * The sequence of literals to be selected during the search is determined at the beginning and then kept unchanged.
 * The initial sequence depends on two parameters: predicateArrangement and seed.
 * If seed %gt;= 0 then the sequence is random (the random number generator depends on the value of seed.)<br>
 * The other options are:<br>
 * - predicateArrangement == 1: just the sequence of natural numbers: 1,2,...<br>
 * - predicateArrangement == 2: just the inverse sequence of natural numbers: n,n-1,...<br>
 * - predicateArrangement == 3: predicates with more literal occurrence first<br>
 * - predicateArrangement == 4: predicates with less literal occurrence first.
 * <br>
 * A further parameter is firstSign (+1, or -1)<br>
 * It controls the sign of the selected predicates (positive or negative).
 * <br>
 * Each combination of the different parameters determines a particular strategy and therefore a particular backtracker.
 * Several of these combinations can work in parallel and exchange intermediate results (globally true predicates)
 * among themselves and with other solvers.
 * <br>
 * As soon as a new literal is selected and set locally to be true, further locally true literals may be derived,
 * which in turn may derive even more locally true literals. This propagation of true literals is done in parallel in
 * separate threads. These threads are taken from a thread pool. Each such thread waits for a propagation job to be
 * executed. The propagation jobs may even come from different currently active backtrackers.
 * <br>
 * The derivation of new locally true literals and locally false clause can be verified with a model-based algorithm.
 * Each derived globally true literal can be labelled with an InferenceStep which describes the derivation of this literal.
 * <br>
 * A backtracker, once generated can work at a sequence of problems, by calling the methods: initialize and solveProblem.
 * initialize is called in the ProblemSupervisor's thread, which also maintains the clauseList.
 * solveProblem is called in a separate thread.
 */
public class BacktrackerAlt extends Solver {

    private static int arrangementDefault = 1;
    private static int seedDefault = 1;
    private static int firstSignDefault = 1;

    /** Generates the parameters for the GUI.
     *
     * @return A Parameters instance with a specification of the parameters to be presented in the GUI.
     */
    public static Parameters makeParameter() {
        Parameters parameters = new Parameters("Backtracker");
        Parameter selected = new Parameter("Select", Parameter.DisplayType.Button,new ValueType.Booleans(),false,
                "Select the Backtracker");
        parameters.add(selected);
        ValueType boolType = new ValueType.Booleans(false);
        boolean arrangement = arrangementDefault == 1;
        parameters.add(new Parameter("Up-sequence", Parameter.DisplayType.Boolean,boolType, arrangement,
                "Predicates in ascending order (1,2,3,...)"));
        arrangement = arrangementDefault == 2;
        parameters.add(new Parameter("Down-sequence", Parameter.DisplayType.Boolean,boolType, arrangement,
                "Predicates in decending order (...3,2,1)"));
        arrangement = arrangementDefault == 3;
        parameters.add(new Parameter("More-first", Parameter.DisplayType.Boolean,boolType, arrangement,
                "Predicates: more predicates first"));
        arrangement = arrangementDefault == 4;
        parameters.add(new Parameter("Less-first", Parameter.DisplayType.Boolean,boolType, arrangement,
                "Predicates: less predicates first"));
        Parameter seed = new Parameter("Seed", Parameter.DisplayType.String,
                new ValueType.Integers(-1,true),seedDefault,
                "Seed for random number generator (integer >= -1)");
        parameters.add(seed);
        parameters.add(new Parameter("PositiveFirst", Parameter.DisplayType.Boolean,
                boolType,firstSignDefault==1,
                "Try positive predicates first"));
        parameters.add(new Parameter("NegativeFirst", Parameter.DisplayType.Boolean,
                boolType,firstSignDefault==-1,
                "Try negative predicates first"));
        parameters.setDescription("Backtracking search (kind of Davis-Putnam Procedure)");
        return parameters;
    }

    /**
     * Generates and adds new backtrackers based on the provided parameters.
     *
     * @param parameters The parameters containing the values necessary to create the problem generators.
     * @param backtrackers The list of backtrackers to add the newly created walkers to.
     */
    public static void makeSolvers(Parameters parameters,ArrayList<Solver> backtrackers) {
        int index = 0;
        int solverNumber = 0;
        boolean arrangement1 = (Boolean) parameters.parameters.get(++index).value;
        boolean arrangement2 = (Boolean) parameters.parameters.get(++index).value;
        boolean arrangement3 = (Boolean) parameters.parameters.get(++index).value;
        boolean arrangement4 = (Boolean) parameters.parameters.get(++index).value;
        IntArrayList seeds   = (IntArrayList)parameters.parameters.get(++index).value;

        boolean positiveFirst = (Boolean) parameters.parameters.get(++index).value;
        boolean negativeFirst = (Boolean) parameters.parameters.get(++index).value;

        if (arrangement1) {
            if(positiveFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 1, -1,1));
            if(negativeFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 1, -1,-1));}
        if (arrangement2) {
            if(positiveFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 2, -1,1));
            if(negativeFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 2, -1,-1));}
        if (arrangement3) {
            if(positiveFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 3, -1,1));
            if(negativeFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 3, -1,-1));}
        if (arrangement4) {
            if(positiveFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 4, -1,1));
            if(negativeFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 4, -1,-1));}
        for(int seed : seeds) {
            if(seed >= 0) {
                if(positiveFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 4, seed,1));
                if(negativeFirst) backtrackers.add(new BacktrackerAlt(++solverNumber, 4, seed,-1));}
        }}

    private enum ClauseState {
        GloballyFalse, // stop the solver
        AlreadyTrue,   // continue search
        Undetermined,  // continue search
        MadeTrue,      // new virtual thread started, continue search
        LocallyFalse
    }

    /**
     * Represents a dependency within a logical clause, capturing information
     * about its current state and associated literals.
     *
     * The StateDependency class is designed to encapsulate a clause's state
     * alongside the range of literals that can be flipped to modify the clause.
     * It provides an immutable representation of these details.
     *
     * Components:
     * - state: Represents the current state of the clause.
     * - clause: The clause associated with this dependency.
     * - firstFlippableLiteral: The index of the first literal in the clause that can be flipped.
     * - lastFlippableLiteral: The index of the last literal in the clause that can be flipped.
     */
    private record StateDependency(ClauseState state, Clause clause,
                                   int firstFlippableLiteral, int lastFlippableLiteral) {}

    /** The predicates are initially sorted as follows:<br>
     * - predicateArrangement == 1: just the sequence of natural numbers: 1,2,...<br>
     * - predicateArrangement == 2: just the inverse sequence of natural numbers: n,n-1,...<br>
     * - predicateArrangement == 3: predicates with fewer literal occurrences first<br>
     * - predicateArrangement == 4: predicates with more literal occurrences first.*/
    private final int predicateArrangement;

    /** if seek &gt;= 0 then the predicates to be selected are randomly sorted */
    private final int seed;

    /** +1: predicates are selected positively, -1: predicates are selected negatively.*/
    private int firstSign;

    /** the ClauseList which is generated by the Normalizer and shared between the different backtrackers */
    protected ClauseList clauseList;

    /** determines the sequence of predicates which are temporally set to true.*/
    PredicateSequence predicateSequence = null;

    /** maps each predicate to its position in the predicateSequence array- */
    protected int[] predicatePositions;

    /** The index of the current selected predicate in the predicateSequence array*/
    protected int selectedPredicatePosition;

    /** maps derived literals to the selected true literals which cause the derivation of the literal.
     * The element which is the last one in predicateSequence is the selected literal to which backtracking is necessary. */
    protected IntArrayList[] dependentSelections;

    /** contains the sequence of (0, selected literal) followed by the derived literals.*/
    protected IntArrayList currentlyTrueLiterals;

    /** maps a derived predicate to the clauses used to derive this predicate (if trackReasoning = true)*/
    protected ArrayList<Clause>[] usedClausesArray;

    /** keeps the local candidate model */
    protected TemporaryModel temporaryModel;

    /** keeps statistical information */
    public StatisticsBacktracker statistics;

    /** current recursions depth, for statistical purposes */
    private int recursionDepth;


    /** for monitoring the operations */
    public Consumer<String> monitor = null;

    /** counts the active propagator threads */
    protected volatile int propagatorThreadCounter = 0;

    protected volatile Clause falseClause = null;

    /** the first false clause found by one of the propagator threads (null if none has been found yet).
     *  Once it is set, all propagator threads stop their work. */
    protected final AtomicReference<StateDependency> falseClauseFound = new AtomicReference<>();


    /** constructs a new Backtracker.
     *
     * @param solverNumber  for enumerating the solvers.
     * @param predicateArrangement for initializing the sequence of predicates to be selected.<br>
     *   -  1: just the sequence of natural numbers: 1,2,...<br>
     *   -  2: just the inverse sequence of natural numbers: n,n-1,...<br>
     *   -  3: predicates with more literal occurrences first<br>
     *   -  4: predicates with less literal occurrences first.
     * @param seed if seed &gt;= 0 then the predicates are sorted randomly, and predicateArrangement is ignored.
     * @param firstSign: +1 selected predicates are always true, -1: selected predicates are always false.
     */
    public BacktrackerAlt(int solverNumber, int predicateArrangement, int seed, int firstSign) {
        super(solverNumber);
        solverId                  = "Backtracker_" + solverNumber;
        this.predicateArrangement = predicateArrangement;
        this.seed                 = seed;
        this.firstSign            = firstSign;
        myThread                  = Thread.currentThread();} // for testing purposes.


    /** initializes the datastructures for a new problem to be solved.
     * <br>
     * The initialize methods for the solvers are called sequentially, whereas the solveProblem methods are called in parallel.
     *
     * @param problemSupervisor the problemSupervisor for the solver.
     */
    public void initialize(ProblemSupervisor problemSupervisor) {
        super.initialize(problemSupervisor);
        clauseList = problemSupervisor.clauseList;
        clauseList.addSolver(this);
        globalModel = problemSupervisor.model;
        predicates = globalModel.predicates;
        temporaryModel = temporaryModel == null ? new TemporaryModel(predicates):
                temporaryModel.reuseModel(predicates);
        monitor = monitoring ? (message) -> super.monitor.println(solverId+"_" + solverNumber, message) : null;
        statistics = new StatisticsBacktracker(solverId);
        recursionDepth = -1;
        falseClause = null;
        if(trackReasoning) {
            if((usedClausesArray == null || usedClausesArray.length < predicates+1))
                usedClausesArray = new ArrayList[predicates+1];
            else {for(int i = 1; i <= predicates; ++i) {if(usedClausesArray[i] != null) usedClausesArray[i].clear();}}}}

    /**
     * Solves the QSat-problem by copying the normalized clauses and searching a model with a backtracking algorithm.
     * <br>
     * Predicates selected to be temporarily true cause parallel threads to perform truth-propagation.
     * A top-level selected predicate which derives a contradiction
     * causes its negation to become true, and this is used to simplify the clauses.
     * Since several solvers may processTasks in parallel, they may exchange true literals.
     * These are taken into account even during the recursive search.
     *
     * @return The result of solving the problem.

    @Override
    public Result solveProblem()  {
        long solverStartTime = System.nanoTime();
        myThread = Thread.currentThread();
        StateDependency stateDependency;
        int selectedPredicate = 0;
        int selectedLiteral = 0;
        int flippableLiteral = 0;
        predicateSequence = makePredicateSequence(predicateSequence, predicates);
        int sign = (predicateArrangement == 3) ? 1 : -1;
        predicateSequence.initializePredicateSequence(predicates, predicateArrangement,seed,
                Comparator.comparingInt(predicate ->
                        sign * (clauseList.literalIndex.size(predicate) + clauseList.literalIndex.size(-(int)predicate))));
        System.out.println("Predicate Sequence " + predicateSequence.toString(symboltable));
        transferGlobalModel(); // global truth values are copied to the temporaryModel
        selectedPredicatePosition = findNextPredicateIndex(0,true);
        if(selectedPredicatePosition == 0) return new Satisfiable(problemId,solverId,globalModel);

        try{
            while(!myThread.isInterrupted()){ // stopped by throw Satisfiable/Unsatisfiable or Aborted
                if(clauseList.isEmpty() || selectedPredicatePosition == 0) {
                    globalModel.exchangeModel(temporaryModel.truthValues);
                    return new Satisfiable(problemId,solverId, globalModel);}
                selectedPredicate = predicateSequence.getPredicate(selectedPredicatePosition);
                byte status = globalModel.status(selectedPredicate);
                if(status == 0) {
                    selectedLiteral = firstSign * selectedPredicate;
                    flippableLiteral = selectedLiteral;}
                else {selectedLiteral = status*selectedPredicate; // not all globally true literals may yet have been
                      flippableLiteral = 0;}                      // processes in this solver.
                ++statistics.selectedLiterals;
                if(monitoring) monitor.accept("Selected literal " + Symboltable.toString(selectedLiteral,symboltable));

                // first try
                temporaryModel.makeTemporarilyTrue(selectedLiteral,flippableLiteral,flippableLiteral);
                stateDependency = propagate(selectedLiteral); // waits until the first false clause is derived, or there is none.
                if(stateDependency == null) { // no contradiction found. Try next selectedPredicatePosition
                    selectedPredicatePosition = findNextPredicateIndex(selectedPredicatePosition+1,false);
                    continue;}

                switch(stateDependency.state) {
                    case GloballyFalse: return new Result(problemId,solverId,"unsatisfiable",solverStartTime);
                    case LocallyFalse: //try negated literal
                        temporaryModel.backtrackTo(selectedLiteral);
                        temporaryModel.makeTemporarilyTrue(-selectedLiteral,0);
                        stateDependency = propagate(-selectedLiteral); // waits until the first false clause is derived, or there is none.
                        if(stateDependency == null) { // no contradiction found.
                            selectedPredicatePosition = findNextPredicateIndex(selectedPredicatePosition+1);
                            continue;}

                        flippableLiteral = stateDependency.lastFlippableLiteral;
                        if(flippableLiteral == selectedLiteral) {
                           selectedLiteral = -selectedLiteral;
                            flippableLiteral = 0;
                            continue;}
                        if(flippableLiteral == 0) {
                            globalModel.add(myThread,selectedLiteral,null);
                            continue;} }
                        selectedPredicatePosition = backtrackTo(stateDependency.lastFlippableLiteral);

            statistics.elapsedTime = System.nanoTime() - solverStartTime;
            System.out.println("SOLUTION FOUND");
            System.out.println(statistics.toString());}}
                catch (InterruptedException e) {}

        return null;
    }
     */
    /** transfers the truth values of the global model to the temporary model.
     */
    void transferGlobalModel() {
        synchronized (globalModel) {
            for(int literal : globalModel.model) {
                temporaryModel.makeTemporarilyTrue(literal,0,0);}}}


    /** finds from the given predicateIndex this one or the next index of the predicate without a global and local truth value
     * and with clauses containing such a predicate.
     *
     * @param predicateIndex the index of a predicate in predicateSequence.
     * @param  considerGlobalModel if false, then the global truth value is ignored.
     * @return 0 or the next index of the predicate without a global and local truth value and with clauses containing this predicate
     */
    int findNextPredicateIndex(int predicateIndex, boolean considerGlobalModel )  {
        for(; predicateIndex <= predicates; ++predicateIndex) {
            int predicate = predicateSequence.getPredicate(predicateIndex);
            if (clauseList.isBothEmpty(predicate)) continue;
            if(considerGlobalModel && globalModel.status(predicate) != 0) continue;
            if(temporaryModel.status(predicate) == 0) return predicateIndex;}
        return 0;}




    /** propagates the truth of the trueLiteral locally, possibly using parallel virtual threads.
     * <br>
     * The method returns when all propagator threads have finished,
     * or when one of them has found a false clause (the others then stop as soon as possible).
     *
     * @param trueLiteral a locally true literal
     * @return the StateDependency of the first false clause found, or null if there is none.
     * @throws InterruptedException if the thread has been interrupted.

    protected StateDependency propagate(int trueLiteral) throws InterruptedException {
        falseClauseFound.set(null);
        propagateLocally(trueLiteral);
        return falseClauseFound.get();}
     */
    /** propagates the truth of the trueLiteral locally. Called by the main thread and by the Propagator threads.
     * <br>
     * Each call opens its own StructuredTaskScope (since Java 25 only the owner thread of a scope may fork into it).
     * Derived true literals are propagated by new virtual threads forked into this scope.<br>
     * The first false clause is stored in falseClauseFound. This causes all propagator threads to stop.<br>
     * The method returns only after all threads forked by it (directly or indirectly) have finished.
     *
     * @param trueLiteral a locally true trueLiteral
     * @throws InterruptedException if the thread has been interrupted.

    protected void propagateLocally(int trueLiteral) throws InterruptedException {
        System.out.println("Propagate Locally " + trueLiteral + " in " + Thread.currentThread().getName());
        try(var propagatorThreads = StructuredTaskScope.open(StructuredTaskScope.Joiner.<Void>awaitAllSuccessfulOrThrow())) {
            search:
            for(int sign = 1; sign >= -1; sign -= 2) {
                Literal literalObject = clauseList.literalIndex.getFirstLiteral(sign*trueLiteral);
                while(literalObject != null && falseClauseFound.get() == null &&
                        !myThread.isInterrupted() && !Thread.currentThread().isInterrupted()) {
                    Clause clause = literalObject.clause;
                    if((clause.quantifier != Quantifier.OR) || sign == -1) { // true trueLiteral in an OR: ignore clause
                        StateDependency stateDependency = analyseClause(clause, propagatorThreads);
                        switch(stateDependency.state) {
                            case GloballyFalse:
                            case LocallyFalse:
                                falseClauseFound.compareAndSet(null,stateDependency); // stops all propagatorThreads
                                break search;}}
                    literalObject = (Literal)literalObject.nextItem;}}
            propagatorThreads.join();}} // waits until all forked propagator threads are finished.
     */
    /** forks a new virtual thread which propagates the truth of the literal.
     *
     * @param propagatorThreads the scope of the current thread
     * @param trueLiteral a newly derived true literal.

    private void forkPropagator(StructuredTaskScope<Void,Void> propagatorThreads, int trueLiteral) {
        propagatorThreads.fork(() -> {propagateLocally(trueLiteral); return null;});}
     */

    /** Analyzes a clause given the current local model (the global model is ignored).
     * <p>
     * The following cases are possible:<br>
     * - the clause is already true: return AlreadyTrue; <br>
     * - the clause is globally false: return GloballyFalse; <br>
     * - the clause is locally false: return the BacktrackTo with the last flippable literal; <br>
     * - making an unsigned literal true causes the clause to become false: make the literal false;<br>
     * - making an unsigned literal false causes the clause to become false: make the literal true.
     *
     * If the global model contradicts the temporary model then BacktrackTo is returned.<br>
     * If the global model has a non-zero value, and the temporary model is 0, then the global value is transferred to the temporary model.
     * The global model may change while the clause is being analyzed.
     * The temporary model, however, will always have the state which is used while it is being analyzed.
     * This is important for the verification of the inference against the temporary model.
     *
     * @param clause The clause to be analyzed.
     * @param propagatorThreads the scope into which propagator threads for derived literals are forked.
     * @return (ClauseState, clause, flippableLiteral)

    protected StateDependency analyseClause(Clause clause, StructuredTaskScope<Void,Void> propagatorThreads) {
        // Since disjunctions are frequent,
        // and only one passage through the literals is sufficient,
        // it is worth treating this case separately.
        int lastFlippableLiteral = 0;
        int firstFlippableLiteral = 0;
        boolean globallyDerivable = true; // if true then unit-resolution yields a globally true literal.
        if(clause.quantifier == Quantifier.OR) {
            Literal unsignedLiteral = null;
            for(Literal literalObject : clause.literals) { // try to find a single unsigned literal.
                int literal = literalObject.literal;
                int localStatus = temporaryModel.status(literal);
                switch(globalModel.status(literal)) {
                    case +1:
                        switch(localStatus) {
                            case +1: return new StateDependency(ClauseState.AlreadyTrue,clause,literal,0);
                            case  0: temporaryModel.makeTemporarilyTrue(literal,0,0);
                                     return new StateDependency(ClauseState.AlreadyTrue,clause,literal,0);
                            case -1:
                                lastFlippableLiteral = temporaryModel.lastFlippableLiteral(literal);
                                return lastFlippableLiteral == 0 ?
                                        new StateDependency(ClauseState.GloballyFalse,clause,literal,0):
                                        new StateDependency(ClauseState.LocallyFalse,clause, firstFlippableLiteral,lastFlippableLiteral);}
                        break;
                    case 0:
                        switch(localStatus) {
                            case +1: return new StateDependency(ClauseState.AlreadyTrue,clause,literal,0);
                            case  0: if(unsignedLiteral != null) // at least two undetermined literals
                                        return new StateDependency(ClauseState.Undetermined,clause,0,0);
                                    else unsignedLiteral = literalObject; break;
                            case -1: lastFlippableLiteral = temporaryModel.max(lastFlippableLiteral, temporaryModel.lastFlippableLiteral(literal));
                                firstFlippableLiteral = temporaryModel.min(firstFlippableLiteral, temporaryModel.firstFlippableLiteral(literal));

                                globallyDerivable = false;}
                        break;
                    case -1:
                        switch(localStatus) {
                            case +1:
                                lastFlippableLiteral = temporaryModel.lastFlippableLiteral(literal);
                                return lastFlippableLiteral == 0 ?
                                    new StateDependency(ClauseState.GloballyFalse,clause,literal,0):
                                    new StateDependency(ClauseState.LocallyFalse,clause,firstFlippableLiteral, lastFlippableLiteral);
                            case 0: temporaryModel.makeTemporarilyTrue(-literal,0,0); break;}}}

                if(unsignedLiteral == null) { // false clause
                    if(lastFlippableLiteral == 0) return new StateDependency(ClauseState.GloballyFalse,clause,0,0);
                    if(verify) verifyFalseClause(clause,true);
                    return new StateDependency(ClauseState.LocallyFalse,clause,firstFlippableLiteral, lastFlippableLiteral);}
                                         // all literals are false. backtrackTo
                int unsLiteral = unsignedLiteral.literal;
                if(globallyDerivable){
                    lastFlippableLiteral = 0;
                    try{globalModel.add(myThread,unsLiteral,null);}
                    catch(Unsatisfiable e) {return new StateDependency(ClauseState.GloballyFalse,clause,0,0);}}
                temporaryModel.makeTemporarilyTrue(unsLiteral,firstFlippableLiteral, lastFlippableLiteral); // unit propagation
                forkPropagator(propagatorThreads,unsLiteral); // propagate the newly derived literal
                return new StateDependency(ClauseState.MadeTrue, clause,unsLiteral,0);}

            // all other clause types.

            int trueLiterals = 0;
            int unsignedLiterals = 0;  // 2bdone:  globally true.
            for(Literal literalObject : clause.literals) {
                int literal = literalObject.literal;
                int multiplicity = literalObject.multiplicity;
                int localStatus = temporaryModel.status(literal);
                switch(globalModel.status(literal)) {
                    case +1: trueLiterals += multiplicity;
                        switch(localStatus) {
                            case  0: temporaryModel.makeTemporarilyTrue(literal,0); break;
                            case -1:
                                lastFlippableLiteral = temporaryModel.max(lastFlippableLiteral, temporaryModel.lastFlippableLiteral(literal));
                                return lastFlippableLiteral == 0 ?
                                    new StateDependency(ClauseState.GloballyFalse,clause,literal):
                                    new StateDependency(ClauseState.LocallyFalse,clause,lastFlippableLiteral);}
                        break;
                    case 0:
                        switch(localStatus) {
                            case +1: trueLiterals     += literalObject.multiplicity; break;
                            case  0: unsignedLiterals += literalObject.multiplicity;}
                        break;
                    case -1:
                        switch(localStatus) {
                            case +1:
                                lastFlippableLiteral = temporaryModel.max(lastFlippableLiteral, temporaryModel.lastFlippableLiteral(literal));
                                return lastFlippableLiteral == 0 ?
                                    new StateDependency(ClauseState.GloballyFalse,clause,literal):
                                    new StateDependency(ClauseState.LocallyFalse,clause,lastFlippableLiteral);
                        case 0: temporaryModel.makeTemporarilyTrue(-literal,0); break;}}}

            int max = clause.max; int min = clause.min;

            // too many or not enough globally true literals. Clause is false
            if(trueLiterals > max || trueLiterals + unsignedLiterals < min)
                return lastFlippableLiteral == 0 ?
                    new StateDependency(ClauseState.GloballyFalse,clause,0):
                    new StateDependency(ClauseState.LocallyFalse,clause,lastFlippableLiteral);


            if(trueLiterals >= min) { // clause is already true.
                if(clause.expandedSize > max) {              // more true literals might be dangerous
                    for(Literal literalObject : clause.literals) {
                        if(globalModel.status(literalObject.literal) == 0 &&
                                temporaryModel.status(literalObject.literal) == 0 &&
                                trueLiterals + literalObject.multiplicity > max){    // making it true causes too many true literals
                            int falseLiteral = -literalObject.literal; // literal must be false
                            temporaryModel.makeTemporarilyTrue(falseLiteral,findFlippableLiteral(clause)); // unit propagation
                            forkPropagator(propagatorThreads,falseLiteral);}} // propagate the newly derived literal
                    return new StateDependency(ClauseState.Undetermined,clause,0);}
                else return new StateDependency(ClauseState.AlreadyTrue,clause,0);}

            if(min <= 1) return new StateDependency(ClauseState.Undetermined,clause,0);
            // The clause is not yet true because there are not enough true literals.
            // We check if a making a particular literal true is necessary to make the clause true.
            // Example: &gt;= 4 p,q^3,r,s. If true(p)  then q must be true because true(r,s) is not enough to get enough true literals.
            int candidates = 0;
            Literal candidateLiteral = null;
            for(Literal literalObject : clause.literals) {
                int literal = literalObject.literal;
                if(temporaryModel.status(literal) == 0 &&
                        globalModel.status(literal) == 0 &&
                        trueLiterals + (unsignedLiterals - literalObject.multiplicity) < min) {
                    int trueLiteral = literalObject.literal; // literal must be false
                    temporaryModel.makeTemporarilyTrue(trueLiteral,findFlippableLiteral(clause)); // unit propagation
                    forkPropagator(propagatorThreads,trueLiteral);}} // propagate the newly derived literal
            return new StateDependency(ClauseState.Undetermined,clause,0);}

    int findFlippableLiteral(Clause clause) {
        int flippableLiteral = 0;
        for(Literal literalObject : clause.literals) {
            int literal = literalObject.literal;
            if(temporaryModel.status(literal) != 0) {
                flippableLiteral = temporaryModel.max(flippableLiteral,temporaryModel.lastFlippableLiteral(literal));}}
        return flippableLiteral;}
     */
    /** performs a model-based check for the derivation of a true literal from a clause in the local model.
     *
     * @param clause a clause
     * @param literal a derived true literal.
     * @param stop if true then the system stops when the verification failed.
     * @return true if the verification succeeded.

    protected boolean verifyTrueLiteral(Clause clause, int literal, boolean stop) {
        IntArrayList predicates = clause.predicates();
        int literalPosition = predicates.indexOf(Math.abs(literal));
        int nModels = 1 << predicates.size();
        int trueCases = 0;
        for (int model = 0; model < nModels; ++model) {
            if(compatibleLocally(model,predicates) &&
                    ((literal > 0) ? (model & (1 << literalPosition)) != 0 :
                            (model & (1 << literalPosition)) == 0) &&
                    clause.isTrue(model,predicates)){++trueCases;}}
        if(trueCases != 1) {
            if(stop) {
                System.out.println("verifyTrueLiteral failed: " + clause.toString(symboltable,0) +
                        " derived literal: " + Symboltable.toString(literal,symboltable) +
                        "\nLocal Model: " + toStringLocalModel());
                System.out.println("Stack " + currentlyTrueLiterals);
                new Exception().printStackTrace();
                System.exit(1);}
            return false;}
        return true;}
     */
    /** verifies the derivation of a false clause in the local model.
     *
     * @param clause a locally false clause
     * @param stop if true then the system stops when the verification failed
     * @return true if the verification succeeded.

    protected boolean verifyFalseClause(Clause clause, boolean stop) {
        IntArrayList predicates = clause.predicates();
        int nModels = 1 << predicates.size();
        for (int bitmodel = 0; bitmodel < nModels; ++bitmodel) {
            if(compatibleLocally(bitmodel,predicates) && clause.isTrue(bitmodel,predicates)){
                if(stop) {
                    System.out.println("verifyFalseClause failed: " + clause.toString(symboltable,0) +
                            "   \nLocal Model: " + toStringLocalModel() + "\n"+
                            "Falsifying Model: " +Clause.modelString(bitmodel,predicates,null) + "\n" +
                            "Stack " + currentlyTrueLiterals);
                    new Exception().printStackTrace();
                    System.exit(1);}
                return false;}}
        return true;}
     */



    /** either clears an existing dependencies list for the given predicate, or creates a new empty list.
     *
     * @param predicate a predicate
     * @return the old cleared or new dependency list.
     */
    private IntArrayList clearDependencies(int predicate) {
        IntArrayList joinedDependencies = dependentSelections[predicate];
        if(joinedDependencies == null) {
            joinedDependencies = new IntArrayList();
            dependentSelections[predicate] = joinedDependencies;}
        else joinedDependencies.clear();
        return joinedDependencies;}

    /** either clears an existing usedClauses array  for the given predicate, or creates a new empty list.
     *
     * @param predicate a predicate
     * @return the old cleared or new usedClauses list.
     */
    private ArrayList<Clause> clearUsedClauses(int predicate) {
        synchronized (usedClausesArray) {
            ArrayList<Clause> usedClauses = usedClausesArray[predicate];
            if (usedClauses == null) {
                usedClauses = new ArrayList<>();
                usedClausesArray[predicate] = usedClauses;}
            else usedClauses.clear();
            return usedClauses;}}

    /**Joins the dependencies and the usedClauses (if trackReasoning == true) of a given clause.
     * <br>
     * truePredicate is either a newly derived predicate from the given clause,
     * or a selected predicate which caused the clause to be locally false.
     * <br>
     * The dependencies are put into dependentSelections[truePredicate] and
     * the usedClauses are put into usedClauses[truePredicate]<br>
     * Predicates which are globally true/false are ignored.<br>
     *
     * @param clause The clause whose dependencies will be joined.
     * @param truePredicate the predicate which is to be made locally true
     * @return The IntArrayList containing the joined dependencies (maybe empty)

    protected IntArrayList joinDependencies(Clause clause, int truePredicate) {
        IntArrayList joinedDependencies = clearDependencies(truePredicate);
        ArrayList<Clause> usedClauses = null;
        if(trackReasoning) {usedClauses = clearUsedClauses(truePredicate); usedClauses.add(clause);}
        for(Literal literalObject : clause.literals) {
            int predicate = Math.abs(literalObject.literal);
            if(predicate != truePredicate){
                IntArrayList depSel = dependentSelections[predicate];
                if(depSel != null) {
                    for(int pred : depSel) {
                        if(this.globalModel.status(pred) == 0 && localStatus(pred) != 0 && !joinedDependencies.contains(pred)){
                            joinedDependencies.add(pred);}}}
                if(trackReasoning) {
                    synchronized (usedClausesArray){
                        ArrayList<Clause> usedCl = usedClausesArray[predicate];
                        if(usedCl != null) addIfNotContained(usedClauses,usedCl);}}}}
        return joinedDependencies;}
     */
    /** joins all the clauses used to derive the falseClause and puts them into usedClauseArray[predicate]
     *
     * @param falseClause a locally false clause
     * @param predicate the selected predicate which is to be negated in backtracking.
     */
    protected void joinUsedClauses(Clause falseClause, int predicate) {
        synchronized (usedClausesArray) {
            ArrayList<Clause> usedClauses = usedClausesArray[predicate];
            if(usedClauses == null) {usedClauses = new ArrayList<>(); usedClausesArray[predicate] = usedClauses;}
            else usedClauses.clear();
            usedClauses.add(falseClause);
            for(Literal literalObject : falseClause.literals) {
                addIfNotContained(usedClauses,usedClausesArray[Math.abs(literalObject.literal)]);}}}

    /** The selected predicate which has the last position in predicatePositions.
     * <br>
     * Literals with a global truth value are ignored.
     *
     * @param dependencies The list of selected predicates which caused the derivation of a true literal or an empty clause.
     * @return The selected predicate which has the last position in predicatePositions.
     */
    protected int getLastSelectedPredicate(IntArrayList dependencies) {
        if(dependencies == null) return 0;
        int lastPredicate = 0;
        int lastPosition  = 0;
        for(int i = 0; i < dependencies.size(); ++i) {
            int predicate = dependencies.getInt(i);
            if(this.globalModel.status(predicate) != 0) continue;
            if(lastPredicate == 0 || predicatePositions[predicate] > lastPosition) {
                lastPredicate = predicate;
                lastPosition = predicatePositions[lastPredicate];}}
        return lastPredicate;}



    /** backtracks to the given predicate
     * <br>
     * The local model after lastSelectedPredicate is cleared,
     * currentlyTrueLiterals gets shrunk to the position of the lastSelectedPredicate
     *
     * @param lastSelectedPredicate to where backtrackTo

    protected synchronized int backtrackTo(int lastSelectedPredicate)  {
        ++statistics.backtrackings;
        int backjumps = 0;
        for(int i = currentlyTrueLiterals.size()-1; i >= 0; --i) {
            int predicate = Math.abs(currentlyTrueLiterals.getInt(i));
            if(predicate == 0) {++backjumps; --recursionDepth; continue;}
            temporaryModel[predicate] = 0;
            if(predicate == lastSelectedPredicate) {
                currentlyTrueLiterals.size(i-1);
                if(backjumps > 1) ++statistics.backtrackings;
                return;}}}
     */
    // incorporation of global changes

    /** incorporates new globally true literals.
     * <br>
     * Selected and derived literals which have a new global truth value are removed from
     * the search. selectedPredicatePosition is might be changed.
     * If a locally derived literal is globally false then the last selected literal which
     * implies this derived literal is made false as well.
     *
     * @throws Unsatisfiable if the model discovered a contradiction.

    protected void incorporateGlobalChanges() throws Unsatisfiable {
        ++statistics.incoporations;
        boolean selected = false;
        for(int i = 0; i < currentlyTrueLiterals.size(); ++i) {
            int literal = currentlyTrueLiterals.getInt(i);
            if(literal == 0) {selected = true; continue;}
            if(selected) {
                selected = false;
                switch(this.globalModel.status(literal)) {
                    case 0:  continue;
                    case 1:  removeSelectedTrueLiteral(i); i -= 2; continue;
                    case -1: removeSelectedFalseLiteral(i); return;}}
            else {
                switch(this.globalModel.status(literal)) {
                    case 0:  continue;
                    case 1:  removeDerivedTrueLiteral(i--); continue;
                    case -1: removeDerivedFalseLiteral(i); return;}}}}
     */
    /** removes a selected literal, which is globally true, from the search.
     * <br>
     * The selected literal is removed from currentlyTrueLiterals and all further literals are shifted backwards by 2 positions.<br>
     * The selected literal is removed from all dependencies of the derived literals after position.
     * <br>
     * Example: currentlyTrueLiterals = 0,p,p1,...,pn, 0,q,q1,,,  and q ist true then<br>
     * currentlyTrueLiterals = 0,p,p1,...,pn,q1,,,  and the qi don't depend on q anymore.
     * <br>
     * The selectedPredicatePosition remains as it is.
     * <br>
     * If the true literal is the first selected literal then all literals which are derived from this literal are made true
     * (might not be necessary because clauseList should have done this already).
     * <br>
     * The incorporation loop over currentlyTrueLiterals must continue.
     *
     * @param position the position of a selected literal in currentlyTrueLiterals.
     * @throws Unsatisfiable if the model discovers a contradiction.
     */
    private void removeSelectedTrueLiteral(int position) throws Unsatisfiable {
        int selectedLiteral = currentlyTrueLiterals.getInt(position);

        if(position == 1) {
            for(int j = 2; j < currentlyTrueLiterals.size(); ++j) {
                int literal = currentlyTrueLiterals.getInt(j);
                if(literal == 0) {removeRange(currentlyTrueLiterals,0,j); break;}
                if(this.globalModel.status(literal) == 0) incGlobChAddTrueLiteral(selectedLiteral,literal);} // might not be necessary

            for(int j = 2; j < currentlyTrueLiterals.size(); ++j) {
                int literal = currentlyTrueLiterals.getInt(j);
                if(literal != 0) {
                    IntArrayList dependencies = dependentSelections[Math.abs(literal)];
                    if(dependencies != null) dependencies.rem(selectedLiteral);}}
            return;}

        for(int j = position+1; j < currentlyTrueLiterals.size(); ++j) {
            int literal = currentlyTrueLiterals.getInt(j);
            if(literal == 0) continue;
            IntArrayList dependencies = dependentSelections[Math.abs(literal)];
            if(dependencies != null) dependencies.rem(selectedLiteral);}
        removeRange(currentlyTrueLiterals,position-1,2);} // remove 0,selectedLiteral

    /** makes the literal globally true, while adding the corresponding inference step, and prints to the monitor
     * <br>
     * This is called when the toplevel selected literal is actually globally true.
     * The all derived literals are also made true.
     *
     * @param selectedLiteral a selected true literal
     * @param literal         a locally derived literal
     * @throws Unsatisfiable  if the model discovers a contradiction.
     */
    private void incGlobChAddTrueLiteral(int selectedLiteral, int literal) throws Unsatisfiable {
        if(monitoring)
            monitor.accept("incorprateGlobalChanges: globally true selected literal " +
                    Symboltable.toString(selectedLiteral,symboltable) + " causes locally derived literal " +
                    Symboltable.toString(literal,symboltable) + " to become globally true");
        InferenceStep step = trackReasoning ?
                new InfIndirectInference(selectedLiteral, this.globalModel.getInferenceStep(selectedLiteral),
                        literal, usedClausesArray[Math.abs(literal)],"Backtracker") : null;
        this.globalModel.add(myThread,literal,step);}

    /** removes a selected literal, which is globally false, from the search.
     * <br>
     * Example: currentlyTrueLiterals = 0,p,p1,...,pn, 0,q,q1,,,  and q ist false then<br>
     * currentlyTrueLiterals = 0,p,p1,...,pn, and the local model of all remaining literals is zeroed.
     * <br>
     * The selectedPredicatePosition is set to the predicatePosition of the last selected predicate which has no global truth value.
     * Therefor the new selected predicate can be chosen after this predicate.
     * <br>
     * If the false literal was the very first selected literal, then currentlyTrueLiterals is emptied and
     * selectedPredicatePosition is set to the predicatePosition of the false literal.<br>
     * In the other case the selectedPredicatePosition is set to the predicatePosition of the last selected predicate
     * without a global truth value.
     * <br>
     * The incorporation loop over currentlyTrueLiterals stops here.
     *
     * @param position the position of a selected literal in currentlyTrueLiterals.

    private void removeSelectedFalseLiteral(int position) {
        int selectedLiteral = currentlyTrueLiterals.getInt(position);
        for(int j = position+1; j < currentlyTrueLiterals.size(); ++j) { // the local truth value all literals after position are zeroed
            int literal = currentlyTrueLiterals.getInt(j);
            if(literal != 0) temporaryModel[Math.abs(literal)] = 0;}

        currentlyTrueLiterals.size(position-1); // remove all items from this position on.

        if(currentlyTrueLiterals.isEmpty()) {
            selectedPredicatePosition = predicatePositions[Math.abs(selectedLiteral)];
            return;}
        for(int j = currentlyTrueLiterals.size()-1; j >= 0; --j) { // find the previously selected literal without global truth value.
            int literal = currentlyTrueLiterals.getInt(j);
            if(literal == 0) { // the next one is a selected literal
                selectedPredicatePosition = predicatePositions[Math.abs(currentlyTrueLiterals.getInt(j+1))];
                return;}}}
     */
    /** removes a derived literal, which is globally true, from the search.
     * <br>
     * The derived literal is removed from currentlyTrueLiterals and all further literals are shifted backwards by 1 position.<br>
     * The derived literal's dependencies is cleared.
     *
     * @param position the position of a derived literal in currentlyTrueLiterals.
     */
    private void removeDerivedTrueLiteral(int position) {
        int derivedLiteral = currentlyTrueLiterals.getInt(position);
        int predicate = Math.abs(derivedLiteral);
        if(trackReasoning) clearUsedClauses(predicate);
        clearDependencies(predicate);
        removeRange(currentlyTrueLiterals,position,1);}


    /** removes a derived literal, which is globally false, from the search.
     * <br>
     * The last selected literal which implies the derived literal is determined.
     * If this is the top-level selected literal then
     * the negation of this literal is added to the global model,
     * Consequences of this new true literal are not yet determined.
     * In the other cases the last selected literal is negated and backtracking performed.
     *
     * @param position the position of a derived literal in currentlyTrueLiterals.
     * @throws Unsatisfiable if the model discovers a contradiction.

    private void removeDerivedFalseLiteral(int position) throws Unsatisfiable {
        int derivedLiteral = currentlyTrueLiterals.getInt(position);
        IntArrayList dependencies = dependentSelections[Math.abs(derivedLiteral)];
        int lastSelectedPredicate = getLastSelectedPredicate(dependencies);
        selectedPredicatePosition = predicatePositions[lastSelectedPredicate];
        dependencies.clear();
        int newTrueLiteral = -firstSign*lastSelectedPredicate;
        if(trackReasoning) clearUsedClauses(Math.abs(newTrueLiteral));
        if(currentlyTrueLiterals.indexOf(lastSelectedPredicate) == 1) {
            if(monitoring) {
                monitor.accept("incorparateGlobalChanges: derived literal " + Symboltable.toString(derivedLiteral,symboltable) +
                        " which is globally false causes new false selected literal: " + Symboltable.toString(-newTrueLiteral,symboltable));}
            InferenceStep step = trackReasoning ?
                    new InfIndirectInference(-derivedLiteral, this.globalModel.getInferenceStep(-derivedLiteral),
                            newTrueLiteral, usedClausesArray[Math.abs(derivedLiteral)],"Backtracker") : null;
            currentlyTrueLiterals.clear();
            this.globalModel.add(myThread,newTrueLiteral,step);}
        else {
            backtrackTo(lastSelectedPredicate);
            makeLocallyTrue(newTrueLiteral);}}

     */




    /** sets the local truth status value of the literal.
     * <br>
     * The literal is assumed to be locally true.<br>
     * Although the method is synchronized, two different threads can set contradictory values.
     *
     * @param literal  a derived true literal.
     * @return false if a contradiction is found, otherwise true;

    protected boolean makeLocallyTrue(int literal) {
        synchronized (temporaryModel) {
            if(localStatus(literal) == 1) return true;
            boolean result = true;
            if(literal > 0) {
                if(temporaryModel[literal] == -1) result = false;
                else temporaryModel[literal] = 1;}
            else {if(temporaryModel[-literal] == 1) result = false;
            else temporaryModel[-literal] = -1;}
            System.out.println("MLT1 " + literal + "  " + result);
            System.out.println("MLT2 " + toStringLocalModel());
            return result;}}

     */
    /**
     * Retrieves the status value of a literal in the local model.
     *
     * @param literal The literal to check.
     * @return The truth value of the literal in the local model.

    protected byte localStatus(int literal) {
        synchronized (temporaryModel) {
            return literal > 0 ? temporaryModel[literal] : (byte)-temporaryModel[-literal]; }}

     */
    /** Converts LocalModel to String representation.
     *
     * @return The String representation of LocalModel.

    public String toStringLocalModel() {
        StringBuilder st = new StringBuilder();
        int counter = 0;
        for (int predicate = 1; predicate <= predicates; ++predicate) {
            int sign = temporaryModel[predicate];
            if(sign != 0) {
                st.append(sign*predicate).append(",");
                ++counter;
                if(counter % 50 == 0) st.append("\n");}}
        if(counter == 0) return "";
        String str = st.toString();
        return str.substring(0,str.length()-1);}
     */

    /** Retrieves the statistics for the current object.
     *
     * @return the statistics.
     */
    @Override
    public Statistic getStatistics() {
        return statistics;}

    /** Returns a string representation of the current state of the backtracker.
     *<br>
     * The returned string includes information about the Backtracker object's solver ID,
     * predicate sequence, predicate positions, clauses, recursion level, globally true predicates,
     * selected predicates, and derived predicates.
     *
     * @return a string representation of the Backtracker object

    public String toString() {
        StringBuilder st = new StringBuilder();
        st.append("Backtracker_").append(solverId);
        st.append("\nPredicate Sequence\n   ").append(Arrays.toString(predicateSequence));
        st.append("\nPredicate Positions\n   ").append(Arrays.toString(predicatePositions));
        st.append("\nClauses:\n").append(clauseList.toString("clauses",symboltable));
        st.append("\nGlobal Model: ").append(this.globalModel.toString(symboltable));
        st.append("\nLocal Model:  ").append(toStringLocalModel()).append("\n");

        if(!currentlyTrueLiterals.isEmpty()) {
            st.append("Selected and Derived Literals:\n");
            boolean selected = false;
            for(int i = 0; i < currentlyTrueLiterals.size(); ++i) {
                int literal = currentlyTrueLiterals.getInt(i);
                if(literal == 0) {selected = true; continue;}
                if(selected) {st.append("S:"); selected = false;}
                st.append(Symboltable.toString(literal,symboltable)).append(",");}}
        return st.toString();}
     */
    /**
     * Converts the dependencies of a given clause into a string representation.
     *
     * @param clause the clause whose dependencies are to be converted
     * @return a string representation of the dependencies of the given clause
     */
    public String toStringDependencies(Clause clause) {
        StringBuilder sb = new StringBuilder();
        for(Literal literalObject : clause.literals) {
            int literal = literalObject.literal;
            IntArrayList dependencies = dependentSelections[Math.abs(literal)];
            sb.append("L: ").append(literal).append(": ").append(dependencies).append(", ");}
        return sb.toString();}
}
