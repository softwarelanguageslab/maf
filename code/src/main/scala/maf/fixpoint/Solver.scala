package maf.fixpoint

import java.util.concurrent.atomic.AtomicInteger

import maf.analysis.Analysis
import maf.util.Timeout

case class Metric(name: String, result: Double)

/**
 * A solver of the analysis `analysis` for a program, which computes its solution with a fixpoint algorithm (see `FixpointAlgorithm.solver`). It keeps
 * the global analysis state, and the state of the fixpoint algorithm. The solvers of an analysis `anl` are the `Solver[anl.type]`s.
 *
 * Its solution consists of the components that are still spawned (see `components`), and of the values of the dependencies that they write (see
 * `dependencies`). The values that components that are no longer spawned wrote into these dependencies remain, as values are only joined: the
 * solution is therefore the same for every fixpoint algorithm, provided that the components that are spawned instead write values that subsume these.
 *
 * (It is not a member of `Analysis`, so that a fixpoint algorithm can implement it with a class, and so that analyses do not depend on solvers.)
 */
trait Solver[A <: Analysis[?]]:

    /** The analysis that this solver solves. */
    val analysis: A

    /**
     * Solves the analysis until it reaches the least fixpoint or the given timeout, whichever comes first. Another call resumes where this one stopped.
     * Extra care should be taken when a timeout is given, as the values of the dependencies are not guaranteed to be sound if the timeout is reached:
     * check afterwards whether the solver finished (see `finished`).
     */
    def solve(timeout: Timeout.T = Timeout.none): Unit

    /** Returns whether the solver has finished, i.e., whether the values of the dependencies are the least fixpoint. */
    def finished: Boolean

    /** Returns the current value of `dep` (e.g., to inspect the results of the analysis). */
    def value(dep: analysis.Dependency): dep.Value

    /**
     * Returns the components that are still spawned: the initial component, and (transitively) the ones that the latest analyses of these components
     * spawned. A component that an earlier analysis spawned, but that no component spawns any more (e.g., as the result of the call that it was
     * spawned for got subsumed by another result), is left out.
     */
    def components: Set[analysis.Component]

    /** Returns the dependencies that the latest analyses of these components wrote, of which the values are not at the bottom of their lattice. */
    def dependencies: Set[analysis.Dependency]

    // the number of analyses of components so far (a counter that several threads can update at the same time)
    private val iterationCount: AtomicInteger = AtomicInteger()

    /** Returns the number of iterations of the solver so far, i.e., the number of analyses of components that it performed. */
    final def iterations: Int = iterationCount.get

    /**
     * Analyzes `cmp` through `state`, and counts the analysis (see `iterations`): a solver analyzes components only through this method (which a
     * parallel solver can call from several threads at the same time).
     */
    protected final def analyzeComponent(cmp: analysis.Component, state: analysis.AnalysisState): Unit =
        val _ = iterationCount.incrementAndGet()
        analysis.analyzeComponent(cmp, state)

    /** Returns the metrics that the solver collected: by default, only its number of iterations (see `iterations`). */
    def metrics: List[Metric] = List(Metric("iterations", iterations))

object Solver:

    /** Returns the components that are reachable from `initial` through `spawned` (which gives the components that a component spawned). */
    private[fixpoint] def reachable[C](initial: C, spawned: C => Set[C]): Set[C] =
        var found = Set(initial)
        var todo = List(initial)
        while todo.nonEmpty do
            val cmp = todo.head
            todo = todo.tail
            for other <- spawned(cmp) if !found(other) do
                found += other
                todo = other :: todo
        found
