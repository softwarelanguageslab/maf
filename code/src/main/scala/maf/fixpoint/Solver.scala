package maf.fixpoint

import java.util.concurrent.atomic.AtomicInteger

import scala.collection.concurrent.TrieMap

import maf.analysis.Analysis
import maf.syntax.Expression
import maf.util.Timeout

case class Metric(name: String, result: Double)

/**
 * A solver of the analysis `analysis` for the program `program` (of type `E`), which computes its solution with a fixpoint algorithm (see
 * `FixpointAlgorithm.solver`). It keeps the global analysis state, and the state of the fixpoint algorithm. The solvers of an analysis `anl` are the
 * `Solver[anl.type, ?]`s.
 *
 * (`analysis` is an `A & Analysis[E]` rather than `A` being bounded by `Analysis[E]`, so that a `Solver[anl.type, ?]` is a valid type: with that
 * bound, the compiler could not show that `anl` is an analysis of the unknown type of programs.)
 *
 * Its solution consists of the components that are still spawned (see `components`), and of the values of the dependencies that they write (see
 * `dependencies`). The values that components that are no longer spawned wrote into these dependencies remain, as values are only joined: the
 * solution is therefore the same for every fixpoint algorithm, provided that the components that are spawned instead write values that subsume these.
 *
 * (It is not a member of `Analysis`, so that a fixpoint algorithm can implement it with a class, and so that analyses do not depend on solvers.)
 */
trait Solver[A <: Analysis[?], E <: Expression](val analysis: A & Analysis[E], val program: E):

    /** The component of the program, which the analysis starts from. */
    protected lazy val initial: analysis.Component = analysis.initialComponent(program)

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
    final def components: Set[analysis.Component] = Solver.reachable(initial, spawned)

    /** Returns the dependencies that the latest analyses of these components wrote, of which the values are not at the bottom of their lattice. */
    final def dependencies: Set[analysis.Dependency] =
        components.flatMap(written).filter(dep => !dep.lattice.isBottom(value(dep)))

    // the number of analyses of components so far (a counter that several threads can update at the same time)
    private val iterationCount: AtomicInteger = AtomicInteger()

    // for every component, the components that its latest analysis spawned, and the dependencies that it wrote (maps that several threads can update
    // at the same time)
    private val spawns: TrieMap[analysis.Component, Set[analysis.Component]] = TrieMap()
    private val writes: TrieMap[analysis.Component, Set[analysis.Dependency]] = TrieMap()

    /** Returns the number of iterations of the solver so far, i.e., the number of analyses of components that it performed. */
    final def iterations: Int = iterationCount.get

    /** Returns the components that the latest (finished) analysis of `cmp` spawned, if any. */
    protected final def spawned(cmp: analysis.Component): Set[analysis.Component] = spawns.getOrElse(cmp, Set.empty)

    // the dependencies that the latest (finished) analysis of `cmp` wrote, if any
    private def written(cmp: analysis.Component): Set[analysis.Dependency] = writes.getOrElse(cmp, Set.empty)

    /**
     * Analyzes `cmp` through `state`, counts the analysis (see `iterations`), and records what it spawns and writes (see `spawned`, `components` and
     * `dependencies`): a solver analyzes components only through this method (which a parallel solver can call from several threads at the same
     * time).
     */
    protected final def analyzeComponent(cmp: analysis.Component, state: analysis.AnalysisState): Unit =
        val _ = iterationCount.incrementAndGet()
        val recording = Recording(state)
        analysis.analyzeComponent(cmp, recording)
        spawns(cmp) = recording.spawns
        writes(cmp) = recording.writes

    /** An analysis state that passes everything on to `state`, and records what the analysis spawns and writes. */
    private class Recording(state: analysis.AnalysisState) extends analysis.AnalysisState:
        var spawns: Set[analysis.Component] = Set.empty
        var writes: Set[analysis.Dependency] = Set.empty
        def spawn(cmp: analysis.Component): Unit =
            spawns += cmp
            state.spawn(cmp)
        def get(dep: analysis.Dependency): dep.Value = 
            state.get(dep)
        def set(dep: analysis.Dependency, vlu: dep.Value): Unit =
            writes += dep
            state.set(dep, vlu)

    /** Returns the metrics that the solver collected: by default, only its number of iterations (see `iterations`). */
    def metrics: List[Metric] = List(Metric("iterations", iterations))

object Solver:

    /** Returns the components that are reachable from `initial` through `spawned` (which gives the components that a component spawned). */
    private def reachable[C](initial: C, spawned: C => Set[C]): Set[C] =
        var found = Set(initial)
        var todo = List(initial)
        while todo.nonEmpty do
            val cmp = todo.head
            todo = todo.tail
            for other <- spawned(cmp) if !found(other) do
                found += other
                todo = other :: todo
        found
