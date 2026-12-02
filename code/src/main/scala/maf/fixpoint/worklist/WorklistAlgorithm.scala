package maf.fixpoint.worklist

import maf.analysis.Analysis
import maf.fixpoint.{FixpointAlgorithm, Solver}
import maf.fixpoint.helpers.{EffectTracking, ValueStorage}
import maf.syntax.Expression
import maf.util.Timeout

/**
 * A fixpoint algorithm that keeps a worklist (of type `W`) of the components to (re)analyze: the components that are spawned for the first time, and
 * the ones that read a dependency when it changes. The worklist decides the order in which the components are analyzed. The analysis states change
 * the global analysis state right away, and update a dependency by joining the values that are written to it.
 *
 * The components that no component spawns any more (as the analyses that spawned them spawn other components now) are still analyzed when the
 * dependencies that they read change, as finding them during the fixpoint computation would be too expensive. They are only left out of the
 * solution (see `Solver`), which is computed from the components that the latest analyses of the components spawned.
 */
class WorklistAlgorithm[W[_]: Worklist] extends FixpointAlgorithm:
    def solver[E <: Expression](anl: Analysis[E], prg: E): Solver[anl.type, E] = WorklistSolver[W, E, anl.type](anl, prg)

/** A worklist algorithm that analyzes the components in a breadth-first order. */
object FIFOWorklistAlgorithm extends WorklistAlgorithm[FIFOWorklist]

/** A worklist algorithm that analyzes the components in a depth-first order. */
object LIFOWorklistAlgorithm extends WorklistAlgorithm[LIFOWorklist]

/** A worklist algorithm that analyzes the components in an arbitrary order. */
object RandomWorklistAlgorithm extends WorklistAlgorithm[RandomWorklist]

/** A solver of the analysis `anl` for the program `prg`, which uses a worklist of type `W`. */
private class WorklistSolver[W[_]: Worklist, E <: Expression, A <: Analysis[E]](anl: A, prg: E)
    extends Solver[A, E](anl, prg)
    with EffectTracking[A, E]
    with ValueStorage[A, E]:
    import analysis.{Component, Dependency}

    /** The components that were spawned (at first, only the initial one), which are added to the worklist only the first time. */
    private var visited: Set[Component] = Set(initial)

    /** The components to (re)analyze (at first, only the initial one). */
    private var worklist: W[Component] = summon[Worklist[W]].empty[Component].add(initial)

    private def addToWorklist(cmp: Component): Unit = worklist = worklist.add(cmp)

    /** The analysis state for every analysis of a component, which changes the global analysis state right away. */
    private object State extends analysis.AnalysisState:
        def spawn(other: Component): Unit =
            if !visited(other) then // TODO[easy]: a mutable set could do visited.add(...) in a single call
                visited += other
                addToWorklist(other)
        def get(dep: Dependency): dep.Value = value(dep)
        def set(dep: Dependency, vlu: dep.Value): Unit =
            val old = value(dep)
            val upd = dep.lattice.join(old, vlu)
            if upd != old then
                setValue(dep, upd)
                readers(dep).foreach(addToWorklist)

    /** Analyzes the components in the worklist until it is empty or the timeout is reached. */
    def solve(timeout: Timeout.T): Unit =
        while !worklist.isEmpty && !timeout.reached do
            val (cmp, rest) = worklist.next
            worklist = rest
            analyzeComponent(cmp, State)

    def finished: Boolean = worklist.isEmpty
