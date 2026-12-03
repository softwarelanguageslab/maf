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
    def solver[P <: Expression](anl: Analysis[P], prg: P): Solver.Of[anl.type] =
        new WorklistSolver[W]:
            type E = P
            type A = anl.type
            val analysis: A = anl
            val program: E = prg

/** A worklist algorithm that analyzes the components in a breadth-first order. */
object FIFOWorklistAlgorithm extends WorklistAlgorithm[FIFOWorklist]

/** A worklist algorithm that analyzes the components in a depth-first order. */
object LIFOWorklistAlgorithm extends WorklistAlgorithm[LIFOWorklist]

/** A worklist algorithm that analyzes the components in an arbitrary order. */
object RandomWorklistAlgorithm extends WorklistAlgorithm[RandomWorklist]

/**
 * A solver that uses a worklist of type `W`. Its analysis and program are only set after its initialization (see `WorklistAlgorithm.solver`), so its
 * initialization cannot access them, nor the initial component: `solve` spawns the initial component, the first time.
 */
private abstract class WorklistSolver[W[_]: Worklist] extends Solver with EffectTracking with ValueStorage:
    import analysis.{Component, Dependency}

    /** The components that were spawned, which are added to the worklist only the first time. */
    private var visited: Set[Component] = Set.empty

    /** The components to (re)analyze. */
    private var worklist: W[Component] = summon[Worklist[W]].empty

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

    /** Analyzes the components in the worklist until it is empty or the timeout is reached (after spawning the initial component, the first time). */
    def solve(timeout: Timeout.T): Unit =
        State.spawn(initial)
        while !worklist.isEmpty && !timeout.reached do
            val (cmp, rest) = worklist.next
            worklist = rest
            analyzeComponent(cmp, State)

    def finished: Boolean = visited(initial) && worklist.isEmpty
