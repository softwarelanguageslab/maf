package maf.fixpoint.worklist

import scala.collection.immutable.TreeMap

import maf.analysis.Analysis
import maf.fixpoint.{FixpointAlgorithm, Solver}
import maf.fixpoint.helpers.{EffectTracking, ValueStorage}
import maf.syntax.Expression
import maf.util.Timeout

/**
 * The worklist algorithm WRT of Fecht and Seidl ("A faster solver for general systems of equations"), adapted to analyses of components that read and
 * write dependencies.
 *
 * WRT improves the worklist algorithm W in two ways. With recursion (the "R"), it analyzes a component that is spawned for the first time right away,
 * as TD does, instead of adding it to the worklist: a component that spawns another one needs it to be solved, so that e.g. the result of a call is
 * already computed when the caller reads it. With time stamps (the "T"), it gives a component a new time stamp whenever it analyzes it, and its
 * worklist is a priority queue that takes out the component with the latest time stamp first. Moreover, when an analysis ends while another one is in
 * progress (such as the one that spawned its component), it first analyzes the components in the worklist whose time stamps are later than the one of
 * the latest analysis in progress (i.e., the ones that it analyzed since that analysis started), before that analysis resumes. It thereby combines
 * the recursive descent of TD (on the components that are spawned for the first time) with the worklist of W (which only contains the components that
 * read a dependency that changed).
 *
 * Like the other worklist algorithms, it adds the components that read a dependency to the worklist when the dependency changes, and it updates a
 * dependency by joining the values that are written to it. The components that no component spawns any more are therefore still analyzed when the
 * dependencies that they read change, and only left out of the solution (see `Solver`).
 *
 * A solver of WRT only checks the timeout between analyses of components from its worklist: the analyses in progress, and the analyses of the
 * components that these spawn for the first time, still complete when the timeout is reached.
 */
object WRTAlgorithm extends FixpointAlgorithm:
    def solver[P <: Expression](anl: Analysis[P], prg: P): Solver.Of[anl.type] =
        new WRTSolver(restamp = true):
            type E = P
            type A = anl.type
            val analysis: A = anl
            val program: E = prg

/**
 * The variant WDFS of WRT (see `WRTAlgorithm`), in which a component only gets a time stamp when it is spawned for the first time, instead of
 * whenever it is analyzed. Its worklist therefore orders the components by when they were spawned for the first time, which the recursion does in a
 * depth-first order. Fecht and Seidl find this a reasonable order when the dependencies between components do not change, but recommend WRT, which
 * seems more robust when they do.
 */
object WDFSAlgorithm extends FixpointAlgorithm:
    def solver[P <: Expression](anl: Analysis[P], prg: P): Solver.Of[anl.type] =
        new WRTSolver(restamp = false):
            type E = P
            type A = anl.type
            val analysis: A = anl
            val program: E = prg

/**
 * A solver that uses WRT, or WDFS if `restamp` is false (i.e., if a component does not get a new time stamp whenever it is analyzed, but only the
 * first time). Its analysis and program are only set after its initialization (see `WRTAlgorithm.solver`), so its initialization cannot access them,
 * nor the initial component: `solve` spawns the initial component, the first time.
 */
private abstract class WRTSolver(restamp: Boolean) extends Solver with EffectTracking with ValueStorage:
    import analysis.{Component, Dependency}

    /** The latest time stamp (time stamps start from 1). */
    private var lastTime: Int = 0

    /** The time stamp of every component that was spawned, which it got when its latest analysis started (or its first one, if not `restamp`). */
    private var time: Map[Component, Int] = Map.empty

    /** The time stamps of the components that are being analyzed (i.e., the ones in the call stack), the latest one first. */
    private var stack: List[Int] = Nil

    /**
     * The components to analyze again, by their time stamps. (A component in the worklist is not analyzed until it is taken out of it, so its time
     * stamp does not change while it is in it.)
     */
    private var worklist: TreeMap[Int, Component] = TreeMap.empty

    /** The timeout of the latest call of `solve`. */
    private var timeout: Timeout.T = Timeout.none

    /**
     * Analyzes `cmp`, with a new time stamp if `restamp` (or if it has none yet). If another analysis is in progress, it then analyzes the components
     * in the worklist whose time stamps are later than the one of the latest analysis in progress, before that analysis resumes.
     */
    private def solveComponent(cmp: Component): Unit =
        if restamp || !time.contains(cmp) then
            lastTime += 1
            time += cmp -> lastTime
        stack = time(cmp) :: stack
        analyzeComponent(cmp, State)
        stack = stack.tail
        stack.headOption.foreach(solveWorklist)

    /** Analyzes the components in the worklist with time stamps later than `after`, the latest first, until there are none or the timeout passed. */
    private def solveWorklist(after: Int): Unit =
        while worklist.nonEmpty && worklist.lastKey > after && !timeout.reached do
            val (t, cmp) = worklist.last
            worklist -= t
            solveComponent(cmp)

    /** The analysis state for every analysis of a component, which changes the global analysis state right away. */
    private object State extends analysis.AnalysisState:
        def spawn(other: Component): Unit = if !time.contains(other) then solveComponent(other)
        def get(dep: Dependency): dep.Value = value(dep)
        def set(dep: Dependency, vlu: dep.Value): Unit =
            val old = value(dep)
            val upd = dep.lattice.join(old, vlu)
            if upd != old then
                setValue(dep, upd)
                for cmp <- readers(dep) do worklist += time(cmp) -> cmp

    /** Analyzes the components in the worklist until it is empty or the timeout is reached (after spawning the initial component, the first time). */
    def solve(timeout: Timeout.T): Unit =
        this.timeout = timeout
        State.spawn(initial)
        solveWorklist(0)

    def finished: Boolean = time.contains(initial) && worklist.isEmpty
