package maf.fixpoint.topdown

import maf.analysis.Analysis
import maf.fixpoint.{FixpointAlgorithm, Metric, Solver}
import maf.syntax.Expression
import maf.util.Timeout

/**
 * The top-down solver TD (Fecht and Seidl; see also Seidl et al., "Three improvements to the top-down solver"), adapted to analyses of components
 * that read and write dependencies.
 *
 * TD solves the unknowns of a system of equations on demand: to evaluate the right-hand side of an unknown, it first solves the unknowns that it
 * reads, recursively (depth-first). When the value of an unknown changes, it destabilizes the unknowns that read it, and transitively the ones that
 * read those, up to the ones that it is solving, which it evaluates again (and which therefore solve the others again, top-down).
 *
 * Here, the analysis of a component plays the role of a right-hand side, but it only has side effects: it spawns components, and reads and writes
 * dependencies, which only get their values from these writes. A component therefore has no value of its own, and a component that spawns another one
 * does not read it, but needs it to be solved: it solves it right away (unless it is being solved already, as in case of recursion), so that e.g. the
 * result of a call is already computed when the caller reads it. So when a dependency changes, the components that read it become unstable, and
 * transitively the components that spawned them (instead of the ones that read them, as in TD), up to the ones that are being solved. These analyze
 * themselves again until they are stable, and therefore solve the unstable components that they spawn again, top-down.
 *
 * When a component is analyzed again, the components that its previous analysis spawned are forgotten: the components that spawned a component are
 * the ones whose latest analysis spawned it (or whose analysis in progress did so far). A component that no component spawns any more is therefore no
 * longer solved, and left out of the solution (see `Solver`). A solver of TD stops when the initial component is stable, as all the components that
 * are still spawned are then stable too (see the invariants of `TopDownSolver`). Like a worklist algorithm, it only joins the values that the
 * analyses of the components write into the dependencies, and it therefore computes the same solutions as the worklist algorithms (see `Solver`), but
 * for the intermediate values that a dependency may keep when its lattice does not join them (such as a set of values), as the worklist algorithms do
 * among themselves.
 *
 * A solver of TD ignores the timeout: it always solves the analysis completely. As the analyses of components are nested, an analysis can also
 * overflow the stack (typically one that would time out with a worklist algorithm).
 */
object TopDownAlgorithm extends FixpointAlgorithm:
    def solver[E <: Expression](anl: Analysis[E], prg: E): Solver[anl.type] = TopDownSolver[E, anl.type](anl, prg)

/**
 * A solver of `analysis` for the program `prg`, which uses TD.
 *
 * It keeps two invariants, which hold between its steps (a step can break them for a moment, e.g., `spawn` until the spawned component is called):
 *   - A stable component is up to date: the dependencies that its latest analysis (or its analysis in progress) read still have the values that it
 *     read, as a change would have made it unstable, and only another analysis makes it stable again.
 *   - The components that a stable component spawned (in its latest analysis, or its analysis in progress) are stable or called. So a component that
 *     is neither stable nor called has no stable spawners: when `destabilize` makes a component unstable, it therefore makes its spawners unstable
 *     too, unless the component is called, as a called component analyzes itself again before it returns to its spawners.
 *
 * When the initial component is stable and no component is called, the components that are reachable from it (the ones of the solution) are therefore
 * stable, and up to date: analyzing them again would read the same values, spawn the same components, and write values that are already joined in.
 */
private class TopDownSolver[E <: Expression, A <: Analysis[E]](val analysis: A, prg: E) extends Solver[A]:
    import analysis.{Component, Dependency}

    // the component of the program, which the analysis starts from
    private val initial = analysis.initialComponent(prg)

    /** The values of the dependencies that were written (the others are still at the bottom of their lattice). */
    private var values: Map[Dependency, Any] = Map()

    /** The components that do not have to be analyzed again (the others are unstable). */
    private var stable: Set[Component] = Set.empty

    /** The components that are being solved, i.e., the ones in the call stack. */
    private var called: Set[Component] = Set.empty

    /** For every dependency, the components that read it. */
    private var readers: Map[Dependency, Set[Component]] = Map().withDefaultValue(Set.empty)

    /** For every component, the components that its latest analysis (or its analysis in progress) spawned, and the dependencies that it wrote. */
    private var spawned: Map[Component, Set[Component]] = Map().withDefaultValue(Set.empty)
    private var written: Map[Component, Set[Dependency]] = Map().withDefaultValue(Set.empty)

    /** For every component, the components whose latest analysis spawned it (or whose analysis in progress did so far). */
    private var spawners: Map[Component, Set[Component]] = Map().withDefaultValue(Set.empty)

    // the number of analyses of components so far
    private var iterations: Int = 0

    /** Analyzes `cmp` until it is stable (unless it is being solved already). */
    private def solveComponent(cmp: Component): Unit =
        if !stable(cmp) && !called(cmp) then
            called += cmp
            while !stable(cmp) do
                stable += cmp
                iterations += 1
                for other <- spawned(cmp) do spawners += other -> (spawners(other) - cmp)
                spawned -= cmp
                val state = State(cmp)
                analysis.analyzeComponent(cmp, state)
                written += cmp -> state.writes
            called -= cmp

    /** Makes `cmps` unstable, and transitively the components that spawned them, up to the ones that are being solved. */
    private def destabilize(cmps: Set[Component]): Unit =
        for cmp <- cmps if stable(cmp) do
            stable -= cmp
            if !called(cmp) then destabilize(spawners(cmp))

    /** An analysis state for the analysis of `cmp`, which changes the global analysis state right away. */
    private class State(cmp: Component) extends analysis.AnalysisState:
        // the dependencies that this analysis writes
        var writes: Set[Dependency] = Set.empty
        def spawn(other: Component): Unit =
            spawned += cmp -> (spawned(cmp) + other)
            spawners += other -> (spawners(other) + cmp)
            solveComponent(other)
        def get(dep: Dependency): dep.Value =
            readers += dep -> (readers(dep) + cmp)
            value(dep)
        def set(dep: Dependency, vlu: dep.Value): Unit =
            writes += dep
            val old = value(dep)
            val upd = dep.lattice.join(old, vlu)
            if upd != old then
                values += dep -> upd
                destabilize(readers(dep))

    /** Solves the initial component (ignoring the timeout). */
    def solve(timeout: Timeout.T): Unit = solveComponent(initial)

    def finished: Boolean = stable(initial) && called.isEmpty
    def value(dep: Dependency): dep.Value = values.get(dep) match
        case Some(vlu) => vlu.asInstanceOf[dep.Value]
        case None      => dep.lattice.bottom
    def components: Set[Component] = Solver.reachable(initial, spawned)
    def dependencies: Set[Dependency] = components.flatMap(written).filter(values.contains)
    def metrics: List[Metric] = List(Metric("iterations", iterations))
