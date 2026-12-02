package maf.fixpoint.helpers

import scala.collection.concurrent.TrieMap

import maf.analysis.Analysis
import maf.fixpoint.Solver
import maf.syntax.Expression

/**
 * A solver that tracks the effects of the analyses of components, i.e., what they spawn, read and write, in both directions: e.g., the dependencies
 * that a component reads (`reads`), and the components that read a dependency (`readers`). The components and dependencies of its solution follow
 * from what they spawn and write (see `Solver.components` and `Solver.dependencies`).
 *
 * All of this concerns the latest analysis of every component, or its analysis in progress so far: when the analysis of a component starts,
 * everything that its previous analysis spawned, read and wrote is forgotten (as the analysis in progress replaces it), and the analysis in progress
 * records every spawn, read and write before the solver handles it. So, e.g., a component is a reader of a dependency as soon as it reads it, and a
 * change of that dependency during the analysis (by the component itself, or by another component) therefore reaches it.
 *
 * Several threads can update what it tracks at the same time, so that a parallel solver can use it too.
 */
trait EffectTracking[A <: Analysis[?], E <: Expression] extends Solver[A, E]:
    import EffectTracking.Relation

    // which components spawn which components, and read and write which dependencies
    private val spawning: Relation[analysis.Component, analysis.Component] = Relation()
    private val reading: Relation[analysis.Component, analysis.Dependency] = Relation()
    private val writing: Relation[analysis.Component, analysis.Dependency] = Relation()

    /** Returns the components that the latest analysis of `cmp` spawned (or its analysis in progress, so far). */
    final def spawns(cmp: analysis.Component): Set[analysis.Component] = spawning(cmp)

    /** Returns the components whose latest analysis spawned `cmp` (or whose analysis in progress did so far). */
    final def spawners(cmp: analysis.Component): Set[analysis.Component] = spawning.inverse(cmp)

    /** Returns the dependencies that the latest analysis of `cmp` read (or its analysis in progress, so far). */
    final def reads(cmp: analysis.Component): Set[analysis.Dependency] = reading(cmp)

    /** Returns the components whose latest analysis read `dep` (or whose analysis in progress did so far). */
    final def readers(dep: analysis.Dependency): Set[analysis.Component] = reading.inverse(dep)

    /** Returns the dependencies that the latest analysis of `cmp` wrote (or its analysis in progress, so far). */
    final def writes(cmp: analysis.Component): Set[analysis.Dependency] = writing(cmp)

    /** Returns the components whose latest analysis wrote `dep` (or whose analysis in progress did so far). */
    final def writers(dep: analysis.Dependency): Set[analysis.Component] = writing.inverse(dep)

    final def components: Set[analysis.Component] = EffectTracking.reachable(initial, spawns)

    final def dependencies: Set[analysis.Dependency] =
        components.flatMap(writes).filter(dep => !dep.lattice.isBottom(value(dep)))

    /**
     * Analyzes `cmp` through `state` (see `Solver.analyzeComponent`), after forgetting what its previous analysis spawned, read and wrote, and tracks
     * what this analysis spawns, reads and writes.
     */
    override protected def analyzeComponent(cmp: analysis.Component, state: analysis.AnalysisState): Unit =
        spawning.removeAll(cmp)
        reading.removeAll(cmp)
        writing.removeAll(cmp)
        super.analyzeComponent(cmp, Tracking(cmp, state))

    /** An analysis state for the analysis of `cmp`, which records every spawn, read and write, before it passes it on to `state`. */
    private class Tracking(cmp: analysis.Component, state: analysis.AnalysisState) extends analysis.AnalysisState:
        def spawn(other: analysis.Component): Unit =
            spawning.add(cmp, other)
            state.spawn(other)
        def get(dep: analysis.Dependency): dep.Value =
            reading.add(cmp, dep)
            state.get(dep)
        def set(dep: analysis.Dependency, vlu: dep.Value): Unit =
            writing.add(cmp, dep)
            state.set(dep, vlu)

object EffectTracking:

    /** A relation between `X`s and `Y`s, kept in both directions, which several threads can update at the same time. */
    private class Relation[X, Y]:
        private val forward: TrieMap[X, Set[Y]] = TrieMap()
        private val backward: TrieMap[Y, Set[X]] = TrieMap()

        /** Returns the `Y`s that `x` relates to. */
        def apply(x: X): Set[Y] = forward.getOrElse(x, Set.empty)

        /** Returns the `X`s that relate to `y`. */
        def inverse(y: Y): Set[X] = backward.getOrElse(y, Set.empty)

        /** Relates `x` to `y`. */
        def add(x: X, y: Y): Unit =
            val _ = forward.updateWith(x)(ys => Some(ys.getOrElse(Set.empty) + y))
            val _ = backward.updateWith(y)(xs => Some(xs.getOrElse(Set.empty) + x))

        /** Removes everything that `x` relates to. */
        def removeAll(x: X): Unit =
            for y <- forward.remove(x).getOrElse(Set.empty) do
                val _ = backward.updateWith(y)(_.map(_ - x).filter(_.nonEmpty))

    /** Returns the components that are reachable from `initial` through `spawns` (which gives the components that a component spawned). */
    private def reachable[C](initial: C, spawns: C => Set[C]): Set[C] =
        var found = Set(initial)
        var todo = List(initial)
        while todo.nonEmpty do
            val cmp = todo.head
            todo = todo.tail
            for other <- spawns(cmp) if !found(other) do
                found += other
                todo = other :: todo
        found
