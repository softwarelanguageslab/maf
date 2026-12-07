package maf.fixpoint.helpers

import maf.fixpoint.Solver

/**
 * A solver that stores the values of the dependencies in a map, which only contains the dependencies whose values are not bottom. The map holds
 * values of type `Any`, but `setValue` and `joinValue` only accept a value of the type of the dependency, so that `value` (and `joinValue`) can
 * safely cast it back. (Several threads cannot update the map at the same time.)
 */
trait ValueStorage extends Solver:

    // the values of the dependencies whose values are not bottom, where the value of `dep` is a `dep.Value`
    private var values: Map[analysis.Dependency, Any] = Map.empty

    def value(dep: analysis.Dependency): dep.Value = values.get(dep) match
        case Some(vlu) => vlu.asInstanceOf[dep.Value]
        case None      => dep.lattice.bottom

    /** Sets the value of `dep` to `vlu`. */
    protected def setValue(dep: analysis.Dependency, vlu: dep.Value): Unit =
        if dep.lattice.isBottom(vlu) then values -= dep else values += dep -> vlu

    /**
     * Joins `vlu` into the value of `dep`, and returns whether this changed the value of `dep`. If `dep` has no value yet, it simply gets `vlu` (as
     * its join with bottom leaves it unchanged; see `AnalysisState.set`), unless `vlu` is bottom. (Otherwise, the join is not bottom either.)
     */
    protected def joinValue(dep: analysis.Dependency, vlu: dep.Value): Boolean = values.get(dep) match
        case None =>
            val changed = !dep.lattice.isBottom(vlu)
            if changed then values += dep -> vlu
            changed
        case Some(old) =>
            val upd = dep.lattice.join(old.asInstanceOf[dep.Value], vlu)
            val changed = upd != old
            if changed then values += dep -> upd
            changed
