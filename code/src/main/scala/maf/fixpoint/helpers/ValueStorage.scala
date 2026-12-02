package maf.fixpoint.helpers

import maf.analysis.Analysis
import maf.fixpoint.Solver
import maf.syntax.Expression

/**
 * A solver that stores the values of the dependencies in a map, which only contains the dependencies that were given a value (the others are at the
 * bottom of their lattice). The map holds values of type `Any`, but `setValue` only accepts a value of the type of the dependency, so that `value`
 * can safely cast it back. (Several threads cannot update the map at the same time.)
 */
trait ValueStorage[A <: Analysis[?], E <: Expression] extends Solver[A, E]:

    // the values of the dependencies that were given a value, where the value of `dep` is a `dep.Value`
    private var values: Map[analysis.Dependency, Any] = Map()

    def value(dep: analysis.Dependency): dep.Value = values.get(dep) match
        case Some(vlu) => vlu.asInstanceOf[dep.Value]
        case None      => dep.lattice.bottom

    /** Sets the value of `dep` to `vlu`. */
    protected def setValue(dep: analysis.Dependency, vlu: dep.Value): Unit = values += dep -> vlu
