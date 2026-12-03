package maf.analysis

import maf.domain.*
import maf.fixpoint.Solver
import maf.syntax.*

/**
 * An analysis of programs of type `Prg` that records the values that it writes to each position (e.g., to compare them with the values of a
 * concrete interpreter).
 */
trait AnalysisResults[Prg <: Expression] extends Analysis[Prg] with AbstractDomain:

    /** Returns the values that the analysis wrote to each position, according to `solver`. */
    def resultsPerPos(solver: Solver.Of[this.type]): Map[Option[Position], Set[Value]]
