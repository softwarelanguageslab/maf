package maf.test.fixpoint

import maf.fixpoint.*
import maf.fixpoint.topdown.TopDownAlgorithm
import maf.fixpoint.worklist.{FIFOWorklistAlgorithm, LIFOWorklistAlgorithm, RandomWorklistAlgorithm, WDFSAlgorithm, WRTAlgorithm}

import org.scalatest.propspec.AnyPropSpec

/** The test analysis (see `TestAnalysis`), which counts its analyses of components. */
class CountingAnalysis extends TestAnalysis:
    var analyses: Int = 0
    override def analyzeComponent(cmp: Component, state: AnalysisState): Unit =
        analyses += 1
        super.analyzeComponent(cmp, state)

/** Checks what every solver provides, for each of the fixpoint algorithms. */
class SolverTests extends AnyPropSpec:
    val algorithms: List[(String, FixpointAlgorithm)] =
        List(
          "FIFO" -> FIFOWorklistAlgorithm,
          "LIFO" -> LIFOWorklistAlgorithm,
          "random" -> RandomWorklistAlgorithm,
          "TD" -> TopDownAlgorithm,
          "WRT" -> WRTAlgorithm,
          "WDFS" -> WDFSAlgorithm
        )

    // a solver that analyzed a component without `Solver.analyzeComponent` would not count it
    for (name, alg) <- algorithms do
        property(s"$name counts every analysis of a component as an iteration") {
            for size <- List(1, 10, 100) do
                val anl = CountingAnalysis()
                val solver = anl.analyze(TestProgram(size), alg)
                assert(solver.iterations == anl.analyses)
                assert(solver.metrics.contains(Metric("iterations", anl.analyses.toDouble)))
        }
