package maf.test.fixpoint

import scala.concurrent.duration.*

import maf.analysis.AnalysisResults
import maf.domain.scheme.SchemeDomain
import maf.fixpoint.*
import maf.fixpoint.topdown.TopDownAlgorithm
import maf.fixpoint.worklist.{FIFOWorklistAlgorithm, WDFSAlgorithm, WRTAlgorithm}
import maf.runners.SchemeAnalyses
import maf.syntax.Source
import maf.syntax.scheme.*
import maf.syntax.scheme.transformations.{Preluded, SchemeMutableVarBoxer, SchemePrelude}
import maf.test.*
import maf.util.{Reader, Timeout}

/** The solution that a solver computed: its components, and the values of its dependencies. */
case class Solution(components: Set[Any], values: Map[Any, Any])

object Solution:
    def apply(solver: Solver): Solution =
        Solution(solver.components.toSet, solver.dependencies.toList.map(dep => dep -> solver.value(dep)).toMap)

    /** Describes how the solutions `sol1` of `name1` and `sol2` of `name2` differ (if they do). */
    def differences(name1: String, sol1: Solution, name2: String, sol2: Solution): List[String] =
        def show(sol: Solution, dep: Any): String = sol.values.get(dep).fold("not a dependency")(vlu => s"$vlu")
        (sol1.components -- sol2.components).toList.map(cmp => s"$cmp is a component for $name1, but not for $name2") ++
            (sol2.components -- sol1.components).toList.map(cmp => s"$cmp is a component for $name2, but not for $name1") ++
            (sol1.values.keySet ++ sol2.values.keySet).toList
                .filter(dep => sol1.values.get(dep) != sol2.values.get(dep))
                .map(dep => s"$dep is ${show(sol1, dep)} for $name1, but ${show(sol2, dep)} for $name2")

    /** The fixpoint algorithms that the benchmark tests check against FIFO, by their names. */
    val algorithms: List[(String, FixpointAlgorithm)] = List("TD" -> TopDownAlgorithm, "WRT" -> WRTAlgorithm, "WDFS" -> WDFSAlgorithm)

/** Checks that TD, WRT and WDFS compute the same solutions as FIFO for the Scheme analyses. */
class SolutionBenchmarkTests extends SchemeBenchmarkTests with VariousSequentialBenchmarks:
    type Anl = AnalysisResults[SchemeExp[Named] & Preluded] & SchemeDomain

    def analyses: List[(String, Anl)] =
        List("DSS" -> SchemeAnalyses.modflocalAnalysis(0), "ADI" -> SchemeAnalyses.modfADIAnalysis(0), "FS" -> SchemeAnalyses.modflocalFSAnalysis(0))

    // the benchmarks for which an analysis times out, or takes more than ten seconds with FIFO
    def isSlow(analysis: String, b: Benchmark): Boolean =
        Set("SICP-compiler.scm", "mceval.scm", "church-6.scm", "church-2-num.scm", "four-in-a-row.scm", "infinite-2.scm").exists(b.endsWith) ||
            (analysis == "ADI" && Set("quasiquoting-simple.scm", "regex.scm", "widen.scm", "rsa.scm", "church.scm").exists(b.endsWith))

    def parseProgram(benchmark: Benchmark): SchemeExp[Named] & Preluded =
        val parsed = SchemeParser.parse(Reader.loadFile(benchmark), Source.File(benchmark))
        SchemeParser.undefine(SchemeMutableVarBoxer.transform(SchemePrelude.addPrelude(parsed)))

    // the solution of a solver of `anl`, but with the values of its positions joined: these values are sets of the values that the analyses of the
    // components wrote, which can therefore include intermediate values that depend on the order of these analyses (as for FS, also among the
    // worklist algorithms themselves)
    def solution(anl: Anl)(solver: Solver.Of[anl.type]): Solution =
        val Solution(components, values) = Solution(solver)
        val positions = anl.resultsPerPos(solver).map((pos, vs) => pos -> anl.lattice.join(vs))
        Solution(components, values.filterNot((dep, _) => dep.toString.startsWith("PositionDependency(")) ++ positions)

    def onBenchmark(benchmark: Benchmark): Unit =
        for (name, anl) <- analyses; (algName, alg) <- Solution.algorithms do
            val tags = if isSlow(name, benchmark) then Seq(SlowTest) else Seq()
            property(s"$algName computes the same solution as FIFO for $name on $benchmark", tags*) {
                val prg = parseProgram(benchmark)
                val fifo = anl.analyze(prg, FIFOWorklistAlgorithm, Timeout.start(Duration(20, SECONDS)))
                assume(fifo.finished, "FIFO timed out")
                assert(solution(anl)(anl.analyze(prg, alg)) == solution(anl)(fifo))
            }
