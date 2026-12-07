package maf.test.fixpoint

import scala.concurrent.duration.*

import maf.analysis.{Analysis, AnalysisResults}
import maf.domain.lattice.Lattice
import maf.domain.scheme.SchemeDomain
import maf.fixpoint.*
import maf.fixpoint.topdown.TopDownAlgorithm
import maf.fixpoint.worklist.{FIFOWorklistAlgorithm, WDFSAlgorithm, WRTAlgorithm}
import maf.runners.SchemeAnalyses
import maf.syntax.{Expression, Position, Source}
import maf.syntax.scheme.*
import maf.syntax.scheme.transformations.{Preluded, SchemeMutableVarBoxer, SchemePrelude}
import maf.test.*
import maf.util.{Reader, Timeout}

import org.scalatest.Assertion
import org.scalatest.propspec.AnyPropSpec

/** The solution that a solver computed: its components, and the values of its dependencies. */
case class Solution(components: Set[Any], values: Map[Any, Any])

object Solution:
    def apply(solver: Solver): Solution =
        Solution(solver.components.toSet, solver.dependencies.toList.map(dep => dep -> solver.value(dep)).toMap)

    /** The fixpoint algorithms that the tests check against FIFO, by their names. */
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

/** A program of the test analyses: the number of its components. */
case class TestProgram(size: Int) extends Expression:
    def pos: Option[Position] = None

/** The dependencies of the test analyses, of which the values are sets of numbers. */
sealed trait TestDependency extends Analysis.Dependency:
    type Value = Set[Int]
    given lattice: Lattice[Set[Int]] = Lattice.setLattice(using _.toString)

/**
 * An analysis of `TestProgram`s, of which the components are numbers: each component spawns two others (which leads to recursion), reads their
 * results and a global dependency, and writes its result and (for some components) the global dependency.
 */
class TestAnalysis extends Analysis[TestProgram]:
    case class Component(n: Int, size: Int)
    def initialComponent(prg: TestProgram): Component = Component(0, prg.size)

    type Dependency = TestDependency
    case class Result(cmp: Component) extends TestDependency
    case object Global extends TestDependency

    def analyzeComponent(cmp: Component, state: AnalysisState): Unit =
        val Component(n, size) = cmp
        val children = List((2 * n + 1) % size, (n * n + 3) % size).map(Component(_, size))
        val results = children.flatMap { child => state.spawn(child); state.get(Result(child)) }
        state.set(Result(cmp), (results.toSet ++ state.get(Global)).filter(_ < n) + n)
        if n % 7 == 3 then state.set(Global, Set(n))

/**
 * An analysis in which the initial component stops spawning a component once a dependency changes (as a component with a store spawns other
 * components when the store grows), after which a dependency that the latter read changes too. The component that it spawns instead subsumes it.
 */
class AbandoningAnalysis extends Analysis[TestProgram]:
    enum Component:
        case Main
        case Sub(n: Int)
        case Writer
    def initialComponent(prg: TestProgram): Component = Component.Main

    type Dependency = TestDependency
    case class Global(name: String) extends TestDependency
    case class Result(n: Int) extends TestDependency

    def analyzeComponent(cmp: Component, state: AnalysisState): Unit = cmp match
        case Component.Main =>
            val n = state.get(Global("size")).size
            state.spawn(Component.Sub(n))
            state.set(Global("out"), state.get(Result(n)))
            state.spawn(Component.Writer)
        case Component.Sub(n) => state.set(Result(n), state.get(Global("in")) ++ (0 to n))
        case Component.Writer =>
            state.set(Global("size"), Set(1))
            state.set(Global("in"), Set(5))

/** Checks that TD, WRT and WDFS compute the same solutions as FIFO for the test analyses. */
class SolutionTests extends AnyPropSpec:
    def check(anl: Analysis[TestProgram], prg: TestProgram, alg: FixpointAlgorithm): Assertion =
        assert(Solution(anl.analyze(prg, alg)) == Solution(anl.analyze(prg, FIFOWorklistAlgorithm)))

    for (name, alg) <- Solution.algorithms do
        property(s"$name computes the same solution as FIFO for the test analysis") {
            for size <- List(1, 2, 10, 100, 1000) do check(TestAnalysis(), TestProgram(size), alg)
        }

        property(s"$name and FIFO leave out the components that are no longer spawned, and the dependencies that only these wrote") {
            val anl = AbandoningAnalysis()
            check(anl, TestProgram(0), alg)
            val solver = anl.analyze(TestProgram(0), alg)
            assert(!solver.components.contains(anl.Component.Sub(0)) && !solver.dependencies.contains(anl.Result(0)))
        }
