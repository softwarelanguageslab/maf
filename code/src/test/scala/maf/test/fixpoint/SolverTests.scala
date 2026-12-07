package maf.test.fixpoint

import maf.analysis.Analysis
import maf.domain.lattice.Lattice
import maf.fixpoint.*
import maf.fixpoint.topdown.TopDownAlgorithm
import maf.fixpoint.worklist.{FIFOWorklistAlgorithm, LIFOWorklistAlgorithm, RandomWorklistAlgorithm, WDFSAlgorithm, WRTAlgorithm}
import maf.syntax.Expression
import maf.test.fixpoint.Synthetic.{given, *}

import org.scalacheck.Prop.{forAll, propBoolean}
import org.scalatest.propspec.AnyPropSpec
import org.scalatestplus.scalacheck.Checkers

/** Checks whether solutions are fixpoints. */
object Fixpoint:

    /**
     * Returns how the solution of `solver` fails to be a fixpoint of its analysis (if it does), which it checks by analyzing the components again
     * against the solution (see `Solver`):
     *   - the solver finished;
     *   - its components are the initial component, and (transitively) the components that their analyses spawn;
     *   - the values of the dependencies already include the values that these analyses write;
     *   - its dependencies are the ones that these analyses write, of which the values are not at the bottom of their lattice.
     *
     * A solver analyzes a component again until the values that it read no longer change, so its latest analysis is the same as the one here,
     * provided that the analysis is deterministic. This does not rely on another fixpoint algorithm, nor on the analysis being monotone.
     */
    def violations(solver: Solver): List[String] =
        val anl: solver.analysis.type = solver.analysis
        var problems: List[String] = if solver.finished then Nil else List("the solver did not finish")
        var reached: Set[anl.Component] = Set.empty
        var written: Set[anl.Dependency] = Set.empty
        var todo: List[anl.Component] = List(anl.initialComponent(solver.program))
        while todo.nonEmpty do
            val cmp = todo.head
            todo = todo.tail
            if !reached(cmp) then
                reached += cmp
                anl.analyzeComponent(
                  cmp,
                  new anl.AnalysisState {
                      def spawn(other: anl.Component): Unit = todo = other :: todo
                      def get(dep: anl.Dependency): dep.Value = solver.value(dep)
                      def set(dep: anl.Dependency, vlu: dep.Value): Unit =
                          written += dep
                          val old = solver.value(dep)
                          if !dep.lattice.subsumes(old, vlu) then problems ::= s"$cmp writes $vlu into $dep, of which the value is $old"
                  }
                )
        val dependencies = written.filter(dep => !dep.lattice.isBottom(solver.value(dep)))
        problems.reverse ++
            (reached -- solver.components).map(cmp => s"$cmp is spawned, but is not a component of the solution") ++
            (solver.components -- reached).map(cmp => s"$cmp is a component of the solution, but is not spawned") ++
            (dependencies -- solver.dependencies).map(dep => s"$dep is written, but is not a dependency of the solution") ++
            (solver.dependencies -- dependencies).map(dep => s"$dep is a dependency of the solution, but is not written")

/**
 * Checks every fixpoint algorithm on synthetic analyses, which ScalaCheck generates at random (see `Synthetic`): the algorithm solves each of them to
 * a fixpoint (see `Fixpoint`), counts its analyses of components, and computes the same solution as FIFO for the monotone ones (for which every
 * algorithm computes the same solution; see `Synthetic.specs`). When a property fails, ScalaCheck shrinks the analysis for which it fails, and
 * reports its bodies.
 */
class SolverTests extends AnyPropSpec with Checkers:
    // check each property for 500 analyses (the synthetic analyses are small, so this takes a fraction of a second per property)
    implicit override val generatorDrivenConfig: PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 500)

    val algorithms: List[(String, FixpointAlgorithm)] =
        List(
          "FIFO" -> FIFOWorklistAlgorithm,
          "LIFO" -> LIFOWorklistAlgorithm,
          "random" -> RandomWorklistAlgorithm,
          "TD" -> TopDownAlgorithm,
          "WRT" -> WRTAlgorithm,
          "WDFS" -> WDFSAlgorithm
        )

    def solve(spec: Spec, alg: FixpointAlgorithm): Solver = SyntheticAnalysis(spec).analyze(Program, alg)

    for (name, alg) <- algorithms do
        property(s"$name solves every synthetic analysis to a fixpoint") {
            check(forAll(specs(monotone = false)) { spec =>
                val problems = Fixpoint.violations(solve(spec, alg))
                problems.isEmpty :| problems.mkString("\n")
            })
        }

        // a solver that analyzed a component without `Solver.analyzeComponent` would not count it
        property(s"$name counts every analysis of a component as an iteration") {
            check(forAll(specs(monotone = false)) { spec =>
                val anl = SyntheticAnalysis(spec)
                val solver = anl.analyze(Program, alg)
                (solver.iterations == anl.analyses && solver.metrics.contains(Metric("iterations", anl.analyses.toDouble))) :|
                    s"${anl.analyses} analyses of components, but ${solver.iterations} iterations and the metrics ${solver.metrics}"
            })
        }

        if alg != FIFOWorklistAlgorithm then
            property(s"$name computes the same solution as FIFO for every monotone synthetic analysis") {
                check(forAll(specs(monotone = true)) { spec =>
                    val differences = Solution.differences(name, Solution(solve(spec, alg)), "FIFO", Solution(solve(spec, FIFOWorklistAlgorithm)))
                    differences.isEmpty :| differences.mkString("\n")
                })
            }

        property(s"$name leaves out the components that are no longer spawned, and the dependencies that only these wrote") {
            val anl = AbandoningAnalysis()
            val solver = anl.analyze(Program, alg)
            assert(Fixpoint.violations(solver).isEmpty)
            assert(Solution(solver) == Solution(anl.analyze(Program, FIFOWorklistAlgorithm)))
            assert(solver.components.contains(anl.Component.Sub(1)) && !solver.components.contains(anl.Component.Sub(0)))
            assert(solver.dependencies.contains(anl.Result(1)) && !solver.dependencies.contains(anl.Result(0)))
        }

/**
 * An analysis in which the initial component stops spawning a component once a dependency changes (as a component with a store spawns other
 * components when the store grows), after which a dependency that the latter read changes too. The component that it spawns instead subsumes it, but
 * writes another result, so the result of the former is no longer a dependency of the solution. (The synthetic analyses are similar, but their
 * components write the same result at any level.)
 */
class AbandoningAnalysis extends Analysis[Expression]:
    enum Component:
        case Main
        case Sub(n: Int)
        case Writer
    def initialComponent(prg: Expression): Component = Component.Main

    sealed trait Dependency extends Analysis.Dependency:
        type Value = Set[Int]
        given lattice: Lattice[Set[Int]] = Synthetic.setLattice
    case class Global(name: String) extends Dependency
    case class Result(n: Int) extends Dependency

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
