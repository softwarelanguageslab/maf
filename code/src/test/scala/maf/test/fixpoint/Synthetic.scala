package maf.test.fixpoint

import org.scalacheck.{Gen, Shrink}

import maf.analysis.Analysis
import maf.domain.lattice.Lattice
import maf.syntax.{Expression, Position}

/**
 * Synthetic analyses, which ScalaCheck generates at random (see `Synthetic.specs`) to check the fixpoint algorithms on many kinds of analyses.
 *
 * A synthetic analysis is given by a list of bodies (see `Spec`): small programs that spawn components, and read and write dependencies, of which the
 * values are sets of numbers. The analysis of a component runs its body, and accumulates the numbers that it adds and reads in an accumulator, which
 * it writes. A component is a body at a level: a body spawns (or "calls") another one at level 0, or at the size of a dependency, so that it spawns
 * it at a higher level when the dependency grows (as an analysis of a component with a store spawns other components when the store grows), and stops
 * spawning it at the lower level. A body can guard blocks with its level, and with whether a dependency contains a number.
 */
object Synthetic:

    /** The values of the dependencies are sets of the numbers from 0 until `Numbers`. */
    val Numbers: Int = 6

    /** The number of global dependencies. */
    val Globals: Int = 4

    /** The lattice of the values of the dependencies. */
    val setLattice: Lattice[Set[Int]] = Lattice.setLattice(using _.toString)

    /** A component of a synthetic analysis: the body with index `body`, at level `level`. */
    case class Component(body: Int, level: Int):
        override def toString: String = s"c$body@$level"

    /** The dependencies of the synthetic analyses, of which the values are sets of numbers. */
    sealed trait Dependency extends Analysis.Dependency:
        type Value = Set[Int]
        given lattice: Lattice[Set[Int]] = setLattice

    /** A global dependency, which any component can read and write. */
    case class Global(index: Int) extends Dependency:
        override def toString: String = s"g$index"

    /** The result of a body, which its components write (at any level), and which the components that call it read. */
    case class Result(body: Int) extends Dependency:
        override def toString: String = s"r$body"

    /** An instruction of a body. */
    enum Instr:

        /** Adds `n` to the accumulator. */
        case Add(n: Int)

        /** Adds the value of the global `g` to the accumulator. */
        case Read(g: Int)

        /**
         * Writes the accumulator, with `shift` added to its numbers (modulo `Numbers`), into the global `g`, or into the result of the body if
         * `None`.
         */
        case Write(g: Option[Int], shift: Int)

        /**
         * Spawns the body `body` at level 0, or at the size of the global `levelBy`, and adds the result of the body to the accumulator if `read`.
         */
        case Call(body: Int, levelBy: Option[Int], read: Boolean)

        /** Runs `block` if the global `g` contains `n`. */
        case When(g: Int, n: Int, block: List[Instr])

        /** Runs `block` if the global `g` does not contain `n`: the analysis is then not monotone. */
        case Unless(g: Int, n: Int, block: List[Instr])

        /** Runs `block` if the level of the component is at least `level`. */
        case AtLevel(level: Int, block: List[Instr])

        override def toString: String = this match
            case Add(n)                    => s"add $n"
            case Read(g)                   => s"read g$g"
            case Write(g, shift)           => g.fold("return")(g => s"write g$g") + (if shift == 0 then "" else s" +$shift")
            case Call(body, levelBy, read) => s"${if read then "call" else "spawn"} c$body" + levelBy.fold("")(g => s" at |g$g|")
            case When(g, n, block)         => s"if $n ∈ g$g { ${block.mkString("; ")} }"
            case Unless(g, n, block)       => s"if $n ∉ g$g { ${block.mkString("; ")} }"
            case AtLevel(level, block)     => s"if level ≥ $level { ${block.mkString("; ")} }"

    /** The bodies of a synthetic analysis, of which the first one is the one of the initial component (at level 0). */
    case class Spec(bodies: Vector[List[Instr]]):
        override def toString: String = bodies.zipWithIndex.map((body, i) => s"c$i: ${body.mkString("; ")}").mkString("\n", "\n", "\n")

    /** The program of the synthetic analyses, which ignore it: their bodies define their components. */
    object Program extends Expression:
        def pos: Option[Position] = None

    /**
     * The synthetic analysis with the bodies of `spec`, which counts its analyses of components (see `analyses`): a test therefore uses a new one for
     * every solver.
     */
    class SyntheticAnalysis(spec: Spec) extends Analysis[Expression]:
        type Component = Synthetic.Component
        type Dependency = Synthetic.Dependency
        def initialComponent(prg: Expression): Component = Component(0, 0)

        /** The number of analyses of components so far. */
        var analyses: Int = 0

        def analyzeComponent(cmp: Component, state: AnalysisState): Unit =
            analyses += 1
            var acc: Set[Int] = Set.empty
            def global(g: Int): Set[Int] = state.get(Global(g))
            def run(instrs: List[Instr]): Unit = instrs.foreach {
                case Instr.Add(n)  => acc += n
                case Instr.Read(g) => acc ++= global(g)
                case Instr.Write(g, shift) =>
                    val dep: Dependency = g.fold(Result(cmp.body))(Global(_))
                    state.set(dep, acc.map(n => (n + shift) % Numbers))
                case Instr.Call(body, levelBy, read) =>
                    state.spawn(Component(body, levelBy.fold(0)(global(_).size)))
                    if read then acc ++= state.get(Result(body))
                case Instr.When(g, n, block)     => if global(g).contains(n) then run(block)
                case Instr.Unless(g, n, block)   => if !global(g).contains(n) then run(block)
                case Instr.AtLevel(level, block) => if cmp.level >= level then run(block)
            }
            run(spec.bodies(cmp.body))

    /**
     * Generates the bodies of synthetic analyses, which are monotone if `monotone` (i.e., without `Unless`): a component then spawns, reads and
     * writes more (or the same) when the values of the dependencies that it reads grow, but for the components that it spawns at the size of a
     * dependency. It spawns the same body at a higher level instead, which spawns, reads and writes more (or the same) too, into the same
     * dependencies (as a body writes the same result at any level). Every fixpoint algorithm therefore computes the same solution (see `Solver`): the
     * values that the components that are no longer spawned wrote are subsumed by the values that the components that are spawned instead write.
     * Without `monotone`, an analysis can stop spawning components and writing dependencies for other reasons, and the fixpoint algorithms can then
     * compute different solutions (as they analyze the components in different orders).
     *
     * The number of bodies grows with the size parameter of ScalaCheck. They can call each other (and themselves), so they can be recursive.
     */
    def specs(monotone: Boolean): Gen[Spec] = Gen.sized { size =>
        for
            n <- Gen.choose(1, 2 + size / 8)
            bodies <- Gen.listOfN(n, body(n, 2, monotone))
            // every body but the first one is called by an earlier one (at a random position), so that every body can be spawned
            calls <- Gen.sequence[List[(Int, Int, Instr)], (Int, Int, Instr)](
              (1 until n).map(i => Gen.zip(Gen.choose(0, i - 1), Gen.choose(0, 8), call(i)))
            )
        yield Spec(calls.foldLeft(bodies.toVector) { case (bodiesSoFar, (caller, position, instr)) =>
            val (before, after) = bodiesSoFar(caller).splitAt(position)
            bodiesSoFar.updated(caller, before ++ (instr :: after))
        })
    }

    private val global: Gen[Int] = Gen.choose(0, Globals - 1)
    private val number: Gen[Int] = Gen.choose(0, Numbers - 1)

    /** Generates a global (half of the time), or `None`. */
    private val globalOrNone: Gen[Option[Int]] = Gen.frequency(1 -> Gen.const(None), 1 -> global.map(Some(_)))

    /** Generates a body that calls the bodies from 0 until `n`, with blocks nested up to `nesting` deep. */
    private def body(n: Int, nesting: Int, monotone: Boolean): Gen[List[Instr]] =
        Gen.choose(1, 8).flatMap(Gen.listOfN(_, instr(n, nesting, monotone)))

    /** Generates a call of the body `body`. */
    private def call(body: Int): Gen[Instr] =
        Gen.zip(globalOrNone, Gen.prob(0.75)).map(Instr.Call(body, _, _))

    private def instr(n: Int, nesting: Int, monotone: Boolean): Gen[Instr] =
        val block = Gen.lzy(body(n, nesting - 1, monotone))
        val nested = if nesting > 0 then 1 else 0
        Gen.frequency(
          2 -> number.map(Instr.Add(_)),
          3 -> global.map(Instr.Read(_)),
          4 -> Gen.zip(globalOrNone, Gen.frequency(1 -> Gen.const(0), 1 -> number)).map(Instr.Write(_, _)),
          4 -> Gen.choose(0, n - 1).flatMap(call),
          2 * nested -> Gen.zip(global, number, block).map(Instr.When(_, _, _)),
          nested -> Gen.zip(Gen.choose(1, Numbers), block).map(Instr.AtLevel(_, _)),
          (if monotone then 0 else nested) -> Gen.zip(global, number, block).map(Instr.Unless(_, _, _))
        )

    /**
     * Shrinks the bodies of a synthetic analysis, by removing bodies (but the first one), instructions, and guards of blocks, and by simplifying
     * instructions. A monotone analysis stays monotone.
     */
    given Shrink[Spec] = Shrink.withLazyList { spec =>
        val fewerBodies = LazyList.from(spec.bodies.indices.reverse.filter(_ > 0)).map(removeBody(spec, _))
        val smallerBodies =
            for
                i <- LazyList.from(spec.bodies.indices)
                body <- shrinkBody(spec.bodies(i))
            yield Spec(spec.bodies.updated(i, body))
        fewerBodies #::: smallerBodies
    }

    /** Removes the body `removed`, and the calls to it. */
    private def removeBody(spec: Spec, removed: Int): Spec =
        def rewrite(instrs: List[Instr]): List[Instr] = instrs.flatMap {
            case Instr.Call(body, levelBy, read) =>
                if body == removed then Nil else List(Instr.Call(if body > removed then body - 1 else body, levelBy, read))
            case Instr.When(g, n, block)     => List(Instr.When(g, n, rewrite(block)))
            case Instr.Unless(g, n, block)   => List(Instr.Unless(g, n, rewrite(block)))
            case Instr.AtLevel(level, block) => List(Instr.AtLevel(level, rewrite(block)))
            case instr                       => List(instr)
        }
        Spec(spec.bodies.patch(removed, Nil, 1).map(rewrite))

    private def shrinkBody(body: List[Instr]): LazyList[List[Instr]] =
        val removals = LazyList.from(body.indices).map(i => body.patch(i, Nil, 1))
        val simplifications =
            for
                i <- LazyList.from(body.indices)
                replacement <- shrinkInstr(body(i))
            yield body.patch(i, replacement, 1)
        removals #::: simplifications

    /**
     * Returns simpler replacements of `instr`: the block of a guard (without the guard), or the guard with a smaller block, or a simpler instruction.
     */
    private def shrinkInstr(instr: Instr): LazyList[List[Instr]] = instr match
        case Instr.When(g, n, block)     => block #:: shrinkBody(block).map(b => List(Instr.When(g, n, b)))
        case Instr.Unless(g, n, block)   => block #:: shrinkBody(block).map(b => List(Instr.Unless(g, n, b)))
        case Instr.AtLevel(level, block) => block #:: shrinkBody(block).map(b => List(Instr.AtLevel(level, b)))
        case Instr.Call(body, levelBy, read) =>
            LazyList.from(levelBy.map(_ => Instr.Call(body, None, read)) ++ Option.when(read)(Instr.Call(body, levelBy, false))).map(List(_))
        case Instr.Write(g, shift) if shift != 0 => LazyList(List(Instr.Write(g, 0)))
        case _                                   => LazyList.empty
