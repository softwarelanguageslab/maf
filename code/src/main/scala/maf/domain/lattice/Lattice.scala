package maf.domain.lattice

import maf.domain.*
import maf.util.{Monoid, Show}

/** Error raised when trying to construct the top element of a lattice which doesn't have one */
object LatticeTopUndefined extends MAFException

/** A lattice typeclass. It is actually a join-semi lattice as it only need a join operation and a bottom element */
trait Lattice[L] extends PartialOrdering[L] with Show[L]:

    /** A lattice has a bottom element */
    def bottom: L
    def isBottom(x: L): Boolean = x == bottom

    /** A lattice has a top element (might be undefined) */
    def top: L

    /**
     * Elements of the lattice can be joined together
     * @note
     *   Note that the second parameter of join is "by name", which means this parameter is evaluated upon _every_ use. This has two consequences: (1)
     *   the computation of `y` may be performed multiple times, and (2) the computation of `y` may not be performed at all, in which case possible
     *   side effects that would be performed are lost.
     */
    def join(x: L, y: => L): L

    /** Joining multiple elements */
    def join(seq: Iterable[L]): L = seq.foldLeft(bottom)((acc, elm) => join(acc, elm))

    /** Subsumption between two elements can be checked */
    def subsumes(x: L, y: => L): Boolean

    /** Equality check, returning an abstract result */
    def eql[B: BoolLattice](x: L, y: L): B

    /** For PartialOrdering[L]: a lattice has a partial order, defined by subsumes... */
    final def lteq(x: L, y: L): Boolean = subsumes(y, x)

    /** Computes the number of levels upto the current value */
    def level(v: L): Int
    /** Computes the number of levels to the top value if one exists,
        otherwise Int.MAX_INT is returned */
    def levelToTop(v: L): Int =
        try level(top) - level(v)
        catch { case _ => Int.MaxValue }

    /** ...and elements of the lattice can be compared */
    final def tryCompare(x: L, y: L): Option[Int] = (subsumes(x, y), subsumes(y, x)) match
        case (true, true)   => Some(0) // x >= y and y >= x => x = y
        case (true, false)  => Some(1) // x >= y and x != y
        case (false, true)  => Some(-1) // y >= x and x != y
        case (false, false) => None // not comparable

object Lattice:
    def apply[L: Lattice]: Lattice[L] = implicitly

    class SetLattice[A: Show] extends Lattice[Set[A]]:
        def show(x: Set[A]): String = "{" ++ x.map(Show[A].show).mkString(",") ++ "}"
        def top = throw LatticeTopUndefined
        def bottom: Set[A] = Set.empty
        def join(x: Set[A], y: => Set[A]): Set[A] = x.union(y)
        def subsumes(x: Set[A], y: => Set[A]): Boolean = y.subsetOf(x)
        def eql[B: BoolLattice](x: Set[A], y: Set[A]) = ???
        def ceq(x: Set[A], y: => Set[A]): Boolean = x == y
        def level(v: Set[A]): Int = v.size // the number of levels is the amount of elements in the size

    implicit def setLattice[A: Show]: Lattice[Set[A]] = new SetLattice[A]

    /**
     * Sets ordered by subsumption, given an order on their elements: a set subsumes another one if one of its elements subsumes each of the elements of
     * the other. Joining two sets keeps the elements of their union that no other element of it strictly subsumes, so that the join is commutative,
     * and joining a set that consists of such maximal elements with a set that it subsumes gives the former.
     */
    class SubsumptionSetLattice[A](elementSubsumes: (A, A) => Boolean) extends Lattice[Set[A]]:
        def show(x: Set[A]): String = x.mkString("{", ",", "}")
        def top = throw LatticeTopUndefined
        def bottom: Set[A] = Set.empty
        def join(x: Set[A], y: => Set[A]): Set[A] = reduce(x ++ y)
        /** Removes the elements of `x` that another element of `x` strictly subsumes, which gives the join of `x` with bottom. */
        def reduce(x: Set[A]): Set[A] = x.filterNot(a => x.exists(b => b != a && elementSubsumes(b, a) && !elementSubsumes(a, b)))
        // (checking for equality first is faster when the elements share their parts)
        def subsumes(x: Set[A], y: => Set[A]): Boolean = y.forall(b => x.exists(a => a == b || elementSubsumes(a, b)))
        def eql[B: BoolLattice](x: Set[A], y: Set[A]) = ???
        def level(v: Set[A]): Int = v.size

    implicit object UnitLattice extends Lattice[Unit]:
        def show(v: Unit): String = "()"
        def top = throw LatticeTopUndefined
        def bottom = ()
        def join(x: Unit, y: => Unit): Unit = ()
        def subsumes(x: Unit, y: => Unit): Boolean = true
        def eql[B: BoolLattice](x: Unit, y: Unit): B = BoolLattice[B].inject(true)
        def level(v: Unit): Int = 1

    /** Monoid with join as append and bottom as zero. */
    implicit def latticeMonoid[L: Lattice]: Monoid[L] = new Monoid[L]:
        def append(x: L, y: => L): L = Lattice[L].join(x, y)
        def zero: L = Lattice[L].bottom

    def foldMapL[X, L: Lattice](xs: Iterable[X], f: X => L): L =
        if xs.isEmpty then Lattice[L].bottom
        else Lattice[L].join(f(xs.head), foldMapL(xs.tail, f))

// TODO: move this to somewhere else
trait MaybeEq[A]:
    def apply[B: BoolLattice](a1: A, a2: A): B
