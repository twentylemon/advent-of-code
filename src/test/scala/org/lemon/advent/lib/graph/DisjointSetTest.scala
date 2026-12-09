package org.lemon.advent.lib.graph

import org.lemon.advent.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*
import org.scalacheck.commands.Commands

import scala.util.Try

class DisjointSetTest extends UnitTest:
  object DisjointSetCommands extends Commands:
    type State = Set[Set[Int]]
    final class Sut(var set: DisjointSet[Int])

    val element = Gen.choose(0, 40)
    def contains(state: State, a: Int) = state.exists(_(a))

    override def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]) = true
    override def newSut(state: State) = Sut(DisjointSet(state.flatten))
    override def destroySut(sut: Sut) = ()
    override def initialPreCondition(state: State) = state.forall(_.size == 1)
    override def genInitialState = Gen.containerOf[Set, Int](element).map(_.map(Set(_)))
    override def genCommand(state: State) =
      Gen.oneOf(Gen.zip(element, element).map(Union(_, _)), Gen.zip(element, element).map(Connected(_, _)))

    case class Union(a: Int, b: Int) extends Command:
      type Result = (Set[Set[Int]], Int)
      override def run(sut: Sut) =
        sut.set = sut.set.union(a, b)
        (sut.set.components.toSet, sut.set.components.size)
      override def nextState(state: State) =
        val added = state ++ Set(a, b).filterNot(contains(state, _)).map(Set(_))
        val (groups, rest) = added.partition(group => group(a) || group(b))
        rest + groups.flatten
      override def preCondition(state: State) = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val next = nextState(state)
        result == Try((next, next.size))

    case class Connected(a: Int, b: Int) extends Command:
      type Result = Boolean
      override def run(sut: Sut) = sut.set.connected(a, b)
      override def nextState(state: State) = state
      override def preCondition(state: State) = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        result == Try(a == b || state.exists(group => group(a) && group(b)))

  test("union and connected match a partition of the elements") {
    check(DisjointSetCommands.property())
  }

  test("duplicate elements are ignored") {
    val gen =
      for
        elements <- arbitrary[Set[Int]]
        duplicates <- Gen.someOf(elements)
      yield (elements, duplicates)
    check(forAll(gen) { case (elements, duplicates) =>
      val set = DisjointSet(elements.toList ++ duplicates.toList)
      set.components.toSet == elements.map(Set(_)) && set.components.size == elements.size
    })
  }

  test("empty has no components and connects each element only to itself") {
    check((a: Int, b: Int) =>
      DisjointSet.empty[Int].components.isEmpty && DisjointSet.empty[Int].connected(a, b) == (a == b)
    )
  }
