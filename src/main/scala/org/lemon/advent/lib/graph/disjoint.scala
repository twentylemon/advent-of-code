package org.lemon.advent.lib.graph

import scala.annotation.tailrec
import scala.collection.AbstractIterable

object DisjointSet:
  /** Creates a disjoint set with each element in a component of its own.
    *
    * @param elements the elements of the set
    * @return a disjoint set of single element components
    */
  def apply[A](elements: IterableOnce[A]): DisjointSet[A] =
    val parent = elements.iterator.map(a => a -> a).toMap
    new DisjointSet(parent, Map.empty, parent.size)

  /** @return a disjoint set with no elements */
  def empty[A]: DisjointSet[A] = new DisjointSet(Map.empty, Map.empty, 0)

/** A partition of elements into disjoint components, which `union` merges. */
final class DisjointSet[A] private (parent: Map[A, A], rank: Map[A, Int], componentCount: Int):
  /** Merges the components containing two elements.
    *
    * @param a an element of the set
    * @param b an element of the set
    * @return a new disjoint set with a and b in the same component
    */
  def union(a: A, b: A): DisjointSet[A] =
    val nodes = parent ++ Seq(a, b).filterNot(parent.contains).map(x => x -> x)
    val count = componentCount + nodes.size - parent.size
    val rootA = find(a)
    val rootB = find(b)
    if rootA == rootB then if count == componentCount then this else new DisjointSet(nodes, rank, count)
    else
      val rankA = rank.getOrElse(rootA, 0)
      val rankB = rank.getOrElse(rootB, 0)
      if rankA < rankB then new DisjointSet(nodes.updated(rootA, rootB), rank, count - 1)
      else if rankA > rankB then new DisjointSet(nodes.updated(rootB, rootA), rank, count - 1)
      else new DisjointSet(nodes.updated(rootB, rootA), rank.updated(rootA, rankA + 1), count - 1)

  /** Returns whether two elements are in the same component. Elements not yet in the set are disjoint
    * from all other elements.
    *
    * @param a an element
    * @param b an element
    * @return true if a and b are in the same component
    */
  def connected(a: A, b: A): Boolean = find(a) == find(b)

  /** @return the components, regrouped on each traversal, with a constant time `size` */
  def components: Iterable[Set[A]] = new AbstractIterable[Set[A]]:
    def iterator = parent.keySet.groupBy(DisjointSet.this.find).valuesIterator
    override def knownSize = componentCount

  @tailrec
  private def find(a: A): A =
    parent.get(a) match
      case Some(p) if p != a => find(p)
      case _ => a
