package org.lemon.advent.lib.graph

/** Static adjacency list. A map of `node => [(neighbour, distance)...]`
  * @tparam N the node type
  */
type WeightedGraph[N] = Map[N, Iterable[(N, Long)]]

/** Static adjacency list. A map of `node => [neighbour...]`. The distances between all
  * nodes is assumed to be one.
  * @tparam N the node type
  */
type UnitGraph[N] = Map[N, Iterable[N]]

/** The path taken by a search algorithm.
  * @param path the path taken
  * @param distance the distance travelled
  * @tparam N the node type
  */
case class Path[N](path: Seq[N], distance: Long):
  def at: N = path.last
