package org.lemon.advent.lib.graph

import org.lemon.advent.lib.*

import scala.annotation.{tailrec, targetName}
import scala.collection.immutable.Queue

/** Performs an A* search of the graph from any of the `starts`, returning
  * the shortest path from one of them to the closest end. When `heuristic` always returns zero,
  * this is equivalent to Dijkstra's search.
  *
  * @param adjacency function to return edges for a given node
  * @param heuristic function estimating the remaining cost from a node to the goal (must be admissible)
  * @param starts the start nodes
  * @param ends function to check if a node is an ending node
  * @return the shortest path from any start to the closest end, or empty if no end is reachable
  * @tparam N the node type
  */
def pathFind[N](
    adjacency: N => IterableOnce[(N, Long)],
    heuristic: N => Long,
    starts: Iterable[N],
    ends: N => Boolean,
): Option[Path[N]] =
  @tailrec
  def unwind(best: Map[N, (Long, N)], node: N, path: List[N]): Vector[N] =
    val parent = best(node)._2
    if parent == node then (node :: path).toVector else unwind(best, parent, node :: path)

  @tailrec
  def search(queue: MinQueue[Long, (Long, N)], best: Map[N, (Long, N)]): Option[Path[N]] =
    queue.dequeue match
      case None => None
      case Some((_, (cost, node), rest)) if cost > best(node)._1 => search(rest, best)
      case Some((_, (cost, node), _)) if ends(node) => Some(Path(unwind(best, node, Nil), cost))
      case Some((_, (cost, node), rest)) =>
        val (nextQueue, nextBest) = adjacency(node).iterator.foldLeft((rest, best)) {
          case (acc @ (queue, best), (next, dist)) =>
            val nextCost = cost + dist
            if best.get(next).exists(_._1 <= nextCost) then acc
            else (queue.enqueue(nextCost + heuristic(next), (nextCost, next)), best.updated(next, (nextCost, node)))
        }
        search(nextQueue, nextBest)

  val queue = starts.foldLeft(MinQueue.empty[Long, (Long, N)])((queue, start) =>
    queue.enqueue(heuristic(start), (0L, start))
  )
  search(queue, starts.iterator.map(start => start -> (0L, start)).toMap)

/** Performs an A* search of the graph from `start`, returning
  * the shortest path to the closest end. When `heuristic` always returns zero,
  * this is equivalent to Dijkstra's search.
  *
  * @param adjacency function to return edges for a given node
  * @param heuristic function estimating the remaining cost from a node to the goal (must be admissible)
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return the shortest path from `start` to the closest end, or empty if no end is reachable
  * @tparam N the node type
  */
def pathFind[N](
    adjacency: N => IterableOnce[(N, Long)],
    heuristic: N => Long,
    start: N,
    ends: N => Boolean,
): Option[Path[N]] =
  pathFind(adjacency, heuristic, Seq(start), ends)

/** Performs an A* search of the graph from `start` to `end`, returning
  * the shortest path between them.
  *
  * @param adjacency function to return edges for a given node
  * @param heuristic function estimating the remaining cost from a node to the goal (must be admissible)
  * @param start the start node
  * @param end the end node
  * @return the shortest path between `start` and `end`, or empty if no path exists
  * @tparam N the node type
  */
def pathFind[N](
    adjacency: N => IterableOnce[(N, Long)],
    heuristic: N => Long,
    start: N,
    end: N,
): Option[Path[N]] =
  pathFind(adjacency, heuristic, start, end == _)

/** Performs an A* search of the graph from `start`, returning
  * the shortest path to the closest end. The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param heuristic function estimating the remaining cost from a node to the goal (must be admissible)
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return the shortest path from `start` to the closest end, or empty if no end is reachable
  * @tparam N the node type
  */
@targetName("unitPathFind")
def pathFind[N](
    adjacency: N => IterableOnce[N],
    heuristic: N => Long,
    start: N,
    ends: N => Boolean,
): Option[Path[N]] =
  pathFind(unitAdjacency(adjacency), heuristic, start, ends)

/** Performs an A* search of the graph from `start` to `end`, returning
  * the shortest path between them. The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param heuristic function estimating the remaining cost from a node to the goal (must be admissible)
  * @param start the start node
  * @param end the end node
  * @return the shortest path between `start` and `end`, or empty if no path exists
  * @tparam N the node type
  */
@targetName("unitPathFind")
def pathFind[N](adjacency: N => IterableOnce[N], heuristic: N => Long, start: N, end: N): Option[Path[N]] =
  pathFind(adjacency, heuristic, start, end == _)

/** Performs a Dijkstra's search of the graph from `start`, returning
  * the shortest path to the closest end.
  *
  * @param adjacency function to return edges for a given node
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return the shortest path from `start` to the closest end, or empty if no end is reachable
  * @tparam N the node type
  */
def pathFind[N](adjacency: N => IterableOnce[(N, Long)], start: N, ends: N => Boolean): Option[Path[N]] =
  pathFind(adjacency, _ => 0L, start, ends)

/** Performs a Dijkstra's search of the graph from `start` to `end`, returning
  * the shortest path between them.
  *
  * @param adjacency function to return edges for a given node
  * @param start the start node
  * @param end the end node
  * @return the shortest path between `start` and `end`, or empty if no path exists
  * @tparam N the node type
  */
def pathFind[N](adjacency: N => IterableOnce[(N, Long)], start: N, end: N): Option[Path[N]] =
  pathFind(adjacency, start, end == _)

/** Performs a breadth first search of the graph from `start`, returning
  * the shortest path to the closest end. The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return the shortest path from `start` to the closest end, or empty if no end is reachable
  * @tparam N the node type
  */
@targetName("unitPathFind")
def pathFind[N](adjacency: N => IterableOnce[N], start: N, ends: N => Boolean): Option[Path[N]] =
  @tailrec
  def unwind(parents: Map[N, N], node: N, path: List[N]): Vector[N] =
    val parent = parents(node)
    if parent == node then (node :: path).toVector else unwind(parents, parent, node :: path)

  @tailrec
  def search(queue: Queue[N], parents: Map[N, N]): Option[Path[N]] =
    queue.dequeueOption match
      case None => None
      case Some((node, _)) if ends(node) =>
        val path = unwind(parents, node, Nil)
        Some(Path(path, path.size - 1))
      case Some((node, rest)) =>
        val (nextQueue, nextParents) = adjacency(node).iterator.foldLeft((rest, parents)) {
          case (acc @ (queue, parents), next) =>
            if parents.contains(next) then acc else (queue.enqueue(next), parents.updated(next, node))
        }
        search(nextQueue, nextParents)

  search(Queue(start), Map(start -> start))

/** Performs a breadth first search of the graph from `start` to `end`, returning
  * the shortest path between them. The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param start the start node
  * @param end the end node
  * @return the shortest path between `start` and `end`, or empty if no path exists
  * @tparam N the node type
  */
@targetName("unitPathFind")
def pathFind[N](adjacency: N => IterableOnce[N], start: N, end: N): Option[Path[N]] =
  pathFind(adjacency, start, end == _)

/** Finds all shortest paths in the graph from `start` to the closest ends. Edge weights must be positive.
  *
  * @param adjacency function to return edges for a given node
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return every shortest path from `start` to an end at the shortest distance
  * @tparam N the node type
  */
def allShortestPaths[N](
    adjacency: N => IterableOnce[(N, Long)],
    start: N,
    ends: N => Boolean,
): Set[Path[N]] =
  // dijkstra that remembers every equally cheap parent of each node, stopping once past the closest end
  case class Search(best: Map[N, (Long, Set[N])], shortest: Option[Long], endsFound: Set[N])

  @tailrec
  def search(queue: MinQueue[Long, N], state: Search): Search =
    queue.dequeue match
      case Some((cost, node, rest)) if state.shortest.forall(cost <= _) =>
        if cost > state.best(node)._1 then search(rest, state)
        else if ends(node) then search(rest, state.copy(shortest = Some(cost), endsFound = state.endsFound + node))
        else
          val (nextQueue, nextState) = adjacency(node).iterator.foldLeft((rest, state)) {
            case (acc @ (queue, state), (next, dist)) =>
              val nextCost = cost + dist
              state.best.get(next) match
                case Some((known, _)) if nextCost > known => acc
                case Some((known, parents)) if nextCost == known =>
                  (queue, state.copy(best = state.best.updated(next, (known, parents + node))))
                case _ =>
                  (queue.enqueue(nextCost, next), state.copy(best = state.best.updated(next, (nextCost, Set(node)))))
          }
          search(nextQueue, nextState)
      case _ => state

  val result = search(MinQueue(0L, start), Search(Map(start -> (0L, Set.empty)), None, Set.empty))

  @tailrec
  def unwindAll(stack: List[(N, List[N])], paths: Set[Vector[N]]): Set[Vector[N]] = stack match
    case Nil => paths
    case (node, suffix) :: rest if node == start => unwindAll(rest, paths + (node :: suffix).toVector)
    case (node, suffix) :: rest =>
      unwindAll(result.best(node)._2.foldLeft(rest)((stack, parent) => (parent, node :: suffix) :: stack), paths)

  result.shortest match
    case Some(distance) => unwindAll(result.endsFound.toList.map((_, List.empty[N])), Set.empty).map(Path(_, distance))
    case None => Set.empty

/** Finds all shortest paths in the graph from `start` to the closest ends.
  * The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param start the start node
  * @param ends function to check if a node is an ending node
  * @return every shortest path from `start` to an end at the shortest distance
  * @tparam N the node type
  */
@targetName("unitAllShortestPaths")
def allShortestPaths[N](adjacency: N => IterableOnce[N], start: N, ends: N => Boolean): Set[Path[N]] =
  allShortestPaths(unitAdjacency(adjacency), start, ends)

/** Finds all shortest paths in the graph from `start` to `end`.
  * The distance between each node is assumed to be one.
  *
  * @param adjacency function to return edges for a given node, all with distance one
  * @param start the start node
  * @param end the end node
  * @return every shortest path from `start` to `end`
  * @tparam N the node type
  */
@targetName("unitAllShortestPaths")
def allShortestPaths[N](adjacency: N => IterableOnce[N], start: N, end: N): Set[Path[N]] =
  allShortestPaths(adjacency, start, end == _)
