package org.lemon.advent.lib.graph

import org.lemon.advent.*
import org.lemon.advent.lib.*

import org.scalacheck.*
import org.scalacheck.Prop.*

class PathFindTest extends UnitTest:
  // scaling down the true remaining distance never overestimates, so it is admissible (but maybe not consistent)
  def admissible(graph: Graph, end: Int, scales: Seq[Double]) =
    val toEnd = graph.reversed.distancesFrom(end)
    (node: Int) => toEnd.get(node).map(d => (d * scales(node)).toLong).getOrElse(0L)

  test("pathFind finds the shortest distance") {
    check(forAll(queryGen(minEdgeWeight = 0)) { case Query(graph, start, end) =>
      pathFind(graph.adjacency, start, end).map(_.distance) == graph.distancesFrom(start).get(end)
    })
  }

  test("pathFind returns a path along real edges with the reported distance") {
    check(forAll(queryGen(minEdgeWeight = 0)) { case Query(graph, start, end) =>
      pathFind(graph.adjacency, start, end).forall(found =>
        val edgeCosts =
          found.path.sliding2.map((a, b) => graph.adjacency(a).collect { case (`b`, weight) => weight }.min)
        found.path.head == start && found.at == end && edgeCosts.sum == found.distance
      )
    })
  }

  test("pathFind with an admissible heuristic finds the shortest distance") {
    // 0 -> 1 -> 2 is a detour next to a direct 0 -> 2 edge, and 2 leads on to the end at 3. when the
    // detour is cheaper, but node 1 looks worse to the heuristic than node 2, node 2 is reached by the
    // direct edge first
    val detour =
      for
        weights <- Gen.listOfN(4, Gen.choose(0L, 20L))
        rest <- graphGen(maxSize = 4, maxEdgesPerNode = 1, minEdgeWeight = 0)
      yield Query(
        Graph(4, List((0, 1, weights(0)), (1, 2, weights(1)), (0, 2, weights(2)), (2, 3, weights(3))) ++ rest.edges),
        start = 0,
        end = 3,
      )
    val gen =
      for
        query <- Gen.oneOf(queryGen(minEdgeWeight = 0), detour)
        scales <- Gen.listOfN(query.graph.size, Gen.choose(0.0, 1.0))
      yield (query, scales)
    check(forAll(gen) { case (Query(graph, start, end), scales) =>
      val heuristic = admissible(graph, end, scales)
      pathFind(graph.adjacency, heuristic, start, end).map(_.distance) == graph.distancesFrom(start).get(end)
    })
  }

  test("pathFind from several starts finds the shortest path from any of them") {
    val gen =
      for
        query <- queryGen(minEdgeWeight = 0)
        starts <- Gen.someOf(query.graph.nodes)
        scales <- Gen.listOfN(query.graph.size, Gen.choose(0.0, 1.0))
      yield (query, starts.toSet, scales)
    check(forAll(gen) { case (Query(graph, _, end), starts, scales) =>
      val found = pathFind(graph.adjacency, admissible(graph, end, scales), starts, _ == end)
      val closest = starts.flatMap(graph.distancesFrom(_).get(end)).minOption
      found.map(_.distance) == closest && found.forall(path => starts(path.path.head) && path.at == end)
    })
  }

  test("pathFind to several ends finds the closest one") {
    val gen =
      for
        query <- queryGen(minEdgeWeight = 0)
        ends <- Gen.someOf(query.graph.nodes)
      yield (query, ends.toSet)
    check(forAll(gen) { case (Query(graph, start, _), ends) =>
      val distances = graph.distancesFrom(start)
      val found = pathFind(graph.adjacency, start, ends)
      found.map(_.distance) == ends.flatMap(distances.get).minOption && found.forall(p => ends(p.at))
    })
  }

  test("pathFind with unit adjacency counts the steps") {
    check(forAll(queryGen(maxEdgeWeight = 1)) { case Query(graph, start, end) =>
      pathFind(graph.unitAdjacency, start, end).map(_.distance) == graph.distancesFrom(start).get(end)
    })
  }

  test("pathFind with unit adjacency to several ends counts the steps to the closest one") {
    val gen =
      for
        query <- queryGen(maxEdgeWeight = 1)
        ends <- Gen.someOf(query.graph.nodes)
      yield (query, ends.toSet)
    check(forAll(gen) { case (Query(graph, start, _), ends) =>
      val distances = graph.distancesFrom(start)
      pathFind(graph.unitAdjacency, start, ends).map(_.distance) == ends.flatMap(distances.get).minOption
    })
  }

  test("pathFind with unit adjacency and an admissible heuristic counts the steps") {
    val gen =
      for
        query <- queryGen(maxEdgeWeight = 1)
        scales <- Gen.listOfN(query.graph.size, Gen.choose(0.0, 1.0))
      yield (query, scales)
    check(forAll(gen) { case (Query(graph, start, end), scales) =>
      val heuristic = admissible(graph, end, scales)
      pathFind(graph.unitAdjacency, heuristic, start, _ == end).map(_.distance) == graph.distancesFrom(start).get(end)
    })
  }
