package org.lemon.advent.lib.graph

private def unitAdjacency[N](adjacency: N => IterableOnce[N]): N => Iterator[(N, Long)] =
  node => adjacency(node).iterator.map((_, 1L))
