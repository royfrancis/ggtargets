test_that("generation order differs from alphabetical and depth-first order", {
  # a -> c, b -> c, a -> d: alphabetical would be a,b,c,d; depth-first from
  # a would visit a,c,... before b. The true generation order is a,b,d,c:
  # d reaches indegree 0 while processing a (gen0), before c reaches
  # indegree 0 while processing b, so d is queued ahead of c for gen1.
  # Cross-checked against networkx.topological_sort() directly.
  edges <- data.frame(from = c("a", "b", "a"), to = c("c", "c", "d"))
  nodes <- c("a", "b", "c", "d")
  expect_identical(metro_order(nodes, edges), c("a", "b", "d", "c"))
})

test_that("node insertion order breaks ties among indegree-0 nodes", {
  edges <- data.frame(from = character(0), to = character(0))
  expect_identical(metro_order(c("z", "a", "m"), edges), c("z", "a", "m"))
  expect_identical(metro_order(c("m", "a", "z"), edges), c("m", "a", "z"))
})

test_that("edge insertion order breaks ties among a node's children", {
  # a has children b and c, both freed in the same generation; the order
  # they enter that generation follows edge-table order, not node order.
  edges <- data.frame(from = c("a", "a"), to = c("c", "b"))
  nodes <- c("a", "b", "c")
  expect_identical(metro_order(nodes, edges), c("a", "c", "b"))

  edges2 <- data.frame(from = c("a", "a"), to = c("b", "c"))
  expect_identical(metro_order(nodes, edges2), c("a", "b", "c"))
})

test_that("isolated nodes and single-node graphs get a row each", {
  edges <- data.frame(from = character(0), to = character(0))
  expect_identical(metro_order(c("x", "y", "z"), edges), c("x", "y", "z"))
  expect_identical(metro_order("only", edges), "only")
})

test_that("a group keeps its nodes together where the graph allows it", {
  # a, b, c, d are all roots; without a group they stay in insertion order
  nodes <- c("a", "b", "c", "d")
  edges <- data.frame(from = character(0), to = character(0))
  expect_identical(metro_order(nodes, edges), nodes)
  # b and d are one group, a and c another: there is no edge between the
  # groups, so they are placed one after the other, in the order they first
  # appear, each whole
  expect_identical(
    metro_order(nodes, edges, group = c("y", "x", "y", "x")),
    c("a", "c", "b", "d")
  )
})

test_that("a group never breaks the topological order", {
  # c needs a and b; d needs only c. Group x (a, d) wants to be together,
  # but d can't come before c
  edges <- data.frame(from = c("a", "b", "c"), to = c("c", "c", "d"))
  nodes <- c("a", "b", "c", "d")
  order <- metro_order(nodes, edges, group = c("x", "y", "y", "x"))
  expect_setequal(order, nodes)
  expect_true(match("a", order) < match("c", order))
  expect_true(match("b", order) < match("c", order))
  expect_true(match("c", order) < match("d", order))
})

test_that("with no group values, or one group, the order is the default one", {
  edges <- data.frame(from = c("a", "b", "a", "d"), to = c("c", "c", "d", "e"))
  nodes <- c("a", "b", "c", "d", "e")
  default <- metro_order(nodes, edges)
  expect_identical(metro_order(nodes, edges, group = rep(NA_character_, 5)), default)
  expect_identical(metro_order(nodes, edges, group = rep("g", 5)), default)
})

test_that("a node in no group (NA) gets no preference", {
  nodes <- c("a", "b", "c")
  edges <- data.frame(from = character(0), to = character(0))
  expect_identical(
    metro_order(nodes, edges, group = c("x", NA, "x")),
    c("a", "c", "b")
  )
  expect_identical(
    metro_order(nodes, edges, group = c(NA, "x", NA)),
    nodes
  )
})

test_that("a grouped order is a valid topological order of random DAGs", {
  withr::local_seed(11)
  for (i in 1:25) {
    n <- sample(5:20, 1)
    nodes <- paste0("n", seq_len(n))
    edges <- do.call(
      rbind,
      lapply(2:n, function(j) {
        k <- sample(seq_len(j - 1), min(j - 1, sample(1:3, 1)))
        data.frame(from = nodes[k], to = nodes[j])
      })
    )
    group <- sample(c("x", "y", "z", NA), n, replace = TRUE)
    order <- metro_order(nodes, edges, group = group)
    expect_setequal(order, nodes)
    expect_length(order, n)
    expect_true(all(match(edges$from, order) < match(edges$to, order)))
  }
})

test_that("a group is kept whole whenever the graph of the groups allows it", {
  # a1 and a2 are group A, b1 is group B; both a1 and b1 feed a2. Taking the
  # first ready node would place a1, b1, a2 and split A, but b1, a1, a2 is as
  # good an order, and keeps A together
  nodes <- c("a1", "b1", "a2")
  edges <- data.frame(from = c("a1", "b1"), to = c("a2", "a2"))
  expect_identical(metro_order(nodes, edges), c("a1", "b1", "a2"))
  expect_identical(
    metro_order(nodes, edges, group = c("A", "B", "A")),
    c("b1", "a1", "a2")
  )
})

test_that("with a cycle between groups, a group is kept whole where it can be", {
  # A -> B -> A: no order has both whole. B is whole here, whatever else
  edges <- data.frame(from = c("a1", "b1", "b2"), to = c("b1", "b2", "a2"))
  nodes <- c("a1", "b1", "b2", "a2")
  order <- metro_order(nodes, edges, group = c("A", "B", "B", "A"))
  expect_identical(order, c("a1", "b1", "b2", "a2"))
  expect_identical(diff(match(c("b1", "b2"), order)), 1L)
})

test_that("with a cycle between groups, the fallback keeps the last group going", {
  # a1 -> b1 -> a2 is a cycle between A and B. Without a group, the order is
  # a1 x a3 b1 a2; the fallback takes a3 (group A, like the node just placed)
  # before x, which has no group
  nodes <- c("a1", "x", "a3", "b1", "a2")
  edges <- data.frame(from = c("a1", "b1"), to = c("b1", "a2"))
  expect_identical(metro_order(nodes, edges), c("a1", "x", "a3", "b1", "a2"))
  expect_identical(
    metro_order(nodes, edges, group = c("A", "X", "A", "B", "A")),
    c("a1", "a3", "x", "b1", "a2")
  )
})
