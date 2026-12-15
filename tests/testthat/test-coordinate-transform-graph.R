# The coordinate-transform graph (coordinate-transform-graph.R): building the graph
# with auto-added inverse edges, shortest-path resolution, ambiguity / no-path /
# unknown-system errors, and end-to-end ctBetween.
# library(testthat); library(DuckDBSpatial); source("test-coordinate-transform-graph.R")

.two_d <- function(...) list(...)

test_that("coordinateSystem records axis names", {
    cs <- coordinateSystem("global", c("y", "x"))
    expect_s3_class(cs, "CoordinateSystem")
    expect_identical(cs$axes, c("y", "x"))
})

test_that("ctGraph adds a reverse edge and ctPath traverses it", {
    g <- ctGraph(
        list(list(input = "a", output = "b", transform = ctScale(c(2, 4)))),
        systems = list(a = c("y", "x"), b = c("y", "x")))
    # forward: the edge transform
    fwd <- ctPath(g, "a", "b")
    expect_equal(ctApply(fwd, rbind(c(1, 1)), c("y", "x"), c("y", "x")),
                 rbind(c(2, 4)))
    # backward: the auto-added inverse edge (1/scale)
    back <- ctPath(g, "b", "a")
    expect_equal(ctApply(back, rbind(c(2, 4)), c("y", "x"), c("y", "x")),
                 rbind(c(1, 1)))
})

test_that("ctPath returns identity for the same system", {
    g <- ctGraph(list(list(input = "a", output = "b", transform = ctIdentity())),
                 systems = list(a = c("y", "x"), b = c("y", "x")))
    expect_identical(ctPath(g, "a", "a")$type, "identity")
})

test_that("ctPath errors on unknown systems and missing paths", {
    g <- ctGraph(list(list(input = "a", output = "b", transform = ctIdentity())),
                 systems = list(a = c("y", "x"), b = c("y", "x"), c = c("y", "x")))
    expect_error(ctPath(g, "nope", "b"), "unknown coordinate system")
    expect_error(ctPath(g, "a", "nope"), "unknown coordinate system")
    expect_error(ctPath(g, "a", "c"), "no coordinate-transform path")  # c isolated
})

test_that("ctPath errors when two shortest paths tie (ambiguous)", {
    # diamond: a->m1->b and a->m2->b are both length 2
    g <- ctGraph(list(
        list(input = "a", output = "m1", transform = ctIdentity()),
        list(input = "a", output = "m2", transform = ctIdentity()),
        list(input = "m1", output = "b", transform = ctIdentity()),
        list(input = "m2", output = "b", transform = ctIdentity())))
    expect_error(ctPath(g, "a", "b"), "ambiguous")
})

test_that("ctPath picks the one shortest path and counts the ties exactly", {
    # a->b direct, a->m->b, and a second parallel a->b edge: two shortest paths
    g <- ctGraph(list(
        list(input = "a", output = "b", transform = ctTranslation(c(1, 0))),
        list(input = "a", output = "m", transform = ctTranslation(c(2, 0))),
        list(input = "m", output = "b", transform = ctTranslation(c(3, 0)))))
    expect_identical(ctPath(g, "a", "b")$translation, c(1, 0))
    g2 <- ctGraph(list(
        list(input = "a", output = "b", transform = ctTranslation(c(1, 0))),
        list(input = "a", output = "b", transform = ctTranslation(c(5, 0)))))
    expect_error(ctPath(g2, "a", "b"), "2 shortest paths tie")
    # a directed edge (a dimension-changing affine has no inverse) is one way only
    g3 <- ctGraph(list(list(input = "a", output = "b",
                            transform = ctAffine(rbind(c(1, 0, 0, 0), c(0, 1, 0, 0))))))
    expect_s3_class(ctPath(g3, "a", "b"), "CoordinateTransform")
    expect_error(ctPath(g3, "b", "a"), "no coordinate-transform path")
    # of two ways to reach c, the shorter one wins and is not a tie
    g4 <- ctGraph(list(
        list(input = "a", output = "b", transform = ctTranslation(c(1, 0))),
        list(input = "b", output = "c", transform = ctTranslation(c(10, 0))),
        list(input = "a", output = "x", transform = ctTranslation(c(2, 0))),
        list(input = "x", output = "y", transform = ctTranslation(c(3, 0))),
        list(input = "y", output = "c", transform = ctTranslation(c(4, 0)))))
    expect_equal(ctApply(ctPath(g4, "a", "c"), rbind(c(0, 0)), c("x", "y"), c("x", "y")),
                 rbind(c(11, 0)))
})

test_that("ctPath on a dense graph does not list every simple path", {
    # 14 nodes joined pairwise: millions of simple paths, one shortest (the edge itself)
    n <- 14L
    pairs <- t(utils::combn(n, 2L))
    edges <- lapply(seq_len(nrow(pairs)), function(k)
        list(input = paste0("s", pairs[k, 1L]), output = paste0("s", pairs[k, 2L]),
             transform = ctTranslation(c(k, 0))))
    g <- ctGraph(edges)
    elapsed <- system.time(tf <- ctPath(g, "s1", "s14"))[["elapsed"]]
    k <- which(pairs[, 1L] == 1L & pairs[, 2L] == n)
    expect_identical(tf$translation, c(k, 0))
    expect_lt(elapsed, 5)
})

test_that("ctBetween composes a multi-hop path", {
    g <- ctGraph(list(
        list(input = "a", output = "m", transform = ctScale(c(2, 2))),
        list(input = "m", output = "b", transform = ctTranslation(c(10, 20)))),
        systems = list(a = c("y", "x"), m = c("y", "x"), b = c("y", "x")))
    # scale first, then translate: (1,1) -> (2,2) -> (12,22)
    expect_equal(ctBetween(g, "a", "b", rbind(c(1, 1))), rbind(c(12, 22)))
})
