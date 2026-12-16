library(testthat)
library(assertthat)

skip_if_lite()

# g1 does not have a disease node, so in the result the target EDS should not
# be matched by any query
test_that("monarch_semsim works", {
    suppressWarnings({
        g1 <- monarch_engine() |>
            fetch_nodes(query_ids = "MONDO:0007947") |> # Marfan syndrome
            expand(categories = "biolink:PhenotypicFeature", limit = 5) |>
            activate(nodes) |>
            filter(pcategory == "biolink:PhenotypicFeature") |>
            mutate(source = "g1")

        # MONDO:0007522 EDS classic type
        g2 <- monarch_engine() |>
            fetch_nodes(query_ids = "MONDO:0007522") |> # EDS classic type
            expand(categories = "biolink:PhenotypicFeature", limit = 5) |>
            activate(nodes) |>
            mutate(source = "g2")
    })

    sim <- monarch_semsim(g1, g2)

    # the number of edges in the result should equal the number of nodes in the
    # query graph
    expect_equal(sim |> activate(edges) |> nrow(), g1 |> activate(nodes) |> nrow())
    # the edges subject should be the same as the query graph nodes
    expect_equal(sim |> activate(edges) |> pull(subject) |> sort(), g1 |> activate(nodes) |> pull(id) |> sort())
    # the "biolink:Disease" node in g2 should not be matched by any query
    expect_equal(sum(edges(sim)$object == "MONDO:0007522"), 0)

    # now lets rerun the query, including the reverse and keeping all nodes
    # using jaccard similarity for flavor
    sim <- monarch_semsim(g1, g2, metric = "jaccard_similarity", include_reverse = TRUE, keep_unmatched = TRUE)

    # all query and target nodes will be subjects exactly once in the resulting
    # edges, except the EDS disease node, which shares no ancestor with any
    # query phenotype and so is unmatched
    query_target_node_ids <- c(g1 |> activate(nodes) |> pull(id), g2 |> activate(nodes) |> pull(id))
    matched_ids <- setdiff(query_target_node_ids, "MONDO:0007522")
    expect_equal(sim |> activate(edges) |> pull(subject) |> sort(), matched_ids |> sort())

    # the number of edges in the result should equal the number of matched
    # nodes
    expect_equal(edges(sim) |> nrow(), length(matched_ids))

    # with keep_unmatched = TRUE, the unmatched disease node is still present
    expect_true("MONDO:0007522" %in% (nodes(sim) |> pull(id)))

    # make sure the engine of the result is the same as the query graph
    expect_equal(sim |> get_engine(), g1 |> get_engine())

    # test plot
    # plot(sim |> graph_join(g1) |> graph_join(g2), node_color = paste(source, pcategory))
    # print(sim)
})

# a node present in both input graphs should yield a single node and a single
# self-match edge, not duplicates (see issue #31)
test_that("monarch_semsim handles nodes present in both graphs", {
    suppressWarnings({
        phenos1 <- monarch_engine() |>
            fetch_nodes(query_ids = c("HP:0001763", "HP:0006316")) |>
            activate(nodes) |>
            mutate(source = "phenos1")

        phenos2 <- monarch_engine() |>
            fetch_nodes(query_ids = c("HP:0001763", "HP:0000678")) |>
            activate(nodes) |>
            mutate(source = "phenos2")
    })

    sim <- monarch_semsim(phenos1, phenos2, include_reverse = TRUE, keep_unmatched = TRUE)

    # each node id appears exactly once, even though HP:0001763 is in both
    # input graphs (with differing source columns)
    all_ids <- unique(c(nodes(phenos1)$id, nodes(phenos2)$id))
    expect_equal(nodes(sim) |> pull(id) |> sort(), sort(all_ids))

    # the shared node best-matches itself in both directions; those are the
    # same relationship and should appear as a single edge
    self_matches <- edges(sim) |> filter(subject == "HP:0001763", object == "HP:0001763")
    expect_equal(nrow(self_matches), 1)

    # no duplicate edges overall
    edges_df <- edges(sim) |> as_tibble()
    expect_equal(nrow(edges_df), nrow(distinct(edges_df)))

    # every node is subject of exactly one edge except the shared node, which
    # is subject once (self-match) rather than twice
    expect_equal(edges(sim) |> pull(subject) |> sort(), sort(all_ids))
})
