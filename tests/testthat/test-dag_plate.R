test_that("plate is created", {
  graph = dag_create() %>%
    dag_node("Child Node","y") %>%
    dag_node("Parent Node","x") %>%
    dag_edge("x","y") %>%
    dag_plate("Observation","i",
              nodeLabels = "y")
  expect_type(graph, "list")
  expect_equal(graph$nodes_df$descr[1], "Child Node")
  expect_equal(graph$nodes_df$descr[2], "Parent Node")
  expect_equal(graph$edges_df$from, 2)
  expect_equal(graph$edges_df$from, 2)
  expect_equal(graph$edges_df$to, 1)
  expect_equal(graph$edges_df$to, 1)
  expect_equal(graph$plate_index_df$indexDescription, "Observation")
  expect_equal(graph$plate_node_df$nodeID, 1)
})

test_that("plate with addDataNode connects to multiple distinct child nodes", {
  graph <- dag_create() %>%
    dag_node("Successes", "s", rhs = binomial(trials, prob), data = gymDF$nSigned) %>%
    dag_node("Probability", "prob", child = "s", rhs = beta(lin_pred_a, lin_pred_b)) %>%
    dag_node("Linear Predictor A", "lin_pred_a", rhs = c_cond_a, child = "prob") %>%
    dag_node("Linear Predictor B", "lin_pred_b", rhs = c_cond_b, child = "prob") %>%
    dag_node("Cond Coefficient A", "c_cond_a", rhs = exponential(1), child = "lin_pred_a") %>%
    dag_node("Cond Coefficient B", "c_cond_b", rhs = exponential(1), child = "lin_pred_b") %>%
    dag_node("Trials", "trials", child = "s", data = gymDF$nTrialCustomers) %>%
    dag_plate("Cond", "cond", nodeLabels = c("c_cond_a", "c_cond_b"), data = gymDF$gymID, addDataNode = TRUE) %>%
    dag_plate("Observation", "i", nodeLabels = c("s", "trials", "prob", "lin_pred_a", "lin_pred_b", "cond"))

  condNodeID <- graph$nodes_df$id[graph$nodes_df$label == "cond"]
  condEdges <- graph$edges_df[graph$edges_df$from == condNodeID, ]
  expect_equal(sort(condEdges$to), c(3, 4))
  renderGraph <- graph %>% dag_render()
  expect_s3_class(renderGraph, "grViz")
  numpyroCode <- graph %>% dag_numpyro(mcmc = FALSE)
  expect_type(numpyroCode, "character")
})

test_that("plate with addDataNode does not duplicate child plate membership", {
  graph <- dag_create() %>%
    dag_node("Successes", "s", rhs = binomial(trials, prob), data = gymDF$nSigned) %>%
    dag_node("Probability", "prob", child = "s", rhs = beta(lin_pred_a, lin_pred_b)) %>%
    dag_node("Linear Predictor A", "lin_pred_a", rhs = c_cond_a, child = "prob") %>%
    dag_node("Linear Predictor B", "lin_pred_b", rhs = c_cond_b, child = "prob") %>%
    dag_node("Cond Coefficient A", "c_cond_a", rhs = exponential(1), child = "lin_pred_a") %>%
    dag_node("Cond Coefficient B", "c_cond_b", rhs = exponential(1), child = "lin_pred_b") %>%
    dag_node("Trials", "trials", child = "s", data = gymDF$nTrialCustomers) %>%
    dag_plate("Observation", "i", nodeLabels = c("s", "trials", "prob", "lin_pred_a", "lin_pred_b")) %>%
    dag_plate("Cond", "cond", nodeLabels = c("c_cond_a", "c_cond_b"), data = gymDF$gymID, addDataNode = TRUE)

  condNodeID <- graph$nodes_df$id[graph$nodes_df$label == "cond"]
  obsPlateID <- graph$plate_index_df$indexID[graph$plate_index_df$indexLabel == "i"]
  expect_equal(
    sum(graph$plate_node_df$indexID == obsPlateID & graph$plate_node_df$nodeID == condNodeID),
    1
  )
})
