test_that("edge is created", {
  listObj1 = dag_create() %>%
    dag_node("Child Node","y") %>%
    dag_node("Parent Node","x", child = "y")
  listObj2 = dag_create() %>%
    dag_node("Child Node","y") %>%
    dag_node("Parent Node","x") %>%
    dag_edge("x","y")
  expect_equal(listObj1$edges_df$from, 2)
  expect_equal(listObj2$edges_df$from, 2)
  expect_equal(listObj1$edges_df$to, 1)
  expect_equal(listObj2$edges_df$to, 1)
  listObj3 = dag_create() %>%
    dag_node("Child Node","z") %>%
    dag_node("Parent Node1","x") %>%
    dag_node("Parent Node2","y") %>%
    dag_edge(c("x","y"),"z")
  expect_type(listObj3, "list")
})

test_that("dag_edge allows repeated nodes across distinct edges and rejects self-loops", {
  g1 = dag_create() %>%
    dag_node("Node X", "x") %>%
    dag_node("Node Y", "y") %>%
    dag_node("Node Z", "z") %>%
    dag_edge(from = c("x", "x"), to = c("y", "z"))
  expect_equal(g1$edges_df$from, c(1, 1))
  expect_equal(g1$edges_df$to, c(2, 3))

  g2 = dag_create() %>%
    dag_node("Node X", "x") %>%
    dag_node("Node Y", "y") %>%
    dag_node("Node Z", "z") %>%
    dag_edge(from = c("x", "y"), to = c("y", "z"))
  expect_equal(g2$edges_df$from, c(1, 2))
  expect_equal(g2$edges_df$to, c(2, 3))

  gBase = dag_create() %>%
    dag_node("Node X", "x") %>%
    dag_node("Node Y", "y") %>%
    dag_node("Node Z", "z")
  expect_error(
    gBase %>% dag_edge(from = "x", to = "x"),
    "cannot connect a node to itself"
  )
  expect_error(
    gBase %>% dag_edge(from = c("x", "y"), to = c("x", "z")),
    "cannot connect a node to itself"
  )
  expect_error(
    gBase %>% dag_edge(from = "x", to = "Node X"),
    "cannot connect a node to itself"
  )
})
