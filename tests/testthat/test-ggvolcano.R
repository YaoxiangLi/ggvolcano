example_volcano_data <- function() {
  data.frame(
    gene = paste0("gene", 1:6),
    log2FoldChange = c(-2, -0.5, 0, 0.5, 2, 3),
    pvalue = c(1e-8, 0.2, 0.9, 0.04, 1e-7, 0.8)
  )
}

test_that("ggvolcano returns a ggplot", {
  plot <- ggvolcano(
    example_volcano_data(),
    labels = "gene",
    logFC_col = "log2FoldChange",
    pval_col = "pvalue"
  )

  expect_s3_class(plot, "ggplot")
})

test_that("zero p-values are handled without infinite axes", {
  data <- example_volcano_data()
  data$pvalue[[1]] <- 0

  expect_warning(
    plot <- ggvolcano(
      data,
      logFC_col = "log2FoldChange",
      pval_col = "pvalue"
    ),
    "p-values is 0"
  )
  expect_s3_class(plot, "ggplot")

  data$pvalue <- c(0, rep(NA_real_, nrow(data) - 1))
  expect_error(
    ggvolcano(
      data,
      logFC_col = "log2FoldChange",
      pval_col = "pvalue"
    ),
    "only zero p-values"
  )
})

test_that("invalid statistical inputs fail clearly", {
  data <- example_volcano_data()

  expect_error(
    ggvolcano(data[0, ], logFC_col = "log2FoldChange", pval_col = "pvalue"),
    "at least one row"
  )
  expect_error(
    ggvolcano(data, logFC_col = "missing", pval_col = "pvalue"),
    "logFC_col must name"
  )

  data$pvalue[[1]] <- -0.1
  expect_error(
    ggvolcano(data, logFC_col = "log2FoldChange", pval_col = "pvalue"),
    "negative"
  )

  data$pvalue[[1]] <- 1.1
  expect_error(
    ggvolcano(data, logFC_col = "log2FoldChange", pval_col = "pvalue"),
    "greater than 1"
  )
})

test_that("labels accept row names and row-length vectors", {
  data <- example_volcano_data()
  rownames(data) <- data$gene

  expect_s3_class(
    ggvolcano(
      data,
      labels = "rownames",
      logFC_col = "log2FoldChange",
      pval_col = "pvalue"
    ),
    "ggplot"
  )
  expect_s3_class(
    ggvolcano(
      data,
      labels = LETTERS[seq_len(nrow(data))],
      logFC_col = "log2FoldChange",
      pval_col = "pvalue"
    ),
    "ggplot"
  )
})
