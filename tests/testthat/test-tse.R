skip_if_no_bioc <- function() {
  skip_if_not_installed("TreeSummarizedExperiment")
  skip_if_not_installed("SummarizedExperiment")
  skip_if_not_installed("SingleCellExperiment")
  skip_if_not_installed("S4Vectors")
}

test_that("check_tse_packages errors with install instructions", {
  local_mocked_bindings(
    check_packages_installed = function(...) {
      c(S4Vectors = TRUE, SingleCellExperiment = FALSE)
    }
  )
  expect_error(check_tse_packages(), "BiocManager::install")
  expect_error(check_tse_packages(), "bioconductor-")
})

test_that("check_tse_packages passes when packages are installed", {
  skip_if_no_bioc()
  expect_true(check_tse_packages())
})

test_that("tse_to_df validates its inputs", {
  skip_if_no_bioc()
  tse <- TreeSummarizedExperiment::makeTSE(nrow = 20, ncol = 10)
  SummarizedExperiment::assayNames(tse) <- "my_assay"
  tse_to_df_args <- function(...) {
    args <- list(
      tse = tse,
      outcome_colname = "group",
      assay.type = "my_assay",
      col.var = NULL,
      altexp = NULL
    )
    do.call(tse_to_df, modifyList(args, list(...)))
  }
  expect_error(tse_to_df_args(altexp = "missing"), "'altexp'")
  expect_error(tse_to_df_args(assay.type = "missing"), "'assay.type'")
  expect_error(tse_to_df_args(outcome_colname = "missing"), "'outcome_colname'")
  expect_error(tse_to_df_args(col.var = "missing"), "'col.var'")
  expect_s3_class(tse_to_df_args()$df, "data.frame")
})

test_that("tse_to_df uses the selected altExp", {
  skip_if_no_bioc()
  tse <- TreeSummarizedExperiment::makeTSE(nrow = 20, ncol = 10)
  alt <- TreeSummarizedExperiment::makeTSE(nrow = 5, ncol = 10)
  SummarizedExperiment::assayNames(alt) <- "alt_assay"
  SingleCellExperiment::altExp(tse, "alt") <- alt
  res <- tse_to_df(
    tse,
    outcome_colname = "group",
    assay.type = "alt_assay",
    col.var = NULL,
    altexp = "alt"
  )
  # 5 alt features + outcome column
  expect_equal(ncol(res$df), 6L)
})

test_that("add_data_to_se removes samples with missing outcomes", {
  skip_if_no_bioc()
  tse <- TreeSummarizedExperiment::makeTSE(nrow = 100, ncol = 50)
  SummarizedExperiment::assayNames(tse) <- "my_assay"
  tse[["group"]][1] <- NA
  res <- suppressMessages(
    preprocess_data(
      tse,
      assay.type = "my_assay",
      outcome_colname = "group",
      remove_var = NULL,
      collapse_corr_feats = FALSE
    )
  )
  expect_equal(ncol(res), ncol(tse) - 1L)
})
