library(dplyr)
options(
  warnPartialMatchArgs = FALSE,
  warnPartialMatchAttr = FALSE,
  warnPartialMatchDollar = FALSE
)
# Without this, underlying code in either stats or base R causes this warning in several places:
#   warning: get_predictions works
#   partial argument match of 'contrasts' to 'contrasts.arg'

get_all_but_model <- function(ml_results) {
  return(ml_results[names(ml_results) != "trained_model"])
}

expect_equal_ml_results <- function(result1, result2, tolerance = 1e-5) {
  return(
    eval(bquote(
      expect_equal(
        get_all_but_model(result1),
        get_all_but_model(result2),
        tolerance = tolerance
      )
    ))
  )
}

otu_mini_group <- c(
  "B",
  "F",
  "E",
  "D",
  "A",
  "F",
  "F",
  "D",
  "E",
  "B",
  "F",
  "F",
  "E",
  "A",
  "B",
  "A",
  "E",
  "A",
  "D",
  "A",
  "D",
  "A",
  "C",
  "A",
  "B",
  "B",
  "E",
  "F",
  "F",
  "A",
  "E",
  "B",
  "F",
  "C",
  "D",
  "D",
  "C",
  "A",
  "E",
  "E",
  "B",
  "B",
  "F",
  "A",
  "F",
  "C",
  "D",
  "D",
  "F",
  "D",
  "D",
  "A",
  "D",
  "F",
  "C",
  "A",
  "D",
  "D",
  "B",
  "F",
  "C",
  "F",
  "E",
  "C",
  "F",
  "F",
  "E",
  "C",
  "B",
  "D",
  "B",
  "D",
  "F",
  "C",
  "F",
  "B",
  "B",
  "B",
  "B",
  "B",
  "B",
  "B",
  "F",
  "C",
  "D",
  "D",
  "E",
  "A",
  "F",
  "E",
  "D",
  "E",
  "A",
  "D",
  "F",
  "A",
  "E",
  "E",
  "C",
  "B",
  "B",
  "E",
  "B",
  "F",
  "C",
  "F",
  "C",
  "D",
  "A",
  "F",
  "A",
  "F",
  "E",
  "E",
  "C",
  "F",
  "A",
  "C",
  "E",
  "A",
  "D",
  "A",
  "C",
  "D",
  "E",
  "E",
  "A",
  "A",
  "B",
  "F",
  "E",
  "C",
  "B",
  "B",
  "C",
  "C",
  "D",
  "C",
  "E",
  "E",
  "F",
  "F",
  "E",
  "C",
  "E",
  "F",
  "D",
  "D",
  "B",
  "B",
  "B",
  "E",
  "E",
  "A",
  "A",
  "A",
  "B",
  "D",
  "B",
  "D",
  "F",
  "F",
  "F",
  "B",
  "B",
  "B",
  "F",
  "F",
  "D",
  "B",
  "B",
  "D",
  "B",
  "D",
  "C",
  "C",
  "B",
  "F",
  "A",
  "F",
  "A",
  "F",
  "D",
  "C",
  "E",
  "E",
  "F",
  "A",
  "B",
  "B",
  "A",
  "B",
  "A",
  "B",
  "E",
  "A",
  "C",
  "E",
  "F",
  "A"
)

test_that("run_ml works for logistic regression", {
  expect_equal_ml_results(
    run_ml(
      otu_mini_bin,
      # use built-in hyperparameters
      "glmnet",
      outcome_colname = "dx",
      find_feature_importance = FALSE,
      seed = 2019,
      cv_times = 2
    ),
    otu_mini_bin_results_glmnet
  ) %>%
    expect_warning("`caret::train\\(\\)` issued the following warning:") %>%
    suppressMessages()
})

test_that("run_ml works for linear regression", {
  skip_on_cran()
  expect_equal_ml_results(
    run_ml(
      otu_mini_bin[, 2:11], # use built-in hyperparameters
      "glmnet",
      outcome_colname = "Otu00001",
      find_feature_importance = TRUE,
      cv_times = 2,
      seed = 2019
    ),
    otu_mini_cont_results_glmnet
  ) %>%
    expect_warning("Data is being considered numeric") %>%
    suppressWarnings() %>%
    suppressMessages()
})

test_that("run_ml works for random forest with grouping & feature importance", {
  skip_on_cran()
  skip_on_ci()
  expect_snapshot(
    res <- mikropml::run_ml(
      otu_mini_bin,
      "rf",
      outcome_colname = "dx",
      find_feature_importance = TRUE,
      seed = 2019,
      cv_times = 2,
      groups = otu_mini_group
    )
  )
})

test_that("run_ml works for svmRadial", {
  skip_on_cran()
  skip_on_ci()
  expect_equal_ml_results(
    mikropml::run_ml(
      otu_mini_bin,
      "svmRadial",
      outcome_colname = "dx",
      find_feature_importance = FALSE,
      seed = 2019,
      cv_times = 2
    ),
    otu_mini_bin_results_svmRadial
  ) %>%
    expect_warning() %>%
    suppressMessages()
})

test_that("run_ml works for xgbTree", {
  skip_on_cran()
  hyperparameters <- list(
    nrounds = 10,
    gamma = 0,
    eta = 0.1,
    max_depth = 2,
    colsample_bytree = 0.8,
    min_child_weight = 1,
    subsample = 0.8,
    lambda = 1,
    alpha = 0
  )
  run_xgb <- function() {
    suppressMessages(
      mikropml::run_ml(
        otu_mini_bin,
        "xgbTree",
        outcome_colname = "dx",
        hyperparameters = hyperparameters,
        find_feature_importance = FALSE,
        seed = 2019,
        kfold = 2,
        cv_times = 1,
        nthread = 1
      )
    )
  }

  expect_warning(results <- run_xgb(), NA)
  expect_s3_class(results$trained_model$finalModel, "xgb.Booster")
  expect_equal(results$trained_model$method, "xgbTree")
  expect_equal(
    as.list(results$trained_model$bestTune[, names(hyperparameters)]),
    hyperparameters
  )
  expect_equal(results$test_data, otu_mini_bin_results_xgbTree$test_data)
  expect_equal(results$performance$method, "xgbTree")
  expect_equal(results$performance$seed, 2019)

  probabilities <- predict(
    results$trained_model,
    newdata = results$test_data,
    type = "prob"
  )
  expect_named(probabilities, sort(unique(otu_mini_bin$dx)))
  expect_equal(nrow(probabilities), nrow(results$test_data))
  expect_true(all(is.finite(as.matrix(probabilities))))
  expect_true(all(probabilities >= 0 & probabilities <= 1))
  expect_equal(unname(rowSums(probabilities)), rep(1, nrow(probabilities)))

  auc <- unlist(results$performance[c("AUC", "cv_metric_AUC")])
  expect_true(all(is.finite(auc)))
  expect_true(all(auc >= 0 & auc <= 1))
  expect_warning(expect_equal_ml_results(results, run_xgb()), NA)
})

test_that("run_ml works for rpart2", {
  skip_on_cran()
  skip_on_ci()
  expect_equal_ml_results(
    mikropml::run_ml(
      otu_mini_bin,
      "rpart2",
      outcome_colname = "dx",
      find_feature_importance = FALSE,
      seed = 2019,
      cv_times = 2
    ),
    otu_mini_bin_results_rpart2
  ) %>%
    suppressMessages()
})

test_that("run_ml uses a custom cross-validation scheme", {
  skip_on_cran()
  expect_equal_ml_results(
    run_ml(
      otu_mini_bin[, 2:11],
      "glmnet",
      outcome_colname = "Otu00001",
      seed = 2019,
      hyperparameters = list(lambda = c(1e-04), alpha = 0),
      cross_val = caret::trainControl(method = "none"),
      calculate_performance = FALSE
    ),
    otu_mini_cont_results_nocv
  ) %>%
    expect_warning("Data is being considered numeric") %>%
    suppressWarnings() %>%
    suppressMessages()
})

test_that("run_ml errors for unsupported method", {
  run_ml(
    otu_small,
    "not_a_method"
  ) %>%
    expect_error(
      "Method 'not_a_method' is not officially supported by mikropml"
    )
})

test_that("run_ml errors if outcome_colname not in dataframe", {
  expect_error(
    run_ml(
      otu_small,
      "rf",
      outcome_colname = "not_a_colname"
    ),
    "Outcome 'not_a_colname' not in column names of data."
  ) %>%
    suppressMessages()
})

test_that("run_ml works for multiclass outcome", {
  skip_on_cran()
  expect_equal_ml_results(
    run_ml(
      otu_mini_multi,
      "glmnet",
      outcome_colname = "dx",
      find_feature_importance = TRUE,
      seed = 2019,
      cv_times = 2,
      groups = otu_mini_multi_group
    ),
    otu_mini_multi_results_glmnet
  ) %>%
    expect_message("Using 'dx' as the outcome column") %>%
    suppressMessages()
})

test_that("run_ml uses custom training indices when provided", {
  set.seed(2019)
  n_obs <- otu_mini_bin %>% nrow()
  training_size <- 0.8 * n_obs
  training_rows <- sample(n_obs, training_size)
  expect_warning(
    results_custom_train <- run_ml(
      otu_mini_bin,
      "glmnet",
      kfold = 2,
      cv_times = 5,
      training_frac = training_rows,
      seed = 2019
    )
  ) %>%
    suppressMessages()
  expect_true(all.equal(
    results_custom_train$test_data[, colnames(otu_mini_bin)],
    otu_mini_bin[-training_rows, ]
  ))
})

test_that("run_ml uses custom group partitions", {
  set.seed(2019)
  grps <- sample(LETTERS[1:8], nrow(otu_mini_bin), replace = TRUE)
  group_part <- list(train = c("A", "B"), test = c("C", "D"))
  expect_warning(
    expect_message(
      results_grp_part <- run_ml(
        otu_mini_bin,
        "glmnet",
        cv_times = 2,
        training_frac = 0.8,
        groups = grps,
        group_partitions = group_part,
        seed = 2019
      ),
      "Groups in the training set: A B E F G H"
    )
  )
  set.seed(2019)
  train_ind <- create_grouped_data_partition(
    grps,
    group_partitions = group_part,
    training_frac = 0.8
  )
  col_names <- colnames(otu_mini_bin)
  expect_true(all.equal(
    results_grp_part$test_data[, col_names],
    otu_mini_bin[-train_ind, ]
  ))
})

test_that("run_ml catches bad training_frac values", {
  expect_error(
    run_ml(otu_mini_bin, "glmnet", outcome_colname = "dx", training_frac = 0),
    "`training_frac` must be a numeric between 0 and 1."
  )
  expect_error(
    run_ml(
      otu_mini_bin,
      "glmnet",
      outcome_colname = "dx",
      training_frac = 1.0000001
    ),
    "`training_frac` must be a numeric between 0 and 1."
  )
})

test_that("models use repeatedcv", {
  expect_equal(
    otu_mini_bin_results_glmnet$trained_model$control$method,
    "repeatedcv"
  )
  expect_equal(otu_mini_bin_results_glmnet$trained_model$control$repeats, 2)
})

test_that("models use case weights when provided", {
  skip_on_cran()
  set.seed(20221014)
  case_weights_dat <- otu_mini_bin %>%
    dplyr::count(dx) %>%
    mutate(p = n / sum(n)) %>%
    select(dx, p)
  train_weights <- otu_mini_bin %>%
    inner_join(case_weights_dat, by = "dx") %>%
    mutate(
      in_train = sample(
        c(TRUE, FALSE),
        size = nrow(otu_mini_bin),
        replace = TRUE,
        prob = c(0.8, 0.2)
      ),
      row_num = row_number()
    ) %>%
    filter(in_train) %>%
    select(p, row_num)
  expect_warning(
    results_custom_train <- run_ml(
      otu_mini_bin,
      "glmnet",
      kfold = 2,
      cv_times = 5,
      training_frac = train_weights %>% pull(row_num),
      seed = 20221014,
      weights = train_weights %>% pull(p)
    ),
    "simpleWarning in nominalTrainWorkflow"
  )
  expect_true("weights" %in% colnames(results_custom_train$trained_model$pred))
  expect_false(
    "weights" %in% colnames(otu_mini_bin_results_glmnet$trained_model$pred)
  )
})

test_that("run_ml works with TreeSummarizedExperiment", {
  skip_on_cran()
  skip_if_not_installed("TreeSummarizedExperiment")
  skip_if_not_installed("SummarizedExperiment")
  skip_if_not_installed("SingleCellExperiment")
  skip_if_not_installed("S4Vectors")
  # Create TreeSummarizedExperimetn dataset
  library(TreeSummarizedExperiment)
  assay <- otu_mini_multi[,
    !colnames(otu_mini_multi) %in% c("dx"),
    drop = FALSE
  ] |>
    t() |>
    as.matrix()
  tse <- TreeSummarizedExperiment(assays = SimpleList(counts = assay))
  colData(tse)[["dx"]] <- otu_mini_multi[["dx"]]

  # Run analysis
  expect_equal_ml_results(
    run_ml(
      tse,
      assay.type = "counts",
      method = "glmnet",
      outcome_colname = "dx",
      find_feature_importance = TRUE,
      seed = 2019,
      cv_times = 2,
      groups = otu_mini_multi_group
    ),
    otu_mini_multi_results_glmnet
  ) %>%
    suppressMessages()
})

test_that("TreeSE input errors informatively without Bioconductor pkgs", {
  skip_if(
    all(vapply(
      c(
        "S4Vectors",
        "SingleCellExperiment",
        "SummarizedExperiment",
        "TreeSummarizedExperiment"
      ),
      requireNamespace,
      logical(1),
      quietly = TRUE
    )),
    "Bioconductor packages are installed"
  )
  fake <- structure(list(), class = "TreeSummarizedExperiment")
  expect_error(run_ml(fake, "glmnet", outcome_colname = "dx"), "bioconda")
})
