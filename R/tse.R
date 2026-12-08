#' Check that the Bioconductor packages for TreeSummarizedExperiment support
#' are installed
#'
#' These packages are optional (`Suggests`). Throws an informative error with
#' installation instructions if any are missing.
#'
#' @keywords internal
check_tse_packages <- function() {
  pkgs <- c(
    "S4Vectors",
    "SingleCellExperiment",
    "SummarizedExperiment",
    "TreeSummarizedExperiment"
  )
  installed <- check_packages_installed(pkgs)
  missing_pkgs <- pkgs[!installed]
  if (length(missing_pkgs) > 0L) {
    conda_pkgs <- paste0("bioconductor-", tolower(missing_pkgs), collapse = " ")
    stop(
      "The following Bioconductor package(s) are required for ",
      "`TreeSummarizedExperiment` input but are not installed: ",
      paste(missing_pkgs, collapse = ", "),
      "\n  Install from R with:\n    ",
      "if (!requireNamespace(\"BiocManager\", quietly = TRUE)) ",
      "install.packages(\"BiocManager\")\n    ",
      "BiocManager::install(c(",
      paste0("\"", missing_pkgs, "\"", collapse = ", "),
      "))\n  or from a terminal with conda/mamba:\n    ",
      "mamba install -c conda-forge -c bioconda ",
      conda_pkgs,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Is the object a TreeSummarizedExperiment?
#'
#' Checks the class without requiring the Bioconductor packages be installed.
#'
#' @param x object
#' @return logical
#' @keywords internal
is_tse <- function(x) {
  inherits(x, "TreeSummarizedExperiment")
}

#' Convert a TreeSummarizedExperiment to a data frame for ML
#'
#' @param tse `TreeSummarizedExperiment` object
#' @inheritParams run_ml
#'
#' @return list with the data frame (`df`) and the (sub)experiment used (`tse`)
#' @keywords internal
tse_to_df <- function(tse, outcome_colname, assay.type, col.var, altexp) {
  check_tse_packages()
  if (
    !(is.null(altexp) ||
      (is.character(altexp) &&
        length(altexp) == 1L &&
        altexp %in% SingleCellExperiment::altExpNames(tse)))
  ) {
    stop(
      "'altexp' must be NULL or specify alternative experiment from ",
      "altExpNames(x).",
      call. = FALSE
    )
  }
  if (!is.null(altexp)) {
    tse <- SingleCellExperiment::altExp(tse, altexp)
  }
  if (
    !(is.character(assay.type) &&
      length(assay.type) == 1L &&
      assay.type %in% SummarizedExperiment::assayNames(tse))
  ) {
    stop("'assay.type' must specify assay from assayNames(x).", call. = FALSE)
  }
  cd <- SummarizedExperiment::colData(tse)
  if (
    !(is.character(outcome_colname) &&
      length(outcome_colname) == 1L &&
      outcome_colname %in% colnames(cd))
  ) {
    stop(
      "'outcome_colname' must specify column from colData(x).",
      call. = FALSE
    )
  }
  if (
    !(is.null(col.var) ||
      (is.character(col.var) && all(col.var %in% colnames(cd))))
  ) {
    stop(
      "'col.var' must be NULL or specify columns from colData(x).",
      call. = FALSE
    )
  }
  mat <- SummarizedExperiment::assay(tse, assay.type) |> t()
  col <- cd[, c(outcome_colname, col.var), drop = FALSE]
  list(df = cbind(mat, col) |> as.data.frame(), tse = tse)
}

#' Add preprocessed data back to a TreeSummarizedExperiment
#'
#' @param tse `TreeSummarizedExperiment` object
#' @param res output of the data frame method of [preprocess_data()]
#' @inheritParams run_ml
#' @inheritParams preprocess_data
#'
#' @return `tse` with the preprocessed data added
#' @keywords internal
add_data_to_se <- function(tse, res, outcome_colname, name) {
  # Remove samples if the outcome value was missing
  if (nrow(res[[1L]]) != ncol(tse)) {
    tse <- tse[, !is.na(tse[[outcome_colname]])]
  }
  # Get assay data
  mat <- res[[1]]
  mat <- mat[, !colnames(mat) %in% outcome_colname, drop = FALSE] |> t()
  # If the features do not match, add preprocessed data to altExp
  if (length(setdiff(rownames(mat), rownames(tse))) > 0L) {
    message("Adding preprocessed data to altExp(dataset, '", name, "').")
    # Create new TreeSE
    assays <- stats::setNames(S4Vectors::SimpleList(mat), name)
    # If features were grouped, we add the grouping info to rowData
    rd <- NULL
    if (!is.null(res[[2]])) {
      rd <- res[[2]]
      rd <- rd[match(rownames(mat), names(rd))]
      rd <- rd |> I() |> S4Vectors::DataFrame()
      colnames(rd) <- names(res)[[2]]
      rownames(rd) <- rownames(mat)
    }
    tse_add <- TreeSummarizedExperiment::TreeSummarizedExperiment(
      assays = assays,
      colData = SummarizedExperiment::colData(tse),
      rowData = rd
    )
    # Add info on removed features to metadata
    S4Vectors::metadata(tse_add)[["removed_feats"]] <- res[["removed_feats"]]
    # Add new TreeSE to altExp of old one
    SingleCellExperiment::altExp(tse, name) <- tse_add
  } else {
    # If all features match, add the matrix back as a new assay
    mat <- mat[rownames(tse), , drop = FALSE]
    SummarizedExperiment::assay(tse, name, withDimnames = FALSE) <- mat
    S4Vectors::metadata(tse)[["removed_feats"]] <- res[["removed_feats"]]
  }
  tse
}
