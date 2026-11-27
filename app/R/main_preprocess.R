# ---------------------------------------------------------------------------
# main model preprocessing (P6): frozen from teammate A's train_main_model.R.
#
# A's predict_bio215() does exactly four things to the model input:
#   1. select the fixed 100 gene columns, in the frozen order;
#   2. refuse non-numeric or non-finite values;
#   3. subtract the training mean and divide by the training SD;
#   4. hand the standardised matrix to nnet::multinom.
#
# Step 4 lives in model_main.R (the model object is A's). Steps 1-3 are frozen
# here, because the RDS cannot be deployed on its own without them. The derive
# script (scripts/11_derive_handoff.R) proves this function reproduces A's
# standardised matrix from raw data.csv: max |difference| must be 0.
#
# The centre/scale values are data, not code: they are read from
# app/models/features.csv, whose values are checked against the model object's
# own preprocess list before R1 opens (see check_main_bundle()).
# ---------------------------------------------------------------------------

# Returns the n x length(features) standardised matrix.
#   df:       data.frame carrying at least the feature columns
#   features: ordered character vector, length 100
#   center:   numeric, same length/order as features
#   scale:    numeric, same length/order, all > 0
prepare_features <- function(df, features, center, scale) {
  if (!is.data.frame(df)) {
    stop("main model input must be a data.frame.", call. = FALSE)
  }
  features <- as.character(features)
  if (!length(features)) stop("main model has no feature list.", call. = FALSE)
  if (anyDuplicated(names(df))) {
    stop("main model input has duplicated column names.", call. = FALSE)
  }

  missing <- setdiff(features, names(df))
  if (length(missing)) {
    stop(
      "Missing ", length(missing), " required gene column(s): ",
      paste(utils::head(missing, 5), collapse = ", "),
      if (length(missing) > 5) ", ..." else "",
      ".",
      call. = FALSE
    )
  }

  X <- df[, features, drop = FALSE]
  non_numeric <- features[!vapply(X, is.numeric, logical(1))]
  if (length(non_numeric)) {
    stop(
      "Non-numeric gene column(s): ",
      paste(utils::head(non_numeric, 5), collapse = ", "), ".",
      call. = FALSE
    )
  }

  X <- as.matrix(X)
  storage.mode(X) <- "double"
  if (!all(is.finite(X))) {
    stop("Gene values must be finite (no NA, NaN or Inf).", call. = FALSE)
  }

  center <- as.numeric(center)
  scale <- as.numeric(scale)
  if (length(center) != length(features) || length(scale) != length(features)) {
    stop("main model centre/scale do not match the feature list.", call. = FALSE)
  }
  if (any(!is.finite(center)) || any(!is.finite(scale)) || any(scale <= 0)) {
    stop("main model centre/scale are not finite with a positive scale.", call. = FALSE)
  }

  # Same arithmetic as A's script: sweep(mean, "-") then sweep(sd, "/").
  sweep(sweep(X, 2L, center, "-"), 2L, scale, "/")
}
