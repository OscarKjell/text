library(testthat)
library(text)
library(tibble)

context("textTrainRegression glmnet penalty path")

# Simulated data (fast; no models downloaded). Must stay identical to the
# generator used for the 1.9.4 reference values in helper-glmnet_path_refs.R
# (recorded from a pristine worktree of commit 63f946e, version 1.9.4).
sim_glmnet_path_data <- function() {
  set.seed(42)
  n <- 120
  p <- 200
  X <- matrix(stats::rnorm(n * p), n, p)
  colnames(X) <- paste0("Dim", seq_len(p))
  beta <- c(stats::rnorm(20), rep(0, p - 20))
  y <- as.numeric(X %*% beta + stats::rnorm(n, sd = 4))
  list(x = tibble::as_tibble(as.data.frame(X)), y = y)
}

# an rsplit with p (200) > n_train (80) and an eval_measure as fit_model_rmse expects
make_fit_split <- function(d, y = NULL) {
  xy <- d$x
  xy$y <- if (is.null(y)) d$y else y
  xy$id_nr <- seq_len(nrow(xy))
  rsample::make_splits(list(analysis = 1:80, assessment = 81:120), xy)
}

test_that("1 & 7: penalty_path = 'glmnet_default' reproduces 1.9.4 exactly", {
  skip_on_cran()

  d <- sim_glmnet_path_data()
  refs <- glmnet_path_refs_1_9_4()

  m_old <- textTrainRegression(
    x = d$x, y = d$y,
    outside_folds = 3,
    multi_cores = FALSE,
    penalty_path = "glmnet_default"
  )
  expect_identical(m_old$predictions$predictions, refs$a_predictions)
  expect_equal(m_old$results$estimate[[1]], refs$a_estimate, tolerance = 1e-10)
  expect_identical(
    grep("penalty in", m_old$model_description, value = TRUE),
    grep("penalty in", refs$a_descr_penalty, value = TRUE)
  )

  # the saved final model predicts the same on new data
  set.seed(7)
  Xn <- matrix(stats::rnorm(10 * 200), 10, 200)
  colnames(Xn) <- paste0("Dim", 1:200)
  new_x <- tibble::as_tibble(as.data.frame(Xn))
  new_x$id_nr <- 1:10
  expect_equal(stats::predict(m_old$final_model, new_x)$.pred, refs$a_pred_new,
               tolerance = 1e-10)

  # Test 7: cv_method = "cv_folds" with strata gives identical folds/predictions
  m_cv <- textTrainRegression(
    x = d$x, y = d$y,
    cv_method = "cv_folds",
    outside_folds = 3,
    inside_folds = 3,
    multi_cores = FALSE,
    penalty_path = "glmnet_default"
  )
  expect_identical(m_cv$predictions$predictions, refs$b_predictions)
  expect_equal(m_cv$results$estimate[[1]], refs$b_estimate, tolerance = 1e-10)

  # weighted fit unchanged after removing the dead case_weights engine argument
  set.seed(99)
  w <- stats::runif(120, 0.5, 1.5)
  m_w <- textTrainRegression(
    x = d$x, y = d$y,
    weights = w,
    outside_folds = 3,
    multi_cores = FALSE,
    penalty_path = "glmnet_default"
  )
  expect_identical(m_w$predictions$predictions, refs$c_predictions)
  expect_equal(m_w$results[[2]]$weighted_correlation,
               refs$c_estimate_weighted,
               tolerance = 1e-10)
})

test_that("2: with penalty_path = 'grid' every penalty is fitted as given (p > n)", {
  skip_on_cran()

  d <- sim_glmnet_path_data()
  split <- make_fit_split(d)
  em <- "rmse"
  comment(em) <- "1"
  pv <- text:::make_penalty_path(c(0.001, 0.1))

  pred_at <- function(p, path_values) {
    text:::fit_model_rmse(split,
      model = "regression", eval_measure = em,
      penalty = p, mixture = 0,
      path_values = path_values
    )$predictions[[1]]
  }

  # under the default glmnet path both penalties fall below the path minimum
  # and are clamped to the same model
  expect_identical(pred_at(0.001, NULL), pred_at(0.1, NULL))
  # with the grid path they are fitted as given and differ
  expect_false(isTRUE(all.equal(pred_at(0.001, pv), pred_at(0.1, pv))))
})

test_that("3: grid-path prediction equals glmnet run directly", {
  skip_on_cran()

  d <- sim_glmnet_path_data()
  split <- make_fit_split(d)
  em <- "rmse"
  comment(em) <- "1"
  p <- 0.1
  pv <- text:::make_penalty_path(c(0.001, 0.1))

  pred_text <- text:::fit_model_rmse(split,
    model = "regression", eval_measure = em,
    penalty = p, mixture = 0,
    path_values = pv
  )$predictions[[1]]

  # same recipe-normalised data: center and scale by the training statistics
  X_train <- as.matrix(d$x[1:80, ])
  X_test <- as.matrix(d$x[81:120, ])
  ctr <- colMeans(X_train)
  scl <- apply(X_train, 2, stats::sd)
  Z_train <- scale(X_train, center = ctr, scale = scl)
  Z_test <- scale(X_test, center = ctr, scale = scl)

  fit <- glmnet::glmnet(Z_train, d$y[1:80], alpha = 0, lambda = pv)
  pred_glmnet <- as.numeric(stats::predict(fit, Z_test, s = p))

  expect_equal(pred_text, pred_glmnet, tolerance = 1e-6)
})

test_that("4: saved model keeps path_values and predicts identically after reload", {
  skip_on_cran()

  d <- sim_glmnet_path_data()
  m <- textTrainRegression(
    x = d$x, y = d$y,
    outside_folds = 3,
    penalty = c(0.1, 10),
    multi_cores = FALSE,
    penalty_path = "grid"
  )

  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(m, tmp)
  m2 <- readRDS(tmp)

  spec <- workflows::extract_spec_parsnip(m2$final_model)
  pv_saved <- rlang::eval_tidy(spec$eng_args$path_values)
  expect_true(is.numeric(pv_saved) && length(pv_saved) > 2)
  expect_true(all(c(0.1, 10) %in% pv_saved))

  set.seed(11)
  Xn <- matrix(stats::rnorm(15 * 200), 15, 200)
  colnames(Xn) <- paste0("Dim", 1:200)
  new_x <- tibble::as_tibble(as.data.frame(Xn))
  new_x$id_nr <- 1:15
  expect_equal(
    stats::predict(m2$final_model, new_x)$.pred,
    stats::predict(m$final_model, new_x)$.pred,
    tolerance = 1e-12
  )

  # penalty_path is recorded in the model description
  expect_true(any(grepl("penalty_path = grid", m$model_description)))
})

test_that("5: classification penalties are fitted as given with penalty_path = 'grid'", {
  skip_on_cran()

  d <- sim_glmnet_path_data()
  y_bin <- factor(ifelse(d$y > stats::median(d$y), "high", "low"))
  split <- make_fit_split(d, y = y_bin)
  em <- "bal_accuracy"
  comment(em) <- "1"
  pv <- text:::make_penalty_path(c(0.001, 0.1))

  prob_at <- function(p, path_values) {
    text:::fit_model_rmse(split,
      model = "logistic", eval_measure = em,
      penalty = p, mixture = 0,
      path_values = path_values
    )$.pred_1[[1]][[1]]
  }

  expect_identical(prob_at(0.001, NULL), prob_at(0.1, NULL))
  expect_false(isTRUE(all.equal(prob_at(0.001, pv), prob_at(0.1, pv))))

  # and the full training function runs for model = "logistic"
  m_log <- textTrainRegression(
    x = d$x, y = y_bin,
    model = "logistic",
    outside_folds = 3,
    penalty = c(0.001, 0.1, 10),
    multi_cores = FALSE,
    penalty_path = "grid"
  )
  expect_true(is.numeric(m_log$results_metrics$.estimate[[1]]))
})

test_that("6: cv_method = 'group_cv' uses strata in the outer folds and keeps IDs together", {
  skip_on_cran()

  # 60 IDs x 2 rows each; binary strata constant within ID
  set.seed(123)
  n_id <- 60
  ids <- rep(seq_len(n_id), each = 2)
  strata_by_id <- rep(c("a", "b"), times = c(18, 42)) # overall share: 0.3 / 0.7
  xy <- tibble::as_tibble(as.data.frame(matrix(stats::rnorm(120 * 5), 120, 5)))
  colnames(xy) <- paste0("Dim", 1:5)
  xy$y <- stats::rnorm(120)
  xy$strata <- strata_by_id[ids]

  nested <- text:::perform_nested_cv(
    xy = xy,
    id_variable = ids,
    outside_folds = 5,
    inside_folds = 2,
    strata = "strata"
  )

  overall_share <- mean(xy$strata == "a")
  fold_info <- purrr::map(nested$splits, function(s) {
    a <- rsample::assessment(s)
    list(share = mean(a$strata == "a"), ids = unique(as.character(a$id_nr)))
  })

  # each outer assessment set's strata share is within +-0.05 of the overall share
  # (fails before the fix, where outer folds were random over IDs)
  shares <- vapply(fold_info, `[[`, numeric(1), "share")
  expect_true(all(abs(shares - overall_share) <= 0.05))

  # no ID appears in two outer folds
  all_ids <- unlist(lapply(fold_info, `[[`, "ids"))
  expect_false(any(duplicated(all_ids)))
  expect_equal(length(all_ids), n_id)

  # and the full training function runs with group_cv + strata,
  # with the fold helper column kept out of the predictors
  m_g <- textTrainRegression(
    x = xy[, 1:5], y = xy$y,
    cv_method = "group_cv",
    id_variable = ids,
    outside_folds = 3,
    inside_folds = 2,
    penalty = c(0.1, 10),
    multi_cores = FALSE
  )
  expect_true(is.numeric(m_g$results$estimate[[1]]))
  mold_predictors <- m_g$final_model$pre$mold$blueprint$ptypes$predictors
  expect_false("fold" %in% colnames(mold_predictors))
})
