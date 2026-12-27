library(text)
library(tibble)
library(testthat)

context("DLATK-style embeddings: segmentation, aggregation_style and embedding_style")

# Shared test texts: several sentences each, with different sentence lengths,
# plus one empty string and one NA.
dlatk_test_texts <- c(
  "I am feeling relaxed today. The sun is shining and the birds are singing.",
  "Life is good. I enjoy my work very much. My family makes me happy every single day.",
  "Short text.",
  "",
  NA
)

dims_only <- function(x) as.matrix(x[, grep("^Dim", names(x))])

test_that("textEmbed defaults are unchanged (identical to 1.9.3)", {
  skip_on_cran()

  # All new arguments at their defaults ...
  emb_default <- textEmbed(dlatk_test_texts[1:3], model = "bert-base-uncased")

  # ... give output identical to version 1.9.3 (reference values computed
  # with 1.9.3 at commit a1534a4, before segmentation/aggregation_style existed).
  expect_equal(emb_default$texts$texts$Dim1_texts,
               c(0.00420250, 0.41959242, -0.50096184),
               tolerance = 0.0001)
  expect_equal(emb_default$texts$texts$Dim2_texts,
               c(-0.20576620, 0.15208180, -0.12633464),
               tolerance = 0.0001)

  # and are the same as setting the new arguments to their defaults explicitly
  emb_explicit <- textEmbed(dlatk_test_texts[1:3], model = "bert-base-uncased",
                            segmentation = "windows",
                            aggregation_style = "tokens",
                            embedding_style = NULL,
                            batch_size_segments = 1)
  expect_equal(dims_only(emb_default$texts$texts),
               dims_only(emb_explicit$texts$texts),
               tolerance = 1e-7)
})

test_that("embedding_style = 'dlatk' equals the Python helpers called directly", {
  skip_on_cran()

  texts <- dlatk_test_texts[1:3]
  emb_dlatk <- textEmbed(texts, model = "bert-base-uncased",
                         layers = 11,
                         embedding_style = "dlatk")

  # Manual pipeline with the DLATK helpers in transformer_embs.py:
  # context_preparation (sentence pairs) -> generate_transformer_embeddings ->
  # message_aggregate -> mean over messages/sentence units.
  py_path <- system.file("python", package = "text")
  py_code <- paste0('
import sys
sys.path.insert(0, r"', py_path, '")
from transformer_embs import transformer_embeddings
import numpy as np
te = transformer_embeddings(modelName="bert-base-uncased", layersToKeep=[11],
                            aggregations=["mean"], layerAggregations=["concatenate"],
                            wordAggregations=["mean"], batchSize=1, noContext=False)
rows = []
for i, t in enumerate(dlatk_py_texts):
    tok, (cf, mi) = te.prepare_messages([[i + 1, [[i + 1, t]]]], True, False, "sentence_pairs")
    enc = te.generate_transformer_embeddings(tok)
    mr, mids, cfs = te.message_aggregate(enc, mi, cf)
    rows.append(np.ravel(np.mean(np.concatenate(mr, 0), 0), order="F"))
manual_dlatk = np.vstack(rows)
')
  py_main <- reticulate::import_main(convert = FALSE)
  py_main$dlatk_py_texts <- as.list(texts)
  reticulate::py_run_string(py_code)
  manual <- reticulate::py_to_r(py_main$manual_dlatk)

  expect_equal(unname(dims_only(emb_dlatk$texts$texts)),
               unname(as.matrix(manual)),
               tolerance = 1e-5)
})

# Note (manual check, not run on CRAN or CI): for the same model and layer,
# embedding_style = "dlatk" should correlate > .99 per text with DLATK's
# dlatkInterface.py --add_embedding. It is not exactly 1: DLATK's own slicing
# keeps [CLS] and drops a sentence's last token (which this implementation
# fixes), and DLATK changes newlines.

test_that("segmentation and weighting differ as intended", {
  skip_on_cran()

  texts <- dlatk_test_texts[1:3]

  emb_default <- textEmbed(texts, model = "bert-base-uncased")
  emb_dlatk <- textEmbed(texts, model = "bert-base-uncased",
                         embedding_style = "dlatk")
  emb_sentences <- textEmbed(texts, model = "bert-base-uncased",
                             segmentation = "sentences",
                             aggregation_style = "sentences")
  emb_pairs_tokens <- textEmbed(texts, model = "bert-base-uncased",
                                segmentation = "sentence_pairs",
                                aggregation_style = "tokens",
                                keep_token_embeddings = FALSE)

  m_default <- dims_only(emb_default$texts$texts)
  m_dlatk <- dims_only(emb_dlatk$texts$texts)
  m_sentences <- dims_only(emb_sentences$texts$texts)
  m_pairs_tokens <- dims_only(emb_pairs_tokens$texts$texts)

  # "sentence_pairs" and "sentences" segmentation give different vectors
  expect_gt(max(abs(m_dlatk - m_sentences)), 1e-4)
  # "tokens" and "sentences" weighting give different vectors for texts whose
  # sentences differ in length (same sentence-pair segments in both calls)
  expect_gt(max(abs(m_dlatk - m_pairs_tokens)), 1e-4)
  # and the DLATK style differs from the default windows/tokens embeddings
  expect_gt(max(abs(m_dlatk - m_default)), 1e-4)

  # windows + sentence weighting is not a valid combination
  expect_error(
    textEmbed("Some text.", segmentation = "windows", aggregation_style = "sentences"),
    "sentence-based segments"
  )

  # the preset overrides and messages when both are set
  expect_message(
    emb_override <- textEmbed(texts[3], model = "bert-base-uncased",
                              segmentation = "sentences",
                              embedding_style = "dlatk"),
    "overrides"
  )
  expect_equal(dims_only(emb_override$texts$texts),
               dims_only(emb_dlatk$texts$texts)[3, , drop = FALSE],
               tolerance = 1e-6)
})

test_that("order and missing values: NA and empty texts give NA rows in place", {
  skip_on_cran()

  emb <- textEmbed(dlatk_test_texts, model = "bert-base-uncased",
                   embedding_style = "dlatk")
  m <- dims_only(emb$texts$texts)

  expect_equal(nrow(m), 5)
  expect_true(all(is.na(m[4, ])))
  expect_true(all(is.na(m[5, ])))
  expect_true(all(is.finite(m[1:3, ])))

  # the other rows are identical to embedding those texts alone
  emb_alone <- textEmbed(dlatk_test_texts[1:3], model = "bert-base-uncased",
                         embedding_style = "dlatk")
  expect_equal(m[1:3, ], dims_only(emb_alone$texts$texts), tolerance = 1e-7)

  # no token embeddings with aggregation_style = "sentences" (skipped with a message)
  expect_length(emb$tokens, 0)
})

test_that("speed fix: numpy token mean equals the R aggregation", {
  skip_on_cran()

  texts <- dlatk_test_texts[1:3]

  # standard path: token tibbles aggregated in R
  emb_r <- textEmbed(texts, model = "bert-base-uncased",
                     keep_token_embeddings = TRUE)
  # fast path: layer aggregation + token mean computed in numpy
  emb_np <- textEmbed(texts, model = "bert-base-uncased",
                      keep_token_embeddings = FALSE)

  expect_equal(dims_only(emb_np$texts$texts),
               dims_only(emb_r$texts$texts),
               tolerance = 1e-5)
  # identical structure (id column and dimension names)
  expect_identical(names(emb_np$texts$texts), names(emb_r$texts$texts))
})

test_that("multi-layer concatenate gives true layer blocks (R and numpy paths agree)", {
  skip_on_cran()

  # regression test for the 1.8.0-1.9.3 bug where sortingLayers() interleaved
  # the layers' dimensions instead of keeping one block per layer
  texts <- dlatk_test_texts[1]

  emb_r <- textEmbed(texts, model = "bert-base-uncased", layers = 11:12,
                     aggregation_from_layers_to_tokens = "concatenate",
                     keep_token_embeddings = TRUE)
  emb_np <- textEmbed(texts, model = "bert-base-uncased", layers = 11:12,
                      aggregation_from_layers_to_tokens = "concatenate",
                      keep_token_embeddings = FALSE)
  emb_l11 <- textEmbed(texts, model = "bert-base-uncased", layers = 11,
                       keep_token_embeddings = FALSE)
  emb_l12 <- textEmbed(texts, model = "bert-base-uncased", layers = 12,
                       keep_token_embeddings = FALSE)

  m_r <- dims_only(emb_r$texts$texts)
  m_np <- dims_only(emb_np$texts$texts)
  m_l11 <- dims_only(emb_l11$texts$texts)
  m_l12 <- dims_only(emb_l12$texts$texts)
  h <- ncol(m_l11)

  # both paths agree, and the halves are the true single-layer embeddings
  expect_equal(unname(m_r), unname(m_np), tolerance = 1e-5)
  expect_equal(unname(m_r[, 1:h, drop = FALSE]), unname(m_l11), tolerance = 1e-5)
  expect_equal(unname(m_r[, (h + 1):(2 * h), drop = FALSE]), unname(m_l12), tolerance = 1e-5)

  # raw-layer output: rows labeled layer 11 hold layer-11 values
  raw <- textEmbedRawLayers(tibble::tibble(texts = texts),
                            model = "bert-base-uncased", layers = 11:12)
  tok_raw <- raw$context_tokens$texts[[1]]
  tok11 <- tok_raw[tok_raw$layer_number == 11, grep("^Dim", names(tok_raw))]
  expect_equal(unname(colMeans(as.matrix(tok11))), unname(m_l11[1, ]), tolerance = 1e-5)
})

test_that("long texts embed without truncation; batch_size_segments does not change results", {
  skip_on_cran()

  # > 5,000 words, varied sentences
  set.seed(42)
  words <- c("happy", "calm", "worried", "tired", "hopeful", "angry", "content",
             "nervous", "proud", "lonely", "excited", "grateful")
  long_text <- paste(
    replicate(450, paste0(
      "I feel ", paste(sample(words, sample(3:9, 1), replace = TRUE), collapse = " and "),
      " when I think about my life."
    )),
    collapse = " "
  )
  expect_gt(length(strsplit(long_text, " ")[[1]]), 5000)

  t0 <- Sys.time()
  emb_long <- textEmbed(long_text, model = "bert-base-uncased",
                        embedding_style = "dlatk",
                        batch_size_segments = 32)
  t_long <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  m_long <- dims_only(emb_long$texts$texts)
  expect_true(all(is.finite(m_long)))

  # embedding only the first part gives a clearly different vector
  # (i.e., the full text was not silently truncated to its beginning)
  prefix <- substr(long_text, 1, 2000)
  emb_prefix <- textEmbed(prefix, model = "bert-base-uncased",
                          embedding_style = "dlatk",
                          batch_size_segments = 32)
  expect_gt(max(abs(m_long - dims_only(emb_prefix$texts$texts))), 1e-4)

  # batch_size_segments only affects speed, not results
  emb_short_b1 <- textEmbed(dlatk_test_texts[1:2], model = "bert-base-uncased",
                            embedding_style = "dlatk", batch_size_segments = 1)
  emb_short_b32 <- textEmbed(dlatk_test_texts[1:2], model = "bert-base-uncased",
                             embedding_style = "dlatk", batch_size_segments = 32)
  expect_equal(dims_only(emb_short_b1$texts$texts),
               dims_only(emb_short_b32$texts$texts),
               tolerance = 1e-4)

  # on a GPU (incl. Apple Silicon mps) with batch_size_segments = 32 this
  # should take well under a minute; generous bound to avoid flakiness
  if (!is_osx() || reticulate::py_eval("__import__('torch').backends.mps.is_available()")) {
    expect_lt(t_long, 300)
  }
})
