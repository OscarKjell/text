library(text)
library(tibble)
library(testthat)

context("Installation and Embedding of text and retrieval of word embeddings")

## helper function to skip tests if we don't have the 'foo' module
#skip_if_no_transformers <- function() {
#  have_transformers <- reticulate::py_module_available("transformers")
#  if (!have_transformers) {
#    skip("transformers not available for testing")
#  }
#}
#skip_if_no_torch <- function() {
#  have_torch <- reticulate::py_module_available("torch")
#  if (!have_torch) {
#    skip("torch not available for testing")
#  }
#}

test_that("textEmbed handling NAs", {
  skip_on_cran()

  embeddings_with_NA_DLATK <- text::textEmbed(
    texts = c(
    "hej",
    NA,
    "hej jag heter na",
    "",
    " ",
    "    ",
    "NA",
    "Im NA"
  ),
  aggregation_from_tokens_to_word_types = "mean")


  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][1], -0.04640492, tolerance = 0.0001)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][2], NaN)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][3], 0.251202, tolerance = 0.0001)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][4], NaN)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][5], NaN)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][6], NaN)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][7], -0.4291943, tolerance = 0.0001)
  testthat::expect_equal(embeddings_with_NA_DLATK$texts$texts[2][[1]][8], -0.4003294, tolerance = 0.0001)



  })



test_that("textEmbedLayerAggregation 'all': layer =  aggregate_tokens = 'mean' produces aggregated word embeddings", {
  skip_on_cran()

  aggregated_embeddings1 <- textEmbedLayerAggregation(
    word_embeddings_layers = raw_embeddings_1$context_tokens,
    layers = 11:12,
    aggregation_from_layers_to_tokens = "mean",
    aggregation_from_tokens_to_texts = "normalize",
    return_tokens = FALSE # If this is true there is an error!
  )

  expect_is(aggregated_embeddings1$harmonywords[[2]][1], "numeric")
  expect_true(tibble::is_tibble(aggregated_embeddings1$harmonywords))
  expect_equal(aggregated_embeddings1$harmonywords[2][[1]][1], -0.1080035, tolerance = 0.0001)
  length_dims_mean <- length(aggregated_embeddings1[[1]])

  aggregated_embeddings_con <- textEmbedLayerAggregation(raw_embeddings_1$context_tokens,
    layers = 11:12,
    aggregation_from_layers_to_tokens = "concatenate",
    aggregation_from_tokens_to_texts = "mean",
    return_tokens = FALSE #
  )
  length_dims_con <- length(aggregated_embeddings_con[[1]])
  expect_true((2 * length_dims_mean -1) == length_dims_con)
  expect_equal(aggregated_embeddings_con$harmonywords[2][[1]][1], 0.05013836, tolerance = 0.0001)

  # Expect error
  expect_error(aggregated_embeddings <- textEmbedLayerAggregation(raw_embeddings_1$context_tokens,
    layers = 0:3,
    aggregation_from_layers_to_tokens = "mean",
    aggregation_from_tokens_to_texts = "mean"
  ))
})

test_that("textEmbedLayerAggregation 1:2 'min' tokens_select = '[CLS]' produces aggregated word embeddings", {
  skip_on_cran()

  aggregated_embeddings2 <- textEmbedLayerAggregation(raw_embeddings_1$context_tokens,
    layers = 11:12,
    aggregation_from_layers_to_tokens = "concatenate",
    aggregation_from_tokens_to_texts = "min",
    tokens_select = "[CLS]",
    return_tokens = FALSE
  )

  expect_is(aggregated_embeddings2$harmonywords[[2]][1], "numeric")
  expect_true(tibble::is_tibble(aggregated_embeddings2$harmonywords))
  expect_equal(aggregated_embeddings2$harmonywords[2][[1]][1], -0.4454989, tolerance = 0.0001)
})

test_that("textEmbedLayerAggregation 1:2 'max' tokens_deselect = '[CLS]' produces aggregated word embeddings", {
  skip_on_cran()

  # skip_on_cran() library(purrr)
  aggregated_embeddings3 <- textEmbedLayerAggregation(raw_embeddings_1$context_tokens,
    layers = "all",
    aggregation_from_tokens_to_texts = "max",
    tokens_deselect = c("[CLS]"),
    return_tokens = FALSE
  )

  expect_is(aggregated_embeddings3$harmonywords[[2]][1], "numeric")
  expect_true(tibble::is_tibble(aggregated_embeddings3$harmonywords))
  expect_equal(aggregated_embeddings3$harmonywords[2][[1]][1], 1.916735, tolerance = 0.0001)
})

test_that("textEmbedStatic with example space", {
  skip_on_cran()

  # Create example space
  words <- c("happy", "joy", "smile")
  Dim1 <- c(0.1, 4, 7)
  Dim2 <- c(2, 5, 8)
  Dim3 <- c(3, 6, 9)
  test_space <- tibble(words, Dim1, Dim2, Dim3)
  test_space
  # Create example data
  word_response <- c("happy", "joy smile", "adfae", NA, "")
  rating_response <- c(25, 30, 30, 2, 10)
  tibble_response <- tibble(word_response, rating_response)
  tibble_response

  # Test function
  test_result <- textEmbedStatic(
    df = tibble_response,
    space = test_space,
    tk_df = "null",
    aggregation_from_tokens_to_texts = "mean"
  )
  test_result

  expect_is(test_result$word_response[[1]][[1]], "numeric")
  expect_is(test_result, "list")
  expect_equal(test_result$word_response$Dim1[[1]], 0.1)
})


test_that("textEmbedRawLayers contexts=TRUE, decontextualize = FALSE returns a list", {
  skip_on_cran()

  textrpp_initialize()

  text_to_test_import1 <- c("test this", "hope it works")
  text_to_test_import2 <- c("I am happy", "Let us go")
  x <- tibble::tibble(text_to_test_import1, text_to_test_import2)

  embeddings1 <- text::textEmbedRawLayers(x,
    model = "bert-base-uncased",
    decontextualize = FALSE,
    return_tokens = TRUE
    #,
    #layers = "all"
  )

  # Is the first value there and numeric
  expect_that(embeddings1[[1]][[1]][[1]][[2]][[1]], is.character)
  # If below line fail it might be because the output in huggingface has changed,
  # so that 770 needs to be something else
  expect_that(ncol(embeddings1[[1]][[1]][[1]]), equals(772))
  expect_equal(embeddings1[[1]][[1]][[1]][[5]][1], -0.1259556, tolerance = 0.0001)
})

test_that("textEmbedRawLayers bert-base-uncased contexts=FALSE, decontexts = TRUE returns a list", {
  skip_on_cran()


  text_to_test_import1 <- c("jag mår bra", "vad händer")
  text_to_test_import2 <- c("ön är vacker", "molnen svävar")
  x <- tibble::tibble(text_to_test_import1, text_to_test_import2)

  # TO DO (try setting device to other settings)
  embeddings2 <- text::textEmbedRawLayers(
    texts = x,
    model = "bert-base-uncased",
    word_type_embeddings = TRUE,
    decontextualize = TRUE,
    layers = "all",
    device = "cpu"
  )
  testthat::expect_that(embeddings2, testthat::is_a("list"))

  # Is the first value there and numeric
  testthat::expect_that(embeddings2[[1]][[1]][[1]][[1]][[1]], is.character)
  # If below line fail it might be because the output in huggingface has changed,
  # so that 770 needs to be something else
  testthat::expect_that(ncol(embeddings2[[1]][[1]][[1]]), testthat::equals(771))
})

test_that("textEmbed", {
  skip_on_cran()

  textrpp_initialize()

  text_to_test_import1 <- c("test this", "hope it works")
  text_to_test_import2 <- c("I am happy", "Let us go")
  x <- tibble::tibble(text_to_test_import1, text_to_test_import2)

  ### testing for me
  embeddings_decontextsT <- text::textEmbed(
    x,
    model = "bert-base-uncased",
    aggregation_from_layers_to_tokens = "concatenate",
    aggregation_from_tokens_to_texts = "mean",
    aggregation_from_tokens_to_word_types = "mean",
    decontextualize = TRUE
  )

  single_context_embeddingsT <- text::textEmbed(
    x,
    model = "bert-base-uncased",
    # aggregation_from_layers_to_tokens = "concatenate",
    # aggregation_from_tokens_to_texts = "mean",
    decontextualize = FALSE
  )

  embeddings_decontextsF <- textEmbed(
    x,
    model = "bert-base-uncased",
    decontextualize = FALSE
  )


  short_text_embedding <- text::textEmbed(
    texts = c("how are you?", "fine"),
    model = "bert-base-uncased"
  )
  expect_that(embeddings_decontextsT, is_a("list"))
  expect_that(single_context_embeddingsT, is_a("list"))
  expect_that(embeddings_decontextsF, is_a("list"))
  expect_equal(embeddings_decontextsF[[2]][[1]][[2]][[1]], -0.002111321, tolerance = 0.0001)
  expect_equal(embeddings_decontextsF[[2]][[1]][[2]][[2]], 0.579, tolerance = 0.001)
  expect_equal(embeddings_decontextsF[[2]][[1]][[3]][[1]], -0.2463575, tolerance = 0.0001)
  expect_equal(embeddings_decontextsF[[2]][[1]][[3]][[2]], -0.2368967, tolerance = 0.001)


  long_text_test <- c("Humour (British English) or humor (American English; see spelling differences) is the tendency to experiences to provoke laughter and provide amusement. The term derives from the humoral medicine of the ancient Greeks, which taught that the balance of fluids in the human body, known as humours (Latin: humor, body fluid), controlled human health and emotion. People of all ages and cultures respond to humour. Most people are able to experience humour—be amused, smile or laugh at something funny (such as a pun or joke)—and thus are considered to have a sense of humour. The hypothetical person lacking a sense of humour would likely find the behaviour inducing it to be inexplicable, strange, or even irrational. Though ultimately decided by personal taste, the extent to which a person finds something humorous depends on a host of variables, including geographical location, culture, maturity, level of education, intelligence and context. For example, young children may favour slapstick such as Punch and Judy puppet shows or the Tom and Jerry cartoons, whose physical nature makes it accessible to them. By contrast, more sophisticated forms of humour such as satire require an understanding of its social meaning and context, and thus tend to appeal to a more mature audience. Humour (British English) or humor (American English; see spelling differences) is the tendency of experiences to provoke laughter and provide amusement. The term derives from the humoral medicine of the ancient Greeks, which taught that the balance of fluids in the human body, known as humours (Latin: humor, body fluid), controlled human health and emotion. People of all ages and cultures respond to humour. Most people are able to experience humour—be amused, smile or laugh at something funny (such as a pun or joke)—and thus are considered to have a sense of humour. The hypothetical person lacking a sense of humour would likely find the behaviour inducing it to be inexplicable, strange, or even irrational. Though ultimately decided by personal taste, the extent to which a person finds something humorous depends on a host of variables, including geographical location, culture, maturity, level of education, intelligence and context. For example, young children may favour slapstick such as Punch and Judy puppet shows or the Tom and Jerry cartoons, whose physical nature makes it accessible to them. By contrast, more sophisticated forms of humour such as satire require an understanding of its social meaning and context, and thus tend to appeal to a more mature audience. Humour (British English) or humor (American English; see spelling differences) is the tendency of experiences to provoke laughter and provide amusement. The term derives from the humoral medicine of the ancient Greeks, which taught that the balance of fluids in the human body, known as humours (Latin: humor, body fluid), controlled human health and emotion. People of all ages and cultures respond to humour. Most people are able to experience humour—be amused, smile or laugh at something funny (such as a pun or joke)—and thus are considered to have a sense of humour. The hypothetical person lacking a sense of humour would likely find the behaviour inducing it to be inexplicable, strange, or even irrational. Though ultimately decided by personal taste, the extent to which a person finds something humorous depends on a host of variables, including geographical location, culture, maturity, level of education, intelligence and context. For example, young children may favour slapstick such as Punch and Judy puppet shows or the Tom and Jerry cartoons, whose physical nature makes it accessible to them. By contrast, more sophisticated forms of humour such as satire require an understanding of its social meaning and context, and thus tend to appeal to a more mature audience.")
  long_text_test_final <- c(long_text_test, "how are you?", long_text_test)
  long_text_embedding <- text::textEmbed(
    texts = long_text_test_final,
    model = "bert-base-uncased"
  )

  expect_that(long_text_embedding, is_a("list"))
  # Reference values updated after fixing the long-text truncation bug:
  # texts longer than one 510-token segment previously only had their FIRST
  # segment embedded (old reference: -0.4674887); all segments now count.
  expect_equal(long_text_embedding$texts$texts$Dim1_texts[1], -0.39903765, tolerance = 0.0001)
  expect_equal(long_text_embedding$texts$texts$Dim1_texts[2], -0.1597634, tolerance = 0.0001)
  expect_equal(long_text_embedding$texts$texts$Dim1_texts[3], -0.39903765, tolerance = 0.0001)
  # the two identical long texts must agree exactly
  expect_equal(long_text_embedding$texts$texts$Dim1_texts[1],
               long_text_embedding$texts$texts$Dim1_texts[3])

})


test_that("textDimName", {
  skip_on_cran()

  w_e_T <- textDimName(word_embeddings_4$texts, dim_names = FALSE)
  expect_equal(colnames(w_e_T$harmonywords)[1], "Dim1")

  w_e_F <- textDimName(w_e_T, dim_names = TRUE)
  expect_equal(colnames(w_e_F$harmonywords)[1], "Dim1_harmonywords")

  w_e_T_names <- textDimName(w_e_T, dim_names = TRUE, name = "test")
  expect_equal(colnames(w_e_T_names$harmonywords)[1], "Dim1_test")

})


test_that("textTokenize", {
  skip_on_cran()

  # To do: try setting device to default/NULL.
  tokens <- textTokenize("hello are you?", model = "bert-base-uncased", device = "cpu")
  expect_equal(tokens[[1]]$tokens[2], "hello")

  textModelsRemove("bert-base-uncased")
})

test_that("textEmbed: long texts keep all segments; return_tokens = FALSE; data.frame input", {
  skip_on_cran()

  # 1. Texts longer than one 510-token segment that differ only AFTER the
  #    first segment must get different embeddings and all their tokens back
  #    (regression test: only the first segment used to be embedded).
  base <- paste(rep("The sun rises over the quiet valley and the birds start to sing.", 40),
                collapse = " ")
  tA <- paste(base, paste(rep("Later a violent storm arrived with thunder and heavy rain.", 12),
                          collapse = " "))
  tB <- paste(base, paste(rep("Afterwards the festival continued with music and dancing crowds.", 12),
                          collapse = " "))
  emb_long <- text::textEmbed(c(tA, tB),
                              model = "bert-base-uncased",
                              keep_token_embeddings = TRUE)
  e <- dplyr::select(emb_long$texts$texts, dplyr::starts_with("Dim"))
  expect_gt(max(abs(as.numeric(e[1, ]) - as.numeric(e[2, ]))), 1e-4)
  expect_gt(nrow(emb_long$tokens$texts[[1]]), 600) # all segments, not ~512

  # 2. textEmbedRawLayers(return_tokens = FALSE) runs and drops the tokens column
  raw_nt <- text::textEmbedRawLayers(
    texts = tibble::tibble(t = c("hello world", "what a nice day")),
    model = "bert-base-uncased",
    return_tokens = FALSE
  )
  tb <- raw_nt$context_tokens[[1]][[1]]
  expect_false("tokens" %in% names(tb))
  expect_true(any(grepl("^Dim", names(tb))))

  # 3. A plain data.frame keeps its own columns (it used to be nested into a
  #    single column, and every batch failed with an empty error message)
  df <- data.frame(satis = c("i am happy", "life is good"), stringsAsFactors = FALSE)
  emb_df <- text::textEmbed(df, model = "bert-base-uncased")
  expect_equal(nrow(emb_df$texts$satis), 2)
  expect_true(all(is.finite(as.matrix(
    dplyr::select(emb_df$texts$satis, dplyr::starts_with("Dim"))
  ))))

  # 4. Word-type embeddings are only computed when requested
  emb_nowt <- text::textEmbed(c("happy joyful life", "sad tired day"),
                              model = "bert-base-uncased")
  expect_equal(length(emb_nowt$word_types), 0)
  emb_wt <- text::textEmbed(c("happy joyful life", "sad tired day"),
                            model = "bert-base-uncased",
                            aggregation_from_tokens_to_word_types = "mean")
  expect_gt(nrow(emb_wt$word_types$texts), 3)
})
