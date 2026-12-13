## Dependency parses written by hand, in the UD scheme UDPipe produces.
ud <- function(id, words, lemma, upos, head, rel, feats = NA, doc = "d1") {
  n <- length(words)
  data.frame(
    doc_id = doc, paragraph_id = 1L, sentence_id = id,
    sentence = paste(words, collapse = " "),
    token_id = as.character(seq_len(n)), token = words, lemma = lemma, upos = upos,
    head_token_id = as.character(head), dep_rel = rel,
    feats = if (length(feats) == 1) rep(feats, n) else feats,
    docSelected = TRUE, stringsAsFactors = FALSE
  )
}

lexicon <- c(dirty = -1, friendly = 1, clean = 1, spacious = 1, great = 1, love = 1,
             leak = -1, small = -1, rude = -1, disaster = -1)

links_of <- function(env, s, mw = NULL) {
  l <- env$aspectLinks(s, lexicon, c("not", "never", "no"), "lemma", mw)
  sort(paste(l$aspect, l$opinion, l$polarity, l$rule, sep = "|"))
}

sentences <- list(
  dirty = ud(1, c("a", "dirty", "room"), c("a", "dirty", "room"), c("DET", "ADJ", "NOUN"),
             c(3, 3, 0), c("det", "amod", "root")),
  friendly = ud(2, c("the", "staff", "was", "friendly"), c("the", "staff", "be", "friendly"),
                c("DET", "NOUN", "AUX", "ADJ"), c(2, 4, 4, 0), c("det", "nsubj", "cop", "root")),
  disaster = ud(3, c("the", "stay", "was", "a", "disaster"), c("the", "stay", "be", "a", "disaster"),
                c("DET", "NOUN", "AUX", "DET", "NOUN"), c(2, 5, 5, 5, 0),
                c("det", "nsubj", "cop", "det", "root")),
  notclean = ud(4, c("the", "room", "was", "not", "clean"), c("the", "room", "be", "not", "clean"),
                c("DET", "NOUN", "AUX", "PART", "ADJ"), c(2, 5, 5, 5, 0),
                c("det", "nsubj", "cop", "advmod", "root"),
                feats = c(NA, NA, NA, "Polarity=Neg", NA)),
  didnt = ud(5, c("we", "did", "n't", "love", "the", "view"), c("we", "do", "not", "love", "the", "view"),
             c("PRON", "AUX", "PART", "VERB", "DET", "NOUN"), c(4, 4, 4, 0, 6, 4),
             c("nsubj", "aux", "advmod", "root", "det", "obj")),
  spacious = ud(6, c("clean", "and", "spacious", "room"), c("clean", "and", "spacious", "room"),
                c("ADJ", "CCONJ", "ADJ", "NOUN"), c(4, 3, 1, 0), c("amod", "cc", "conj", "root")),
  service = ud(7, c("staff", "and", "service", "were", "great"), c("staff", "and", "service", "be", "great"),
               c("NOUN", "CCONJ", "NOUN", "AUX", "ADJ"), c(5, 3, 1, 5, 0),
               c("nsubj", "cc", "conj", "cop", "root")),
  rooms_staff = ud(8, c("clean", "rooms", "and", "staff"), c("clean", "room", "and", "staff"),
                   c("ADJ", "NOUN", "CCONJ", "NOUN"), c(2, 0, 4, 2), c("amod", "root", "cc", "conj")),
  but_small = ud(9, c("the", "room", "was", "clean", "but", "small"), c("the", "room", "be", "clean", "but", "small"),
                 c("DET", "NOUN", "AUX", "ADJ", "CCONJ", "ADJ"), c(2, 4, 4, 0, 6, 4),
                 c("det", "nsubj", "cop", "root", "cc", "conj")),
  loved = ud(10, c("we", "loved", "the", "view"), c("we", "love", "the", "view"),
             c("PRON", "VERB", "DET", "NOUN"), c(2, 0, 4, 2), c("nsubj", "root", "det", "obj")),
  leaked = ud(11, c("the", "shower", "leaked"), c("the", "shower", "leak"),
              c("DET", "NOUN", "VERB"), c(2, 3, 0), c("det", "nsubj", "root")),
  looked = ud(12, c("the", "room", "looked", "clean"), c("the", "room", "look", "clean"),
              c("DET", "NOUN", "VERB", "ADJ"), c(2, 3, 0, 3), c("det", "nsubj", "root", "xcomp")),
  hotel_staff = ud(13, c("hotel", "staff", "was", "rude"), c("hotel", "staff", "be", "rude"),
                   c("NOUN", "NOUN", "AUX", "ADJ"), c(2, 4, 4, 0), c("compound", "nsubj", "cop", "root"))
)

test_that("aspect links follow the dependency rules", {
  env <- app_env("tallSentiment.R")
  expect_equal(links_of(env, sentences$dirty), "room|dirty|-1|amod")
  expect_equal(links_of(env, sentences$friendly), "staff|friendly|1|predicate")
  expect_equal(links_of(env, sentences$disaster), "stay|disaster|-1|predicate")
  expect_equal(links_of(env, sentences$notclean), "room|not clean|-1|predicate")
  expect_equal(links_of(env, sentences$didnt), "view|not love|-1|verb")
  expect_equal(links_of(env, sentences$spacious), c("room|clean|1|amod", "room|spacious|1|conj"))
  expect_equal(links_of(env, sentences$service), c("service|great|1|conj", "staff|great|1|predicate"))
  expect_equal(links_of(env, sentences$rooms_staff), "room|clean|1|amod")
  expect_equal(links_of(env, sentences$but_small), c("room|clean|1|predicate", "room|small|-1|conj"))
  expect_equal(links_of(env, sentences$loved), "view|love|1|verb")
  expect_equal(links_of(env, sentences$leaked), "shower|leak|-1|verb")
  expect_equal(links_of(env, sentences$looked), "room|clean|1|xcomp")
  expect_equal(links_of(env, sentences$hotel_staff), "staff|rude|-1|predicate")
})

test_that("a noun inside a multiword is reported as the multiword", {
  nlp <- app_env("tallNLP.R")
  env <- app_env("tallSentiment.R")
  env$withoutMultiwords <- nlp$withoutMultiwords
  s <- ud(1, c("the", "front", "desk", "was", "rude"), c("the", "front", "desk", "be", "rude"),
          c("DET", "NOUN", "NOUN", "AUX", "ADJ"), c(3, 3, 5, 5, 0),
          c("det", "compound", "nsubj", "cop", "root"))
  merged <- s
  merged$lemma_original_nomultiwords <- s$lemma
  merged$token_original_nomultiwords <- s$token
  merged$upos_original <- s$upos
  merged$lemma[2] <- "front desk"
  merged$upos[2:3] <- c("MULTIWORD", "NGRAM_MERGED")
  mw <- env$aspectMultiwordLabels(merged)
  expect_equal(mw, c(NA, "front desk", "front desk", NA, NA))
  expect_equal(links_of(env, nlp$withoutMultiwords(merged), mw), "front desk|rude|-1|predicate")
})

test_that("aspect summary ranks aspects, adds the user's and reports the missing ones", {
  env <- app_env("tallSentiment.R")
  room2 <- ud(2, c("the", "room", "was", "spacious"), c("the", "room", "be", "spacious"),
              c("DET", "NOUN", "AUX", "ADJ"), c(2, 4, 4, 0), c("det", "nsubj", "cop", "root"))
  staff <- sentences$friendly
  staff$sentence_id <- 3L
  tree <- rbind(sentences$dirty, room2, staff)
  links <- env$aspectLinks(tree, lexicon, "not", "lemma")
  res <- env$aspectSummary(links, tree, n_aspects = 1, user_aspects = c("Staff ", "wifi"))
  expect_setequal(res$aspects$aspect, c("room", "staff"))
  room <- res$aspects[res$aspects$aspect == "room", ]
  expect_equal(c(room$positive, room$negative, room$score, room$mentions), c(1, 1, 0, 2))
  expect_equal(res$missing, "wifi")
  expect_equal(room$top_positive, "spacious")
  expect_true(all(abs(res$occurrences$polarity) == 1))
  expect_equal(nrow(res$pairs), 3)
})
