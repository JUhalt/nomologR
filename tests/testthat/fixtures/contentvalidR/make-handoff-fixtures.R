# Generate contentvalidR handoff fixtures for nomologR's reader tests.
#
# Usage, once per producer version, each in its own R process:
#
#   git -C <contentvalidR-repo> worktree add <dir-060> v0.6.0
#   git -C <contentvalidR-repo> worktree add <dir-070> v0.7.0
#   git -C <contentvalidR-repo> worktree add <dir-080> v0.8.0
#   git -C <contentvalidR-repo> worktree add <dir-090> v0.9.0
#   Rscript make-handoff-fixtures.R <dir-060> <out-dir>
#   Rscript make-handoff-fixtures.R <dir-070> <out-dir>
#   Rscript make-handoff-fixtures.R <dir-080> <out-dir>
#   Rscript make-handoff-fixtures.R <dir-090> <out-dir>
#
# Each run loads one contentvalidR source tree with pkgload and writes that
# version's fixtures as handoff-<fit>-v<version>.rds. Separate processes
# matter: two versions of a package cannot be loaded into one R session.
#
# Every input is written out in this file, so the fixtures do not depend on
# any tag's example data. That is what makes the fixtures from different
# versions comparable: the same input, run through each producer. It also lets
# the script run from nomologR's repository, which has none of contentvalidR's
# data.
#
# Fit 4, the nine-expert panel, was added for 0.8.0. It is the one input whose
# decisions differ between producers: 0.8.0 applies Lynn's (1986) 7 of 9 where
# 0.7.0 and earlier compared the I-CVI with a rounded .78, which 7/9 = .778
# misses.
#
# Fit 1b, the walkthrough sort with keying recorded as checked and no item
# reversed, was added on 2026-09-27 at nomologR's request. It needs a producer
# that records keying (0.7.0 on), so older producers skip it.
#
# Fits 5, 5b and 5c, the item-objective congruence fits, were added on
# 2026-10-09 for the 1.0 release candidate. They need a producer that hands
# off the index of item-objective congruence, one row per item (0.99.0 on).
# Older producers wrote congruence handoffs too, but with the experts' mean
# rating under the label "target IOC" and, without a target mapping, one row
# per objective, which a reader of one row per item refuses. So they skip
# these fits.
#
# Fit 3b, the two-sided Delphi, was added on 2027-01-02 for 1.4.0. It needs a
# producer with a two-sided consensus rule (`disagree_cut`, 1.4.0 on), so older
# producers skip it.
#
# The fixtures are genuine producer output, never edited afterwards. One
# consequence: provenance$created records the day they were generated, so a
# regenerated file differs in that field (and in its md5) while every
# statistic stays identical.
#
# Requires pkgload. Everything else is base R and the contentvalidR source.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("usage: Rscript make-handoff-fixtures.R <contentvalidR-source> <out-dir>",
       call. = FALSE)
}
src <- args[[1]]
out <- args[[2]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)

suppressMessages(pkgload::load_all(src, quiet = TRUE, export_all = FALSE))
version <- as.character(utils::packageVersion("contentvalidR"))

# Keying and the response scale first appear in 0.7.0. Decided from the
# function itself rather than the version string, so the script says what the
# producer can actually express.
has_instrument <- all(c("reverse_keyed", "response_scale") %in%
                        names(formals(content_handoff)))

# The index of item-objective congruence, held to a criterion (`ioc_cut`),
# first appears in 0.99.0. Decided from the function itself, as above.
has_congruence_index <- "ioc_cut" %in% names(formals(expert_validity))

# The two-sided consensus rule first appears in 1.4.0. Decided the same way.
has_two_sided <- "disagree_cut" %in% names(formals(delphi_validity))

# ---------------------------------------------------------------------------
# 1. The walkthrough item sort: twelve items, twenty judges, three constructs.
#    These counts are the ones data-raw/build-walkthrough-data.R ships in
#    contentvalidR 0.7.0 (inst/extdata/walkthrough_sort.csv).
# ---------------------------------------------------------------------------
sort_counts <- list(
  EF1 = c(EF = 19, TF =  1, TA =  0), EF2 = c(EF = 18, TF =  1, TA =  1),
  EF3 = c(EF = 18, TF =  2, TA =  0), EF4 = c(EF = 18, TF =  2, TA =  0),
  EF5 = c(EF = 11, TF =  1, TA =  8), EF6 = c(EF = 15, TF =  3, TA =  2),
  TF1 = c(EF =  1, TF = 19, TA =  0), TF2 = c(EF =  2, TF = 17, TA =  1),
  TF3 = c(EF =  1, TF = 18, TA =  1), TF4 = c(EF =  4, TF = 16, TA =  0),
  TF5 = c(EF = 13, TF =  6, TA =  1), TF6 = c(EF =  2, TF = 18, TA =  0)
)
walkthrough_sort <- do.call(rbind, lapply(names(sort_counts), function(id) {
  counts <- sort_counts[[id]]
  data.frame(item = id, rater = seq_len(sum(counts)),
             target_construct = substr(id, 1, 2),
             assigned_construct = rep(names(counts), times = counts),
             stringsAsFactors = FALSE)
}))
reverse_worded <- c("EF2", "TF2")

sort_fit <- sort_validity(walkthrough_sort)
walkthrough <- if (has_instrument) {
  content_handoff(sort_fit, reverse_keyed = reverse_worded,
                  response_scale = c(1, 5))
} else {
  content_handoff(sort_fit)
}

# 1b. The same sort, with keying recorded as checked and no item reversed.
#     `reverse_keyed = character(0)` makes `keying` 1 for every item, which is
#     a different statement from `NA` (nobody said).
walkthrough_none_reversed <- if (has_instrument) {
  content_handoff(sort_fit, reverse_keyed = character(0),
                  response_scale = c(1, 5))
}

# ---------------------------------------------------------------------------
# 2. An expert relevance panel with Krippendorff's alpha, so panel_statistics
#    carries a row with a bootstrap interval. Eight experts, five items, the
#    1-4 relevance scale; identical to inst/extdata/expert_relevance_example.csv
#    in both tags.
# ---------------------------------------------------------------------------
relevance <- rbind(
  c(4, 4, 4, 3, 2), c(4, 4, 3, 3, 2), c(4, 4, 4, 3, 3), c(4, 4, 3, 2, 2),
  c(4, 3, 3, 3, 2), c(4, 4, 4, 2, 3), c(4, 4, 3, 3, 2), c(4, 3, 4, 3, 2)
)
colnames(relevance) <- paste0("Item", 1:5)
expert <- content_handoff(
  expert_validity(relevance, mode = "relevance", lo = 1, hi = 4,
                  agreement = "krippendorff", agreement_B = 200, seed = 7)
)

# ---------------------------------------------------------------------------
# 3. A three-round Delphi, built to reach every case a reader must handle:
#    S1  ordinary: rated in all three rounds, kappa defined;
#    S2  unanimous in rounds 2 and 3, so kappa is 0/0 and undefined, although
#        no expert changed their rating;
#    S3  set aside after reaching consensus in round 2, so its last round is 2;
#    S4  rated in round 1 only, so it has no pair of rounds at all;
#    S5  unanimous in round 2 only, so kappa is 0 however many experts kept
#        their rating.
# ---------------------------------------------------------------------------
delphi_long <- function(ratings, round) {
  do.call(rbind, lapply(names(ratings), function(item) {
    data.frame(expert = paste0("E", seq_along(ratings[[item]])), item = item,
               round = round, rating = ratings[[item]],
               stringsAsFactors = FALSE)
  }))
}
delphi_ratings <- rbind(
  delphi_long(list(S1 = c(4, 4, 3, 4, 2, 4, 3, 4), S2 = c(4, 4, 4, 3, 4, 4, 4, 4),
                   S3 = c(3, 4, 4, 3, 4, 3, 4, 4), S4 = c(2, 1, 2, 3, 1, 2, 2, 1),
                   S5 = c(3, 2, 3, 3, 2, 3, 2, 3)), 1),
  delphi_long(list(S1 = c(4, 4, 4, 4, 3, 4, 4, 4), S2 = rep(4, 8),
                   S3 = c(4, 4, 4, 4, 4, 3, 4, 4), S5 = rep(3, 8)), 2),
  delphi_long(list(S1 = c(4, 4, 4, 4, 3, 4, 4, 4), S2 = rep(4, 8),
                   S5 = c(3, 3, 4, 3, 3, 3, 4, 3)), 3)
)
delphi <- content_handoff(
  delphi_validity(delphi_ratings, lo = 1, hi = 4, consensus_threshold = 0.75,
                  B = 200, seed = 11)
)

# 3b. A two-round Delphi of twenty experts on a 1 to 9 scale, read with a
#     two-sided rule: consensus when at least 70% rate an item 7 or higher and
#     fewer than 15% rate it 3 or lower, and the mirror of that for consensus
#     against. In round 2:
#     T1  16 agree and 2 disagree (.80, .10): Consensus, carried forward;
#     T2  1 agrees and 15 disagree (.05, .75): Consensus against, held back;
#     T3  15 agree and 4 disagree (.75, .20): enough agree, but the minority is
#         too large, so No consensus, held back with a note on its I-CVI row;
#     T4  10 agree and 5 disagree (.50, .25): No consensus, held back.
two_sided_ratings <- function(counts) {
  # `counts` is how many experts gave each rating named.
  rep(as.integer(names(counts)), times = counts)
}
delphi_two_sided <- if (has_two_sided) {
  two_sided_long <- rbind(
    delphi_long(list(
      T1 = two_sided_ratings(c(`2` = 4, `5` = 6, `7` = 6, `8` = 4)),
      T2 = two_sided_ratings(c(`2` = 6, `3` = 5, `5` = 6, `8` = 3)),
      T3 = two_sided_ratings(c(`2` = 5, `5` = 4, `7` = 6, `8` = 5)),
      T4 = two_sided_ratings(c(`2` = 6, `5` = 6, `7` = 5, `9` = 3))), 1),
    delphi_long(list(
      T1 = two_sided_ratings(c(`2` = 2, `5` = 2, `7` = 4, `8` = 12)),
      T2 = two_sided_ratings(c(`2` = 12, `3` = 3, `5` = 4, `8` = 1)),
      T3 = two_sided_ratings(c(`2` = 4, `5` = 1, `7` = 4, `8` = 11)),
      T4 = two_sided_ratings(c(`2` = 5, `5` = 5, `7` = 6, `9` = 4))), 2)
  )
  content_handoff(
    delphi_validity(two_sided_long, lo = 1, hi = 9, agree_cut = 7,
                    consensus_threshold = 0.70, disagree_cut = 3,
                    max_minority = 0.15, B = 200, seed = 11)
  )
}

# ---------------------------------------------------------------------------
# 4. A nine-expert relevance panel, one item per count of experts rating it
#    relevant (3 or 4 on the 1-4 scale): N9 nine, N8 eight, N7 seven, N6 six.
#    N7 is the item whose decision depends on the producer version.
# ---------------------------------------------------------------------------
nine <- cbind(
  N9 = c(4, 4, 4, 4, 3, 4, 4, 4, 4),
  N8 = c(4, 4, 3, 4, 4, 3, 4, 2, 4),
  N7 = c(4, 3, 4, 2, 4, 3, 4, 4, 1),
  N6 = c(3, 4, 2, 4, 1, 3, 4, 2, 3)
)
expert_nine <- content_handoff(
  expert_validity(nine, mode = "relevance", lo = 1, hi = 4, agreement = "none")
)

# ---------------------------------------------------------------------------
# 5. Item-objective congruence with a target mapping: five experts rate each
#    of three items against three objectives as 1 (it measures the objective),
#    0 (unclear) or -1 (it does not). Each item was written for one objective,
#    and the index of item-objective congruence is half the difference between
#    the mean rating on that objective and the mean on the others:
#    C1  written for A: every expert gives 1 on A and -1 elsewhere, so the
#        index is 1, and B and C tie as its strongest competitor;
#    C2  written for B: the mean is .6 on B and .2 on both A and C, so the
#        index is .2, below the .70 criterion, and it is held back at Review
#        with a competitor note naming both tied objectives;
#    C3  written for C: the mean is 1 on C, -.6 on A and -1 on B, so the index
#        is .9, and A alone is its strongest competitor.
# ---------------------------------------------------------------------------
congruence_ratings <- list(
  C1 = cbind(A = c( 1,  1,  1,  1,  1), B = c(-1, -1, -1, -1, -1),
             C = c(-1, -1, -1, -1, -1)),
  C2 = cbind(A = c( 1,  0,  0,  0,  0), B = c( 1,  1,  1,  0,  0),
             C = c( 0,  1,  0,  0,  0)),
  C3 = cbind(A = c(-1, -1,  0, -1,  0), B = c(-1, -1, -1, -1, -1),
             C = c( 1,  1,  1,  1,  1))
)
written_for <- c(C1 = "A", C2 = "B", C3 = "C")
congruence <- do.call(rbind, lapply(names(congruence_ratings), function(id) {
  ratings <- congruence_ratings[[id]]
  data.frame(item = id, judge = rep(seq_len(nrow(ratings)), times = ncol(ratings)),
             objective = rep(colnames(ratings), each = nrow(ratings)),
             target_objective = written_for[[id]],
             score = as.vector(ratings), stringsAsFactors = FALSE)
}))
congruence_targeted <- if (has_congruence_index) {
  content_handoff(expert_validity(congruence, mode = "congruence"))
}

# 5b. The same ratings without the target mapping. No decision rule applies,
#     so every item is "Descriptive only", with the highest index among its
#     objectives as its one statistic. `keep` names that status, so all three
#     items are carried.
untargeted_fit <- if (has_congruence_index) {
  expert_validity(congruence[names(congruence) != "target_objective"],
                  mode = "congruence")
}
congruence_untargeted <- if (has_congruence_index) {
  content_handoff(untargeted_fit, keep = c("Supported", "Descriptive only"))
}

# 5c. The same fit handed off with the default `keep = "Supported"`: no item
#     is carried. It is a real producer object that a reader has to refuse.
congruence_untargeted_default_keep <- if (has_congruence_index) {
  content_handoff(untargeted_fit)
}

# ---------------------------------------------------------------------------
# Each name becomes part of a path in nomologR's source package,
# nomologR/tests/testthat/fixtures/contentvalidR/handoff-<fit>-v<version>.rds,
# which a tarball stores portably only up to 100 bytes (R CMD check notes a
# longer one). Fit 5c is therefore `congruence-untargeted-default`, for the
# default `keep`; its first name, ending in `-default-keep`, made a 101-byte
# path at 0.99.0.
fixtures <- list(`walkthrough-sort` = walkthrough,
                 `expert-krippendorff` = expert,
                 delphi = delphi,
                 `delphi-two-sided` = delphi_two_sided,
                 `expert-nine` = expert_nine,
                 `walkthrough-sort-none-reversed` = walkthrough_none_reversed,
                 `congruence-targeted` = congruence_targeted,
                 `congruence-untargeted` = congruence_untargeted,
                 `congruence-untargeted-default` = congruence_untargeted_default_keep)
fixtures <- Filter(Negate(is.null), fixtures)
for (fit in names(fixtures)) {
  path <- file.path(out, sprintf("handoff-%s-v%s.rds", fit, version))
  saveRDS(fixtures[[fit]], path)
  cat(sprintf("wrote %s\n", basename(path)))
}
