# permuted_blocks: every block is balanced for 1:1
res = permuted_blocks(50, block_sizes = c(2, 4, 6), seed = 1)
counts = table(res$block, res$arm)
expect_true(all(counts[, "A"] == counts[, "B"]))
expect_true(all(rowSums(counts) == res$block_size[!duplicated(res$block)]))
expect_true(nrow(res) >= 50 && nrow(res) < 50 + 6)
expect_equal(res$id, seq_len(nrow(res)))

# only the requested block sizes are used, and more than one of them
expect_true(all(res$block_size %in% c(2, 4, 6)))
expect_true(length(unique(res$block_size)) > 1L)

# fixed block size
res_fixed = permuted_blocks(10, block_sizes = 4, seed = 1)
expect_true(all(res_fixed$block_size == 4))
expect_equal(nrow(res_fixed), 12L)

# 2:1 ratio holds in every block
res_ratio = permuted_blocks(60, c("Drug", "Placebo"), ratio = c(2, 1), block_sizes = c(3, 6), seed = 2)
counts = table(res_ratio$block, res_ratio$arm)
expect_true(all(counts[, "Drug"] == 2 * counts[, "Placebo"]))
expect_equal(levels(res_ratio$arm), c("Drug", "Placebo"))
expect_true(is.factor(res_ratio$arm))
expect_true(data.table::is.data.table(res_ratio))

# block_probs restricts which sizes are drawn
res_probs = permuted_blocks(40, block_sizes = c(2, 4), block_probs = c(0, 1), seed = 1)
expect_true(all(res_probs$block_size == 4))

# stratification gives an independent sequence per stratum
res_strata = permuted_blocks(10, strata = list(site = 1:3, sex = c("F", "M")), seed = 3)
expect_equal(names(res_strata), c("site", "sex", "id", "block", "block_size", "arm"))
per_stratum = table(res_strata$site, res_strata$sex)
expect_equal(dim(per_stratum), c(3L, 2L))
expect_true(all(per_stratum >= 10))
expect_equal(unique(res_strata$site), 1:3)
expect_equal(unique(res_strata$sex[res_strata$site == 1]), c("F", "M"))
by_block = split(res_strata$arm, list(res_strata$site, res_strata$sex, res_strata$block), drop = TRUE)
expect_true(all(vapply(by_block, function(x) sum(x == "A") == sum(x == "B"), logical(1))))

# seed gives reproducible output and leaves the global stream untouched
set.seed(10)
before = .Random.seed
expect_identical(permuted_blocks(20, block_sizes = c(2, 4), seed = 5), permuted_blocks(20, block_sizes = c(2, 4), seed = 5))
expect_identical(.Random.seed, before)

# errors
expect_error(permuted_blocks(0), class = "invalid_arg_error")
expect_error(permuted_blocks(2.5), class = "invalid_arg_error")
expect_error(permuted_blocks(Inf), class = "invalid_arg_error")
expect_error(permuted_blocks(10, arms = c("A", "A")), class = "invalid_arg_error")
expect_error(permuted_blocks(10, arms = c("A", NA)), class = "invalid_arg_error")
expect_error(permuted_blocks(10, ratio = c(1, 1, 1)), class = "invalid_ratio_error")
expect_error(permuted_blocks(10, ratio = c(1, 0.5)), class = "invalid_ratio_error")
expect_error(permuted_blocks(10, ratio = c(1, Inf)), class = "invalid_ratio_error")
expect_error(permuted_blocks(10, block_sizes = c(4, 5)), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, block_sizes = Inf), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, ratio = c(2, 1), block_sizes = 4), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, block_sizes = c(2, 4), block_probs = 1), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, block_sizes = c(2, 4), block_probs = c(-1, 2)), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, block_sizes = c(2, 4), block_probs = c(0, 0)), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, block_sizes = c(2, 4), block_probs = c(NA, 1)), class = "invalid_block_size_error")
expect_error(permuted_blocks(10, strata = list(1:2)), class = "invalid_strata_error")
expect_error(permuted_blocks(10, strata = c(site = 1)), class = "invalid_strata_error")
expect_error(permuted_blocks(10, strata = list(arm = 1:2)), class = "invalid_strata_error")
expect_error(permuted_blocks(10, strata = list(site = c("S1", "S1"))), class = "invalid_strata_error")
expect_error(permuted_blocks(10, strata = list(site = c("S1", NA))), class = "invalid_strata_error")

# complete_blocks: every block contains every treatment reps times
res_cb = complete_blocks(5, c("T1", "T2", "T3"), reps = 2, seed = 1)
expect_equal(nrow(res_cb), 5L * 3L * 2L)
expect_true(all(table(res_cb$block, res_cb$treatment) == 2L))
expect_equal(res_cb$unit, rep(1:6, 5))
expect_equal(levels(res_cb$treatment), c("T1", "T2", "T3"))
expect_true(data.table::is.data.table(res_cb))

# block labels
res_labels = complete_blocks(c("north", "south"), c("control", "fertiliser"), seed = 1)
expect_equal(unique(res_labels$block), c("north", "south"))
expect_true(all(table(res_labels$block, res_labels$treatment) == 1L))

# seed reproducibility
expect_identical(complete_blocks(3, 1:4, seed = 9), complete_blocks(3, 1:4, seed = 9))

# errors
expect_error(complete_blocks(0, c("T1", "T2")), class = "invalid_arg_error")
expect_error(complete_blocks(Inf, c("T1", "T2")), class = "invalid_arg_error")
expect_error(complete_blocks(c("a", "a"), c("T1", "T2")), class = "invalid_arg_error")
expect_error(complete_blocks(c("a", NA), c("T1", "T2")), class = "invalid_arg_error")
expect_error(complete_blocks(2, c("T1", "T1")), class = "invalid_arg_error")
expect_error(complete_blocks(2, c("T1", NA)), class = "invalid_arg_error")
expect_error(complete_blocks(2, character()), class = "invalid_arg_error")
expect_error(complete_blocks(2, c("T1", "T2"), reps = 0), class = "invalid_arg_error")
expect_error(complete_blocks(2, c("T1", "T2"), reps = Inf), class = "invalid_arg_error")
expect_true(is.integer(res$block_size))

# minimise: output structure
set.seed(1)
pts = data.frame(pid = 1:200, site = sample(c("S1", "S2", "S3"), 200, TRUE), sex = sample(c("F", "M"), 200, TRUE))
res_min = minimise(pts, factors = c("site", "sex"), seed = 1)
expect_true(data.table::is.data.table(res_min))
expect_equal(names(res_min), c("pid", "site", "sex", "arm", "score_A", "score_B", "reason"))
expect_equal(res_min$pid, 1:200)
expect_equal(levels(res_min$arm), c("A", "B"))
expect_true(all(res_min$reason %in% c("minimised", "tie", "random")))
expect_equal(res_min$reason[1], "tie")

# marginal balance is much better than simple randomisation
marginal_imbalance = function(x, arm) max(abs(table(x, arm)[, 1] - table(x, arm)[, 2]))
expect_true(marginal_imbalance(res_min$site, res_min$arm) <= 3)
expect_true(marginal_imbalance(res_min$sex, res_min$arm) <= 3)

# deterministic minimisation on one factor keeps every level within 1
res_det = minimise(pts, factors = "site", p = 1, seed = 2)
expect_true(marginal_imbalance(res_det$site, res_det$arm) <= 1)
expect_false(any(res_det$reason == "random"))

# scores are the weighted range of the hypothetical counts
existing = data.frame(site = c("S1", "S1", "S1", "S2"), sex = c("F", "F", "M", "F"), arm = c("A", "A", "B", "B"))
one = minimise(data.frame(site = "S1", sex = "F"), existing, factors = c("site", "sex"), weights = c(2, 1), p = 1)
# site S1: A = 2, B = 1 -> adding to A gives range 2, to B gives 0; sex F: A = 2, B = 1 -> 2 or 0
expect_equal(one$score_A, 2 * 2 + 2)
expect_equal(one$score_B, 0)
expect_equal(as.character(one$arm), "B")
expect_equal(one$reason, "minimised")

# existing allocations feed into later calls
first = minimise(pts[1:100, ], factors = c("site", "sex"), seed = 3)
second = minimise(pts[101:200, ], first, factors = c("site", "sex"), seed = 4)
site_counts = table(first$site, first$arm)[pts$site[101], ]
sex_counts = table(first$sex, first$arm)[pts$sex[101], ]
expect_equal(second$score_A[1], unname(abs(site_counts[1] + 1 - site_counts[2]) + abs(sex_counts[1] + 1 - sex_counts[2])))
expect_equal(second$score_B[1], unname(abs(site_counts[2] + 1 - site_counts[1]) + abs(sex_counts[2] + 1 - sex_counts[1])))
det_first = minimise(pts[1:100, ], factors = "site", p = 1, seed = 3)
det_both = rbind(det_first, minimise(pts[101:200, ], det_first, factors = "site", p = 1, seed = 4))
expect_true(marginal_imbalance(det_both$site, det_both$arm) <= 1)

# unequal ratio and three arms
res_ratio = minimise(pts, factors = c("site", "sex"), arms = c("Drug", "Placebo"), ratio = c(2, 1), seed = 5)
expect_equal(mean(res_ratio$arm == "Drug"), 2 / 3, tolerance = 0.05)
res_three = minimise(pts, factors = "sex", arms = c("X", "Y", "Z"), method = "variance", seed = 6)
expect_true(all(abs(table(res_three$arm) - 200 / 3) <= 3))
expect_equal(names(res_three)[5:7], c("score_X", "score_Y", "score_Z"))

# seed gives reproducible output and leaves the global stream untouched
set.seed(10)
before = .Random.seed
expect_identical(minimise(pts, factors = "site", seed = 7), minimise(pts, factors = "site", seed = 7))
expect_identical(.Random.seed, before)

# errors
expect_error(minimise(pts, factors = "age"), class = "invalid_arg_error")
expect_error(minimise(pts, factors = c("site", "site")), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", arms = "A"), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", arms = c("A", NA)), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", p = 1.5), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", weights = c(1, 1)), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", weights = Inf), class = "invalid_arg_error")
expect_error(minimise(pts, factors = "site", ratio = c(1, 0)), class = "invalid_ratio_error")
expect_error(minimise(pts, factors = "site", ratio = c(1, Inf)), class = "invalid_ratio_error")
expect_error(minimise(data.frame(site = c("S1", NA)), factors = "site"), class = "invalid_arg_error")
expect_error(minimise(res_min, factors = "site"), class = "invalid_arg_error")
expect_error(minimise(pts, data.frame(site = "S1", arm = "C"), factors = "site"), class = "invalid_arg_error")
expect_error(minimise(pts, data.frame(site = "S1"), factors = "site"), class = "invalid_arg_error")

# small weights are not spuriously tied
tiny_w = minimise(data.frame(site = "S1"), existing, factors = "site", weights = 1e-10, p = 1)
expect_equal(as.character(tiny_w$arm), "B")
expect_equal(tiny_w$reason, "minimised")

# conceal_allocation: blinded list hides allocation, key recovers it
alloc = permuted_blocks(10, c("Drug", "Placebo"), block_sizes = c(2, 4), strata = list(site = c("S01", "S02")), seed = 1)
concealed = conceal_allocation(alloc, by = "site", id_prefix = "TRIAL", seed = 1)
expect_equal(names(concealed), c("blinded", "key"))
expect_equal(names(concealed$blinded), c("participant_id", "site", "kit"))
expect_equal(nrow(concealed$blinded), nrow(alloc))
expect_equal(concealed$blinded$participant_id[1], sprintf("TRIAL-S01-%02d", 1L))
expect_equal(sum(grepl("^TRIAL-S02-", concealed$blinded$participant_id)), sum(alloc$site == "S02"))
expect_false(anyDuplicated(concealed$blinded$participant_id) > 0)
expect_false(anyDuplicated(concealed$blinded$kit) > 0)
expect_true(all(grepl("^K[1-9][0-9]{3}$", concealed$blinded$kit)))
expect_equal(concealed$key$arm[match(concealed$blinded$kit, concealed$key$kit)], alloc$arm)
expect_true(all(c("participant_id", "kit", "site", "block", "block_size", "arm") %in% names(concealed$key)))

# without by, IDs run over the whole list
plain = conceal_allocation(permuted_blocks(8, seed = 1), code_prefix = "", code_digits = 6, seed = 2)
expect_equal(names(plain$blinded), c("participant_id", "kit"))
expect_equal(plain$blinded$participant_id, sprintf("%d", 1:8))
expect_true(all(nchar(plain$blinded$kit) == 6))
expect_identical(conceal_allocation(alloc, by = "site", seed = 3), conceal_allocation(alloc, by = "site", seed = 3))

# empty allocations
empty_concealed = conceal_allocation(alloc[0L, ], by = "site", id_prefix = "TRIAL")
expect_equal(nrow(empty_concealed$blinded), 0L)
expect_equal(nrow(empty_concealed$key), 0L)
expect_equal(names(empty_concealed$blinded), c("participant_id", "site", "kit"))

# errors
expect_error(conceal_allocation(data.frame(x = 1)), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, by = "centre"), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, by = c("site", "site")), class = "invalid_arg_error")
expect_error(conceal_allocation(data.frame(site = c("S01", NA), arm = c("A", "B")), by = "site"), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, id_prefix = c("A", "B")), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, code_prefix = c("K", "M")), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, code_digits = 1), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, code_digits = 10), class = "invalid_arg_error")
expect_error(conceal_allocation(alloc, code_digits = Inf), class = "invalid_arg_error")
