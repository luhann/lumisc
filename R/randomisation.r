#' Permuted block randomisation
#'
#' Generate a permuted block allocation list. Each block contains every arm in the proportions
#' given by `ratio`, in random order, so allocation stays balanced after each completed block.
#'
#' @param n Number of allocations required in each stratum.
#' @param arms Vector of arm labels.
#' @param ratio Positive whole-number allocation weights, one per arm. For example, `c(2, 1)` allocates twice as many to
#'   the first arm.
#' @param block_sizes Block sizes to use. Each must be a multiple of `sum(ratio)`. If more than one is given, the size of
#'   each block is sampled from them.
#' @param block_probs Optional sampling weights for `block_sizes`. Defaults to equal weights.
#' @param strata Optional named list of stratification factors, each giving that factor's levels. A separate sequence is
#'   generated for every combination of levels.
#' @param seed Optional seed. If given, the sequence is generated with this seed and the global random number stream is
#'   left unchanged.
#'
#' @details
#' Whole blocks are generated until there are at least `n` allocations, so a stratum can contain up to
#'   `max(block_sizes) - 1` more than `n`. Blocks are never truncated.
#'
#' @return
#' A data.table with one row per allocation. It has one column per stratification factor (if any), then `id` (the
#'   position within the stratum), `block` (the block number within the stratum), `block_size` and `arm` (a factor with
#'   levels `arms`).
#'
#' @examples
#' permuted_blocks(12, c("Drug", "Placebo"), block_sizes = c(2, 4, 6), seed = 1)
#' permuted_blocks(9, c("Drug", "Placebo"), ratio = c(2, 1), block_sizes = c(3, 6), strata = list(site = 1:2), seed = 1)
#' @seealso
#' [complete_blocks()]
#'
#' @keywords
#' datagen
#' @export
permuted_blocks = function(
  n,
  arms = c("A", "B"),
  ratio = rep(1, length(arms)),
  block_sizes = 2 * sum(ratio),
  block_probs = NULL,
  strata = NULL,
  seed = NULL
) {
  if (length(n) != 1L || !is_whole(n)) {
    rlang::abort("n must be a single positive whole number.", class = "invalid_arg_error")
  }
  if (!length(arms) || is.list(arms) || anyNA(arms) || anyDuplicated(arms)) {
    rlang::abort("arms must be a non-empty vector of unique non-missing labels.", class = "invalid_arg_error")
  }
  if (length(ratio) != length(arms) || !is_whole(ratio)) {
    rlang::abort("ratio must give one positive whole number per arm.", class = "invalid_ratio_error")
  }
  unit = sum(ratio)

  if (!is_whole(block_sizes) || any(block_sizes %% unit != 0)) {
    rlang::abort(paste("block_sizes must be positive multiples of sum(ratio) =", unit), class = "invalid_block_size_error")
  }
  block_sizes = as.integer(block_sizes)
  if (
    !is.null(block_probs) &&
      (!is.numeric(block_probs) ||
        length(block_probs) != length(block_sizes) ||
        anyNA(block_probs) ||
        !all(is.finite(block_probs)) ||
        any(block_probs < 0) ||
        sum(block_probs) <= 0)
  ) {
    rlang::abort(
      "block_probs must be non-negative finite weights of the same length as block_sizes with positive sum.",
      class = "invalid_block_size_error"
    )
  }

  if (!is.null(strata)) {
    if (!is.list(strata) || !length(strata) || !rlang::is_named(strata) || anyDuplicated(names(strata))) {
      rlang::abort("strata must be a non-empty list with unique names.", class = "invalid_strata_error")
    }
    if (any(names(strata) %in% c("id", "block", "block_size", "arm"))) {
      rlang::abort("strata names must not be id, block, block_size or arm.", class = "invalid_strata_error")
    }
    if (!all(lengths(strata)) || any(vapply(strata, \(x) is.list(x) || anyNA(x) || anyDuplicated(x) > 0L, logical(1)))) {
      rlang::abort(
        "Every stratification factor in strata must have at least one unique non-missing level.",
        class = "invalid_strata_error"
      )
    }
  }

  one_sequence = function() {
    sizes = block_sizes[sample.int(length(block_sizes), ceiling(n / min(block_sizes)), replace = TRUE, prob = block_probs)]
    sizes = sizes[seq_len(which(cumsum(sizes) >= n)[1L])]
    idx = unlist(lapply(sizes, function(size) rep(seq_along(arms), ratio * (size %/% unit))[sample.int(size)]))
    data.table::data.table(
      id = seq_along(idx),
      block = rep(seq_along(sizes), sizes),
      block_size = rep(sizes, sizes),
      arm = factor(arms[idx], levels = arms)
    )
  }

  if (is.null(strata)) {
    return(with_seed(seed, one_sequence()))
  }

  # reverse so the first stratification factor varies slowest
  grid = expand.grid(rev(strata), stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)[names(strata)]
  seqs = with_seed(seed, lapply(seq_len(nrow(grid)), function(i) one_sequence()))
  data.table::data.table(
    grid[rep(seq_len(nrow(grid)), vapply(seqs, nrow, integer(1))), , drop = FALSE],
    data.table::rbindlist(seqs)
  )
}


#' Randomised complete block design
#'
#' Randomly assign treatments to units within each block, so that every block receives every treatment `reps` times.
#'
#' @param blocks Either a single number giving how many blocks there are (labelled `1` to `blocks`), or a vector of
#'   unique block labels.
#' @param treatments Vector of unique treatment labels.
#' @param reps Number of times each treatment appears in each block.
#' @param seed Optional seed. If given, the design is generated with this seed and the global random number stream is
#'   left unchanged.
#'
#' @return
#' A data.table with one row per unit and the columns `block`, `unit` (position within the block) and `treatment` (a
#'   factor with levels `treatments`).
#'
#' @examples
#' complete_blocks(4, c("T1", "T2", "T3"), seed = 1)
#' complete_blocks(c("north", "south"), c("control", "fertiliser"), reps = 2, seed = 1)
#' @seealso
#' [permuted_blocks()]
#'
#' @keywords
#' datagen
#' @export
complete_blocks = function(blocks, treatments, reps = 1, seed = NULL) {
  if (length(blocks) == 1L && is.numeric(blocks)) {
    if (!is_whole(blocks)) {
      rlang::abort("A single numeric blocks must be a positive whole number.", class = "invalid_arg_error")
    }
    blocks = seq_len(blocks)
  }
  if (!length(blocks) || is.list(blocks) || anyNA(blocks) || anyDuplicated(blocks)) {
    rlang::abort("blocks must be a non-empty vector of unique non-missing labels.", class = "invalid_arg_error")
  }
  if (!length(treatments) || is.list(treatments) || anyNA(treatments) || anyDuplicated(treatments)) {
    rlang::abort("treatments must be a non-empty vector of unique non-missing labels.", class = "invalid_arg_error")
  }
  if (length(reps) != 1L || !is_whole(reps)) {
    rlang::abort("reps must be a single positive whole number.", class = "invalid_arg_error")
  }

  size = length(treatments) * reps
  idx = with_seed(seed, unlist(lapply(seq_along(blocks), function(i) rep(seq_along(treatments), reps)[sample.int(size)])))

  data.table::data.table(
    block = rep(blocks, each = size),
    unit = rep(seq_len(size), length(blocks)),
    treatment = factor(treatments[idx], levels = treatments)
  )
}


#' Minimisation
#'
#' Allocate participants to arms by Pocock-Simon minimisation, which keeps the arms balanced on the marginal totals of
#' each prognostic factor.
#'
#' @param new Data frame of participants to allocate, one per row. They are allocated in row order, and each allocation
#'   counts towards the balance for the rows after it.
#' @param existing Optional data frame of participants already allocated. It must contain the `factors` columns and an
#'   `arm` column. The output of a previous call can be passed straight in.
#' @param factors Names of the prognostic factor columns to balance on.
#' @param arms Vector of arm labels.
#' @param ratio Positive whole-number allocation weights, one per arm.
#' @param weights Non-negative weight for each factor in the total imbalance score.
#' @param method How imbalance within a factor level is measured across arms: `"range"` (largest minus smallest count)
#'   or `"variance"`.
#' @param p Probability of allocating to the arm with the lowest imbalance score. `p = 1` gives deterministic
#'   minimisation.
#' @param seed Optional seed. If given, allocation uses this seed and the global random number stream is left
#'   unchanged.
#'
#' @details
#' For each candidate arm, the new participant is hypothetically added to that arm. Then, for each factor, the counts in
#'   each arm at the participant's level of that factor are divided by `ratio`, and their imbalance is measured with
#'   `method`. The arm's score is the weighted sum of these imbalances over factors.
#'
#' With probability `p` the participant is allocated to the arm with the lowest score, otherwise to one of the other arms.
#'   Ties for the lowest score are broken at random. All random choices between arms are weighted by `ratio`. If every
#'   arm has the same score, the participant is allocated at random in proportion to `ratio`.
#'
#' Scaling counts by `ratio` is the usual extension to unequal allocation, but the allocation probabilities it gives are
#'   not constant over the course of the trial, so check its behaviour by simulation before using it with unequal ratios.
#'
#' @return
#' A data.table containing `new` with the added columns `arm` (a factor with levels `arms`), `score_<arm>` (the
#'   imbalance score for each candidate arm) and `reason`. `reason` is `"minimised"` when the single lowest-scoring arm
#'   was chosen, `"tie"` when the arm was chosen at random from several arms tied on the lowest score, and `"random"`
#'   when another arm was chosen with probability `1 - p`.
#'
#' @examples
#' participants = data.frame(
#'   site = sample(c("S01", "S02", "S03"), 30, replace = TRUE),
#'   sex = sample(c("F", "M"), 30, replace = TRUE)
#' )
#' allocated = minimise(participants, factors = c("site", "sex"), arms = c("Drug", "Placebo"), seed = 1)
#' table(allocated$site, allocated$arm)
#'
#' # allocate one more participant given those already allocated
#' minimise(data.frame(site = "S02", sex = "F"), allocated, factors = c("site", "sex"), arms = c("Drug", "Placebo"))
#' @references
#' Pocock SJ, Simon R (1975). Sequential treatment assignment with balancing for prognostic factors in the controlled
#'   clinical trial. *Biometrics*, 31(1), 103-115.
#' @seealso
#' [permuted_blocks()]
#'
#' @keywords
#' datagen
#' @export
minimise = function(
  new,
  existing = NULL,
  factors,
  arms = c("A", "B"),
  ratio = rep(1, length(arms)),
  weights = rep(1, length(factors)),
  method = c("range", "variance"),
  p = 0.8,
  seed = NULL
) {
  method = match.arg(method)
  n_arms = length(arms)
  if (!is.data.frame(new)) {
    rlang::abort("new must be a data frame.", class = "invalid_arg_error")
  }
  if (!is.character(factors) || !length(factors) || anyNA(factors) || anyDuplicated(factors) || !all(factors %in% names(new))) {
    rlang::abort("factors must name unique columns of new.", class = "invalid_arg_error")
  }
  if (n_arms < 2L || is.list(arms) || anyNA(arms) || anyDuplicated(arms)) {
    rlang::abort("arms must be a vector of at least two unique non-missing labels.", class = "invalid_arg_error")
  }
  added = c("arm", paste0("score_", arms), "reason")
  if (any(added %in% names(new))) {
    rlang::abort(paste("new must not contain the columns:", paste(added, collapse = ", ")), class = "invalid_arg_error")
  }
  if (length(ratio) != n_arms || !is_whole(ratio)) {
    rlang::abort("ratio must give one positive whole number per arm.", class = "invalid_ratio_error")
  }
  if (
    !is.numeric(weights) ||
      length(weights) != length(factors) ||
      anyNA(weights) ||
      !all(is.finite(weights)) ||
      any(weights < 0)
  ) {
    rlang::abort("weights must give one finite non-negative number per factor.", class = "invalid_arg_error")
  }
  if (!is.numeric(p) || length(p) != 1L || is.na(p) || p < 0 || p > 1) {
    rlang::abort("p must be a single probability.", class = "invalid_arg_error")
  }
  new = as.data.frame(new)

  if (is.null(existing)) {
    existing = new[0L, factors, drop = FALSE]
    existing_arm = integer()
  } else {
    if (!is.data.frame(existing) || !all(c(factors, "arm") %in% names(existing))) {
      rlang::abort("existing must be a data frame with the factors columns and an arm column.", class = "invalid_arg_error")
    }
    existing = as.data.frame(existing)
    existing_arm = match(as.character(existing[["arm"]]), as.character(arms))
    if (anyNA(existing_arm)) {
      rlang::abort("Every arm in existing must be one of arms.", class = "invalid_arg_error")
    }
  }
  if (anyNA(new[factors]) || anyNA(existing[factors])) {
    rlang::abort("factors must not contain missing values.", class = "invalid_arg_error")
  }

  # per factor: the level of each new participant, and a levels x arms matrix of existing counts
  new_level = matrix(0L, nrow(new), length(factors))
  counts = vector("list", length(factors))
  for (i in seq_along(factors)) {
    lv = unique(c(as.character(existing[[factors[i]]]), as.character(new[[factors[i]]])))
    existing_level = match(as.character(existing[[factors[i]]]), lv)
    new_level[, i] = match(as.character(new[[factors[i]]]), lv)
    counts[[i]] = matrix(tabulate(existing_level + (existing_arm - 1L) * length(lv), length(lv) * n_arms), length(lv), n_arms)
  }

  imbalance = switch(method, range = function(x) max(x) - min(x), variance = stats::var)
  pick = function(set) set[sample.int(length(set), 1L, prob = ratio[set])]

  allocate = function() {
    arm = integer(nrow(new))
    scores = matrix(0, nrow(new), n_arms)
    reason = character(nrow(new))
    for (r in seq_len(nrow(new))) {
      for (i in seq_along(factors)) {
        # row k holds the counts at this level if the participant joined arm k, scaled by ratio
        hypothetical = (diag(n_arms) + rep(counts[[i]][new_level[r, i], ], each = n_arms)) / rep(ratio, each = n_arms)
        scores[r, ] = scores[r, ] + weights[i] * apply(hypothetical, 1L, imbalance)
      }
      tol = sqrt(.Machine$double.eps) * max(scores[r, ], sum(weights))
      best = which(scores[r, ] - min(scores[r, ]) <= tol)
      if (length(best) == n_arms) {
        arm[r] = pick(best)
        reason[r] = "tie"
      } else if (stats::runif(1L) < p) {
        arm[r] = pick(best)
        reason[r] = if (length(best) == 1L) "minimised" else "tie"
      } else {
        arm[r] = pick(setdiff(seq_len(n_arms), best))
        reason[r] = "random"
      }
      for (i in seq_along(factors)) {
        counts[[i]][new_level[r, i], arm[r]] = counts[[i]][new_level[r, i], arm[r]] + 1L
      }
    }
    list(arm = arm, scores = scores, reason = reason)
  }
  res = with_seed(seed, allocate())

  scores = as.data.frame(res$scores)
  names(scores) = paste0("score_", arms)
  data.table::data.table(new, arm = factor(arms[res$arm], levels = arms), scores, reason = res$reason)
}


#' Conceal an allocation list
#'
#' Split an allocation list into a blinded list, which gives each participant a random kit code and no arm, and an
#' unblinding key that maps each kit code back to its arm.
#'
#' @param allocations Data frame of allocations with an `arm` column, in the order they will be used, such as the output
#'   of [permuted_blocks()].
#' @param by Optional names of columns that define separate lists, usually the stratification factors. Participant IDs
#'   are numbered within each combination of these columns, and these are the only columns of `allocations` kept in
#'   the blinded list.
#' @param id_prefix Optional prefix for participant IDs, such as a trial acronym.
#' @param code_prefix Prefix for kit codes.
#' @param code_digits Number of digits in kit codes, up to 9. The first digit is 1-9 (no leading zeros), giving
#'   `9 * 10^(code_digits - 1)` possible codes. There must be at least as many possible codes as rows in `allocations`,
#'   and using several times as many makes codes harder to guess.
#' @param seed Optional seed. If given, kit codes are generated with this seed and the global random number stream is
#'   left unchanged.
#'
#' @details
#' Participant IDs are made by joining `id_prefix`, the values of the `by` columns and a zero-padded sequence number
#'   with `"-"`, for example `"TRIAL-S01-007"`. Kit codes are drawn at random without replacement, so they carry no
#'   information about the arm or the order of allocation.
#'
#' Only `participant_id`, the `by` columns and `kit` go in the blinded list, so block sizes, arms and any other columns
#'   of `allocations` stay in the key.
#'
#' @return
#' A list with two data.tables:
#'   * `blinded`: `participant_id`, the `by` columns and `kit`, for sites and the trial team.
#'   * `key`: `participant_id`, `kit` and every column of `allocations`, for the unblinded statistician or pharmacy.
#'
#' @examples
#' allocations = permuted_blocks(12, c("Drug", "Placebo"), block_sizes = c(2, 4), strata = list(site = c("S01", "S02")))
#' concealed = conceal_allocation(allocations, by = "site", id_prefix = "TRIAL", seed = 1)
#' concealed$blinded
#' concealed$key
#' @seealso
#' [permuted_blocks()]
#'
#' @export
conceal_allocation = function(allocations, by = NULL, id_prefix = NULL, code_prefix = "K", code_digits = 4, seed = NULL) {
  if (!is.data.frame(allocations) || !"arm" %in% names(allocations)) {
    rlang::abort("allocations must be a data frame with an arm column.", class = "invalid_arg_error")
  }
  if (
    !is.null(by) &&
      (!is.character(by) || anyNA(by) || anyDuplicated(by) || !all(by %in% names(allocations)) || "arm" %in% by)
  ) {
    rlang::abort("by must name unique columns of allocations other than arm.", class = "invalid_arg_error")
  }
  if (any(c("participant_id", "kit") %in% names(allocations))) {
    rlang::abort("allocations must not contain participant_id or kit columns.", class = "invalid_arg_error")
  }
  if (!is.null(id_prefix) && (!is.character(id_prefix) || length(id_prefix) != 1L || is.na(id_prefix))) {
    rlang::abort("id_prefix must be a single character string or NULL.", class = "invalid_arg_error")
  }
  if (!is.character(code_prefix) || length(code_prefix) != 1L || is.na(code_prefix)) {
    rlang::abort("code_prefix must be a single character string.", class = "invalid_arg_error")
  }
  if (length(code_digits) != 1L || !is_whole(code_digits) || code_digits > 9) {
    rlang::abort("code_digits must be a single whole number from 1 to 9.", class = "invalid_arg_error")
  }
  n = nrow(allocations)
  available = 9 * 10^(code_digits - 1)
  if (n > available) {
    rlang::abort(paste(n, "allocations need more than", code_digits, "code digits."), class = "invalid_arg_error")
  }

  allocations = as.data.frame(allocations)
  if (length(by) && anyNA(allocations[by])) {
    rlang::abort("by columns must not contain missing values.", class = "invalid_arg_error")
  }

  if (n == 0L) {
    participant_id = character()
    kit = character()
  } else {
    sequence = do.call(stats::ave, c(list(seq_len(n)), unname(allocations[by]), list(FUN = seq_along)))
    parts = c(
      if (!is.null(id_prefix)) list(id_prefix),
      unname(allocations[by]),
      list(formatC(sequence, width = nchar(max(sequence, 0L)), flag = "0"))
    )
    participant_id = do.call(paste, c(parts, sep = "-"))

    codes = with_seed(seed, sample.int(available, n) + 10^(code_digits - 1) - 1)
    kit = paste0(code_prefix, formatC(codes, format = "d"))
  }

  list(
    blinded = data.table::as.data.table(c(list(participant_id = participant_id), allocations[by], list(kit = kit))),
    key = data.table::as.data.table(c(list(participant_id = participant_id, kit = kit), allocations))
  )
}

is_whole = function(x) {
  is.numeric(x) && length(x) > 0L && !anyNA(x) && all(is.finite(x) & x >= 1 & x == round(x) & x <= .Machine$integer.max)
}

# Evaluate code with a given seed, restoring the global random number state afterwards
with_seed = function(seed, code) {
  if (is.null(seed)) {
    return(code)
  }
  env = globalenv()
  old = if (exists(".Random.seed", envir = env, inherits = FALSE)) get(".Random.seed", envir = env, inherits = FALSE)
  set.seed(seed)
  on.exit(if (is.null(old)) rm(".Random.seed", envir = env) else assign(".Random.seed", old, envir = env))
  code
}
