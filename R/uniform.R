# "Too uniform" answers (trial): does an interviewer record the team's most common answer more often than team-mates?
#
# For every question of the flag modules with 2 to `max_values` different answers (completed interviews of the flag period)
# and every team: m = the team's most common answer. For each interviewer with n >= 3 answers, o = answers equal to m,
# q = share of m among the team-mates' answers. Gap d = o - n q, chance variance v = n q (1 - q).
# Per interviewer, over all questions: Z = sum(d) / sqrt(sum(v)). Questions are not independent, so Z is compared with
# the other interviewers of the survey: score = (Z - median(Z)) / MAD(Z) (MAD scaled to the SD of a normal).
# An interviewer is raised when score >= `threshold` (and at least `min_questions` questions).
# Tested on 34 MICS surveys with planted fakers (dev/interviewer-effects/design.md).

uniform_cover <- "^(WM|UF|MWM|FS|HH|LN|CH|UB)[0-9]+[A-Z]*$"   # MICS cover panels: ids, dates, times, result

#' Too-uniform answers by interviewer (trial check)
#' @param p prepared object from ipm_prepare()
#' @param threshold robust z from which an interviewer is raised
#' @param min_questions minimum number of questions for a score
#' @param max_values questions with more different answers are left out (ages, counts, measurements)
#' @param min_answers minimum answers of the interviewer to a question for it to count
#' @return list(interviewers, modules, questions, settings) or NULL when nothing can be scored
#' @export
uniform_answers <- function(p, threshold = 3.5, min_questions = 20, max_values = 15, min_answers = 3) {
  o <- p$cfg$options; pb <- period_bounds(p$cfg); acc <- list(); nq <- list()
  for (dsn in names(p$ds)) {
    d <- p$cfg$datasets[[dsn]]; if (!length(d$flag_modules)) next
    x <- p$ds[[dsn]]
    if ("result" %in% names(x)) x <- x[result %in% o$interco]
    x <- x[!is.na(doi) & doi >= pb$start & doi <= pb$end & !is.na(team) & !is.na(interv)]
    if (!nrow(x)) next
    skip <- c(utility_vars, "interv_label", d$interviewer, d$result, d$day, d$start_hour, d$end_hour, d$supervisor)
    ign <- expand_varlist(d$flag_ignore, names(x)); seen <- character()
    for (mod in d$flag_modules) {
      vars <- if (identical(trimws(mod), "*")) names(x) else expand_varlist(mod, names(x))
      vars <- setdiff(vars, c(skip, ign, seen)); vars <- vars[!grepl(uniform_cover, vars)]; seen <- c(seen, vars)
      used <- 0L
      for (v in vars) {
        z <- x[[v]]; if (!is.numeric(z)) next
        u <- unique(z[!is.na(z)]); if (length(u) < 2 || length(u) > max_values) next
        L <- data.table(team = x$team, interv = x$interv, z = as.numeric(z))[!is.na(z)]
        L[, m := { t <- table(z); as.numeric(names(t)[which.max(t)]) }, by = team]
        a <- L[, .(n = .N, o = sum(z == m), m = m[1]), by = .(team, interv)]
        a[, `:=`(N = sum(n), O = sum(o)), by = team]
        a <- a[N > n & n >= min_answers][, q := (O - o) / (N - n)][q > 0 & q < 1]
        if (!nrow(a)) next
        used <- used + 1L
        lab <- p$meta[[dsn]]$vallab[[v]]; ml <- if (length(lab)) names(lab)[match(a$m, unname(lab))] else rep(NA_character_, nrow(a))
        acc[[length(acc) + 1]] <- a[, .(dataset = dsn, module = mod, question = v, label = p$meta[[dsn]]$varlab[v] %||% "",
                                        common_answer = ifelse(is.na(ml), as.character(m), paste0(m, ". ", ml)), team, interv, n, o, q, e = n * q, d = o - n * q, v = n * q * (1 - q))]
      }
      nq[[length(nq) + 1]] <- data.table(dataset = dsn, module = mod, questions = used)
    }
  }
  if (!length(acc)) return(NULL)
  A <- rbindlist(acc)
  S <- A[, .(questions = .N, answers = sum(n), common = sum(o), expected = sum(e), Z = sum(d) / sqrt(sum(v))), by = interv]
  tm <- A[, .(n = sum(n)), by = .(interv, team)][order(-n)][!duplicated(interv)]          # main team of the interviewer
  S[, team := tm$team[match(interv, tm$interv)]]
  S <- S[questions >= min_questions]
  if (nrow(S) < 5) return(NULL)
  med <- stats::median(S$Z); sc <- stats::mad(S$Z); if (!is.finite(sc) || sc <= 0) sc <- stats::sd(S$Z)
  S[, `:=`(score = (Z - med) / sc, pct_common = 100 * common / answers, pct_expected = 100 * expected / answers)]
  S[, raised := score >= threshold]
  trial_labels(p, S)
  setorder(S, -score)
  M <- A[interv %in% S$interv, .(questions = .N, answers = sum(n), common = sum(o), expected = sum(e), z = sum(d) / sqrt(sum(v))), by = .(interv, dataset, module)]
  Q <- A[interv %in% S$interv]
  list(interviewers = S[], modules = M[], questions = Q[], used = rbindlist(nq),
       settings = list(threshold = threshold, min_questions = min_questions, max_values = max_values, min_answers = min_answers,
                       median = med, mad = sc, period = pb$label))
}

# ---- shared helpers of the trial checks ----
trial_labels <- function(p, S) {                       # adds interviewer and team_label (by reference)
  il <- unique(rbindlist(lapply(p$ds, function(x) if (all(c("interv", "interv_label") %in% names(x))) x[!is.na(interv), .(interv, interv_label)])), by = "interv")
  S[, interviewer := if (nrow(il)) il$interv_label[match(interv, il$interv)] else NA_character_]
  S[is.na(interviewer), interviewer := as.character(interv)]
  S[, team_label := p$team_info$team_label[match(team, p$team_info$team)]]
  S[is.na(team_label), team_label := paste0("T", team)]
  invisible(S)
}
robust_score <- function(x) { med <- stats::median(x); sc <- stats::mad(x); if (!is.finite(sc) || sc <= 0) sc <- stats::sd(x); if (!is.finite(sc) || sc <= 0) sc <- 1
  list(z = (x - med) / sc, median = med, mad = sc) }
# questionnaires used by the copy and fewer-answers checks: all those with flag modules
trial_datasets <- function(p) intersect(names(Filter(function(d) length(d$flag_modules) > 0, p$cfg$datasets)), names(p$ds))
trial_records <- function(p, dsn, team = FALSE) {      # completed interviews of the flag period
  o <- p$cfg$options; pb <- period_bounds(p$cfg); x <- p$ds[[dsn]]
  if ("result" %in% names(x)) x <- x[result %in% o$interco]
  x <- x[!is.na(doi) & doi >= pb$start & doi <= pb$end & !is.na(interv)]
  if (team) x <- x[!is.na(team)]
  x
}
trial_vars <- function(p, dsn, x, max_values = Inf, min_values = 2) {   # numeric flag-module questions with min_values to max_values different answers (no cover panel)
  d <- p$cfg$datasets[[dsn]]
  skip <- c(utility_vars, "interv_label", d$interviewer, d$result, d$day, d$start_hour, d$end_hour, d$supervisor)
  vars <- unique(unlist(lapply(d$flag_modules, function(m) if (identical(trimws(m), "*")) names(x) else expand_varlist(m, names(x)))))
  vars <- setdiff(vars, c(skip, expand_varlist(d$flag_ignore, names(x)))); vars <- vars[!grepl(uniform_cover, vars)]
  vars[vapply(vars, function(v) { z <- x[[v]]; is.numeric(z) && { n <- length(unique(z[!is.na(z)])); n >= min_values && n <= max_values } }, TRUE)]
}
main_team <- function(p, ivs) {
  tm <- rbindlist(lapply(p$ds, function(x) if (all(c("interv", "team") %in% names(x))) x[!is.na(interv) & !is.na(team), .(n = .N), by = .(interv, team)]))
  if (!nrow(tm)) return(rep(NA_real_, length(ivs)))
  tm <- tm[, .(n = sum(n)), by = .(interv, team)][order(-n)][!duplicated(interv)]
  tm$team[match(ivs, tm$interv)]
}

#' Near-copies of questionnaires by interviewer (trial check)
#'
#' For each completed record of the flag period (every questionnaire with flag modules; all numeric questions of the
#' flag modules with 2 different answers or more, without the cover panel), the share of identical answers (missing counts as an answer)
#' with the most similar other questionnaire of the same interviewer, averaged per interviewer and questionnaire.
#' score = (value - median) / MAD over the interviewers of that questionnaire; the interviewer keeps their highest score; raised at `threshold` or more.
#' @param p prepared object from ipm_prepare()
#' @param threshold robust z from which an interviewer is raised
#' @param min_records minimum questionnaires of the interviewer in a questionnaire type
#' @param min_vars minimum questions in a questionnaire type
#' @param max_values questions with more different answers are left out (default: none)
#' @param max_records records per interviewer and questionnaire compared (a random sample above it, e.g. household members)
#' @return list(interviewers, datasets, settings) or NULL
#' @export
copy_answers <- function(p, threshold = 3.5, min_records = 10, min_vars = 20, max_values = Inf, max_records = 300) {
  out <- list()
  for (dsn in trial_datasets(p)) {
    x <- trial_records(p, dsn); if (!nrow(x)) next
    vars <- trial_vars(p, dsn, x, max_values); if (length(vars) < min_vars) next
    M <- as.matrix(x[, ..vars]); M[is.na(M)] <- -999
    for (i in unique(x$interv)) { r <- which(x$interv == i); if (length(r) < min_records) next
      if (length(r) > max_records) r <- r[unique(round(seq(1, length(r), length.out = max_records)))]   # rosters: an even spread keeps the time down
      A <- M[r, , drop = FALSE]
      mx <- vapply(seq_along(r), function(k) max(rowMeans(A[-k, , drop = FALSE] == rep(A[k, ], each = length(r) - 1))), 0)
      out[[length(out) + 1]] <- data.table(dataset = dsn, interv = i, questionnaires = length(r), questions = length(vars),
                                           match = 100 * mean(mx), max_match = 100 * max(mx), over90 = sum(mx >= 0.9)) }
  }
  if (!length(out)) return(NULL)
  D <- trial_score(rbindlist(out), "match")
  S <- trial_worst(D, c("match", "max_match", "over90"))
  if (is.null(S)) return(NULL)
  S[, `:=`(raised = score >= threshold, team = main_team(p, interv))]
  trial_labels(p, S); setorder(S, -score)
  list(interviewers = S[], datasets = D[], settings = list(threshold = threshold, min_records = min_records, min_vars = min_vars, max_values = max_values, max_records = max_records,
       datasets = unique(D[!is.na(score), dataset]), period = period_bounds(p$cfg)$label))
}
# score per questionnaire: robust z among the interviewers of that questionnaire (5 or more), sign -1 = lower is worse
trial_score <- function(D, col, sign = 1) {
  D[, c("typical", "score") := { if (.N >= 5) { rs <- robust_score(get(col)); list(rs$median, sign * rs$z) } else list(NA_real_, NA_real_) }, by = dataset]
  D[]
}
# interviewer = the questionnaire with the highest score (a faker of one questionnaire is not hidden by the others)
trial_worst <- function(D, cols) {
  W <- D[!is.na(score)]; if (!nrow(W)) return(NULL)
  W <- W[order(interv, -score)][, c(list(questionnaires = questionnaires[1], all_records = sum(questionnaires), worst = dataset[1], score = score[1], typical = typical[1]), lapply(.SD, `[`, 1)), by = interv, .SDcols = cols]
  if (nrow(W) < 5) NULL else W
}

#' Fewer answered questions than team-mates, by interviewer (trial check)
#'
#' For each completed record of the flag period (every questionnaire with flag modules; all numeric questions of the
#' flag modules, without the cover panel), the number of answered (not missing) questions. Interviewer value =
#' mean answered per questionnaire divided by the team-mates' mean (ratio). score = (median - ratio) / MAD over the
#' interviewers of that questionnaire (fewer answers = higher score); the interviewer keeps their highest score; raised at `threshold` or more.
#' @inheritParams copy_answers
#' @return list(interviewers, datasets, settings) or NULL
#' @export
fewer_answers <- function(p, threshold = 3.5, min_records = 10, min_vars = 20, max_values = Inf) {
  out <- list()
  for (dsn in trial_datasets(p)) {
    x <- trial_records(p, dsn, team = TRUE); if (!nrow(x)) next
    vars <- trial_vars(p, dsn, x, max_values, min_values = 1); if (length(vars) < min_vars) next
    a <- data.table(team = x$team, interv = x$interv, k = rowSums(!is.na(as.matrix(x[, ..vars]))))[, .(n = .N, k = sum(k)), by = .(team, interv)]
    a[, `:=`(N = sum(n), K = sum(k)), by = team]; a <- a[N > n & n >= min_records]
    if (!nrow(a)) next
    out[[length(out) + 1]] <- a[, .(dataset = dsn, team, interv, questionnaires = n, questions = length(vars), answered = k / n, team_answered = (K - k) / (N - n))] }
  if (!length(out)) return(NULL)
  D <- trial_score(rbindlist(out)[, ratio := answered / team_answered], "ratio", sign = -1)
  S <- trial_worst(D, "ratio")
  if (is.null(S)) return(NULL)
  S[, `:=`(pct_of_team = 100 * ratio, raised = score >= threshold, team = main_team(p, interv))]
  trial_labels(p, S); setorder(S, -score)
  list(interviewers = S[], datasets = D[], settings = list(threshold = threshold, min_records = min_records, min_vars = min_vars, max_values = max_values,
       datasets = unique(D[!is.na(score), dataset]), period = period_bounds(p$cfg)$label))
}
