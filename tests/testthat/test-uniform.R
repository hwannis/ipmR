test_that("too-uniform score raises an interviewer who records the common answer", {
  dir <- make_synth()
  cfg <- mics7_autoconfig(dir, "Synthetic")
  cfg$period$start <- "2026-01-05"; cfg$period$days <- 30
  d0 <- ipm_load(cfg, quiet = TRUE)
  u0 <- uniform_answers(ipm_prepare(d0, cfg, quiet = TRUE), min_questions = 1)
  expect_true(is.list(u0) && nrow(u0$interviewers) >= 5)
  expect_true(all(c("score", "raised", "Z", "questions") %in% names(u0$interviewers)))
  iv <- u0$interviewers[order(score)]$interv[1]           # the least uniform interviewer
  d <- d0; dl <- cfg$datasets
  for (nm in names(d$raw)) { x <- data.table::copy(d$raw[[nm]]); di <- dl[[nm]]
    if (!length(di$flag_modules) || is.null(di$interviewer) || !di$interviewer %in% names(x)) next
    j <- which(x[[di$interviewer]] %in% iv)
    vars <- unique(unlist(lapply(di$flag_modules, expand_varlist, names(x))))
    for (v in vars[!grepl(uniform_cover, vars)]) { z <- x[[v]]                # ids, dates and times left alone
      if (!is.numeric(z) || data.table::uniqueN(z[!is.na(z)]) < 2) next
      m <- as.numeric(names(which.max(table(z)))); data.table::set(x, j[!is.na(z[j])], v, methods::as(m, class(z)[1])) }
    d$raw[[nm]] <- x }
  u1 <- uniform_answers(ipm_prepare(d, cfg, quiet = TRUE), min_questions = 1)
  expect_equal(u1$interviewers$interv[1], iv)              # now the most uniform
  expect_true(u1$interviewers$raised[1])
})

test_that("near-copies and fewer-answers checks raise a planted interviewer", {
  dir <- make_synth()
  cfg <- mics7_autoconfig(dir, "Synthetic")
  cfg$period$start <- "2026-01-05"; cfg$period$days <- 30
  cfg$datasets$hh$flag_modules <- "QX*"
  d0 <- ipm_load(cfg, quiet = TRUE)
  set.seed(7); h <- data.table::copy(d0$raw$hh)                 # 30 questions with 4 answers and a skip pattern
  for (k in 1:30) data.table::set(h, j = paste0("QX", k), value = as.numeric(sample(1:4, nrow(h), TRUE, prob = c(.4, .3, .2, .1))))
  for (k in 2:30) { v <- paste0("QX", k); data.table::set(h, which(h[["QX1"]] == 4 & k %% 3 == 0), v, NA_real_) }
  d0$raw$hh <- h
  p0 <- ipm_prepare(d0, cfg, quiet = TRUE)
  c0 <- copy_answers(p0); f0 <- fewer_answers(p0)
  expect_true(is.list(c0) && nrow(c0$interviewers) >= 5 && is.list(f0) && nrow(f0$interviewers) >= 5)
  expect_true(all(c("score", "raised", "match", "questionnaires") %in% names(c0$interviewers)))
  expect_true(all(c("score", "raised", "pct_of_team") %in% names(f0$interviewers)))
  expect_false(any(c0$interviewers$raised) || any(f0$interviewers$raised))
  qx <- paste0("QX", 1:30); hv <- cfg$datasets$hh$interviewer

  iv <- c0$interviewers[order(score)]$interv[1]; d <- d0; h <- data.table::copy(d0$raw$hh)
  j <- which(h[[hv]] %in% iv); for (v in qx) data.table::set(h, j, v, h[[v]][j[1]])   # all copies of one questionnaire
  d$raw$hh <- h; c1 <- copy_answers(ipm_prepare(d, cfg, quiet = TRUE))
  expect_equal(c1$interviewers$interv[1], iv); expect_true(c1$interviewers$raised[1])

  iv <- f0$interviewers[order(score)]$interv[1]; d <- d0; h <- data.table::copy(d0$raw$hh)
  j <- which(h[[hv]] %in% iv); for (v in qx[16:30]) data.table::set(h, j, v, NA_real_)   # half the questions left empty
  d$raw$hh <- h; f1 <- fewer_answers(ipm_prepare(d, cfg, quiet = TRUE))
  expect_equal(f1$interviewers$interv[1], iv); expect_true(f1$interviewers$raised[1])
})

test_that("answer-pattern checks run only when the option is on", {
  dir <- make_synth(); cfg <- mics7_autoconfig(dir, "Synthetic")
  cfg$period$start <- "2026-01-05"; cfg$period$days <- 30
  cfg$datasets$hh$flag_modules <- "HC*"; cfg$results_dir <- file.path(dir, "results")
  expect_false(isTRUE(normalise_config(cfg)$options$answer_checks))
  progs <- character(); pr <- function(m) progs <<- c(progs, m)
  r0 <- run_ipm(cfg, write = FALSE, progress = pr, keep_data = FALSE)
  expect_null(r0$uniform); expect_null(r0$copycheck); expect_null(r0$fewercheck); expect_false(any(grepl("trial", progs)))
  cfg$options$answer_checks <- TRUE; progs <- character()
  r1 <- run_ipm(cfg, write = FALSE, progress = pr, keep_data = FALSE)
  expect_true(any(grepl("too-uniform answers (trial)", progs, fixed = TRUE)))
})
