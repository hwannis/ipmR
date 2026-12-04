# Configuration: replaces the Stata dialog (ipm_settings.dlg) and default_settings.do

#' Default parameters (port of default_settings.do plus R-port options)
#' @export
ipm_defaults <- function() {
  list(
    # --- default_settings.do ---
    scatmaxrow   = 7,      # max rows of interviewer panels per page
    scatmaxcol   = 12,     # max columns of interviewer panels per page
    maxquestime  = 60,     # cap (minutes) for questionnaire duration
    hhunit       = c("HH1", "HH2"),
    momunit      = c("HH1", "HH2", "LN"),
    antunit      = c("HH1", "HH2", "LN"),
    max_uniq     = 34,     # > max_uniq unique values -> continuous (t-test)
    test_min     = 5,      # min obs per interviewer (team needs 2x)
    levelsig     = 0.001,  # flag threshold
    max_flag_var = 50,     # max variables per flag scatter page
    highly_flag  = 10,     # % flags for "highly flagged" list
    interco      = 1,      # result code: completed
    hhmsexm      = 1,
    hhmsexf      = 2,
    bhdeath      = 2,
    outrange     = 1,
    woi_min_daily = 20,    # first day with >= this many records defines week 1
    # --- R-port options (defaults reproduce Stata unless a clear bug) ---
    woi_anchor           = "dataset", # "dataset" (Stata) or "survey" (one week-1 for all datasets)
    test_min_nonmissing  = TRUE,      # min-obs checks use the answers to the tested question, not the records (Stata: records)
    exclude_height_codes = TRUE,      # drop heights >= 900 (e.g. 999.6 not-measured codes) from heaping
    filter_parent_result = TRUE,      # linked datasets keep only records whose parent interview is completed
    drop_long_strings    = FALSE,     # TRUE: drop text variables longer than 1 character on load (names; saves memory, protects privacy)
    fig_dpi              = 150,
    period_weeks_only    = FALSE,     # TRUE: descriptive charts (outputs 2-8) show only the weeks of the period of analysis
    stata_compat         = FALSE,     # TRUE: reproduce the Stata IPM numbers - period of start + days (one day more), records up to
                                      #   6 days before week 1 counted in week 1 (truncation), min. obs on records (overrides test_min_nonmissing)
    answer_checks        = FALSE,     # TRUE: also run the trial answer-pattern checks (too-uniform, near-copies, fewer answers) with the flag analysis
    workers              = "auto",    # processes drawing graphs and writing flag tables: "auto" (cores - 1, 1 per 0.6 GB of free memory, max 6) or a number; 1 = none
    # --- issue rules (ipm_scorecard): which differences become issues, and the team priority ---
    recent_weeks      = 3,     # descriptive issues (interview length, completion, 'don't know'...) use the last n weeks
    rule_sw_share     = 0.5,   # questionnaire problem: question flagged in at least this share of the teams ...
    rule_sw_min_teams = 3,     # ... and in at least this many teams
    rule_p            = 0.01,  # an excess of flags (team, team module, interviewer) must have binomial p below this
    rule_team_ratio   = 1.5,   # whole-team excess: team flag rate at least this many times the survey rate ...
    rule_team_high    = 2.5,   # ... high severity from this many times
    rule_module_ratio = 3,     # team module: rate at least this many times the module's rate in the other teams
    rule_interv_ratio = 2,     # interviewer excess: at least this many times the survey rate ...
    rule_interv_high  = 4,     # ... high severity from this many times
    rule_prio_high    = 2,     # High priority: a whole-team excess, or at least this many high-severity issues
    rule_prio_medium  = 3      # Medium priority: 1 high-severity issue, or at least this many issues
  )
}

ipm_output_names <- c(
  quesperday = "Total number of questionnaires per team and per day of fieldwork",
  quescrates = "Completion rates of each questionnaire per interviewer and per week of fieldwork",
  quesmtimes = "Median time to complete each questionnaire per interviewer and per week of fieldwork",
  meannohhm  = "Mean number of household members per interviewer and per week of fieldwork",
  everborn   = "Mean number of children ever born in birth histories per interviewer and per week of fieldwork",
  u5deaths   = "Percentage of under-5 deaths in birth histories per interviewer and per week of fieldwork",
  ant_heap   = "Anthropometry - heaping on height per team and per week of fieldwork",
  ant_oor    = "Anthropometry - out-of-range/flagged results per team and per week of fieldwork",
  fl         = "Foundational learning assessment (5-17 questionnaire) per interviewer and per week of fieldwork",
  flaganal   = "Flag analysis of interviewer bias in specified modules and datasets over specified period"
)

hhm_group_defs <- list(
  total   = list(label = "total",          lo = NA, hi = NA, sex = NA),
  a00_01  = list(label = "age 00-01y",     lo = 0,  hi = 1,  sex = NA),
  a00_04  = list(label = "age 00-04y",     lo = 0,  hi = 4,  sex = NA),
  a05_17  = list(label = "age 05-17y",     lo = 5,  hi = 17, sex = NA),
  f15_17  = list(label = "females 15-17y", lo = 15, hi = 17, sex = "f"),
  f46_49  = list(label = "females 46-49y", lo = 46, hi = 49, sex = "f"),
  f15_49  = list(label = "females 15-49y", lo = 15, hi = 49, sex = "f"),
  m15_49  = list(label = "males 15-49y",   lo = 15, hi = 49, sex = "m")
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

normalise_config <- function(cfg) {
  cfg$options <- utils::modifyList(ipm_defaults(), cfg$options %||% list())
  if (isTRUE(cfg$options$stata_compat)) cfg$options$test_min_nonmissing <- FALSE      # Stata: min. obs counted on records
  outs <- stats::setNames(as.list(rep(FALSE, length(ipm_output_names))), names(ipm_output_names))
  cfg$outputs <- utils::modifyList(outs, cfg$outputs %||% list())
  cfg$hhm_groups <- unlist(cfg$hhm_groups %||% names(hhm_group_defs))
  cfg$survey_name <- cfg$survey_name %||% "MICS survey"
  cfg$results_dir <- cfg$results_dir %||% file.path(cfg$data_dir %||% ".", "ipm_results")
  for (nm in names(cfg$datasets)) {
    d <- cfg$datasets[[nm]]
    d$file <- d$file %||% paste0(nm, ".sav")
    for (k in c("flag_modules", "flag_ignore", "flag_units", "keys"))
      d[[k]] <- if (is.null(d[[k]])) character() else unlist(d[[k]])
    cfg$datasets[[nm]] <- d
  }
  if (!is.null(cfg$teams$ranges)) cfg$teams$ranges <- unlist(cfg$teams$ranges)
  cfg
}

#' Read an IPM configuration (YAML)
#' @param path YAML file
#' @export
read_config <- function(path) {
  cfg <- yaml::read_yaml(path)
  if (!is.null(cfg$data_dir) && !dir.exists(cfg$data_dir)) {
    alt <- file.path(dirname(path), cfg$data_dir)
    if (dir.exists(alt)) cfg$data_dir <- alt
  }
  normalise_config(cfg)
}

#' Write an IPM configuration (YAML)
#' @param cfg configuration list
#' @param path YAML file
#' @export
write_config <- function(cfg, path) {
  cfg$options <- cfg$options[!vapply(cfg$options, is.null, logical(1))]
  cfg$inventory <- NULL                                  # what was uploaded this time: not a setting
  yaml::write_yaml(cfg, path)
  invisible(path)
}

# ---- Varlist handling (Stata-like: wildcards, A-B ranges by dataset order) ----

#' Expand a Stata-style varlist against dataset variable names
#' @param spec Stata-style varlist (wildcards *, ?, ranges A-B)
#' @param vars variable names in dataset order
#' @export
expand_varlist <- function(spec, vars) {
  spec <- unlist(strsplit(paste(spec, collapse = " "), "[[:space:]]+"))
  spec <- spec[nzchar(spec)]
  out <- character()
  for (tok in spec) {
    if (grepl("^[^*?-]+-[^*?-]+$", tok)) {
      ab <- strsplit(tok, "-", fixed = TRUE)[[1]]
      i <- match(ab[1], vars); j <- match(ab[2], vars)
      if (!is.na(i) && !is.na(j)) out <- c(out, vars[i:j])
    } else if (grepl("[*?]", tok)) {
      out <- c(out, vars[grepl(utils::glob2rx(tok), vars)])
    } else if (tok %in% vars) out <- c(out, tok)
  }
  unique(out)
}

#' List modules by MICS variable naming convention (port of "As MICS" button)
#'
#' Variables with a digit in position 3 give a 2-letter module, digit in
#' position 4 a 3-letter module. Returns patterns such as "HC*".
#' @param vars variable names
#' @param exclude module prefixes to leave out
#' @export
suggest_mics_modules <- function(vars, exclude = character()) {
  m <- ifelse(grepl("^..[0-9]", vars), substr(vars, 1, 2),
         ifelse(grepl("^...[0-9]", vars), substr(vars, 1, 3), NA))
  m <- unique(m[!is.na(m)])
  m <- setdiff(m, exclude)
  if (length(m)) paste0(m, "*") else character()
}

# ---- Validation (replaces the dialog "Check" buttons) ----

#' Validate a configuration against the data; returns a data.frame of issues
#' @param cfg configuration list
#' @param data optional object from ipm_load()
#' @export
validate_config <- function(cfg, data = NULL) {
  cfg <- normalise_config(cfg)
  iss <- list()
  add <- function(level, where, msg) iss[[length(iss) + 1]] <<- data.frame(level = level, where = where, message = msg)
  if (is.null(cfg$data_dir) || !dir.exists(cfg$data_dir)) add("error", "main", "data_dir does not exist")
  if (!length(cfg$datasets)) add("error", "datasets", "no datasets configured")
  rg <- trimws(unlist(cfg$teams$ranges)); rg <- rg[nzchar(rg)]
  if (!length(rg) && is.null(cfg$teams$variable)) add("error", "teams", "define teams: interviewer ranges or a team/supervisor variable")
  if (length(rg)) {
    bad <- !grepl("^[0-9]+\\s*-\\s*[0-9]+$", rg)
    if (any(bad)) add("error", "teams", paste("invalid ranges:", paste(rg[bad], collapse = ", ")))
    ok <- rg[!bad]
    if (length(ok)) {
      ab <- do.call(rbind, lapply(strsplit(gsub("\\s", "", ok), "-", fixed = TRUE), as.numeric))
      rv <- ab[, 1] > ab[, 2]
      if (any(rv)) add("error", "teams", paste("ranges with the first number larger than the second:", paste(ok[rv], collapse = ", ")))
      o <- order(ab[, 1]); s <- ab[o, , drop = FALSE]; ov <- which(s[-1, 1] <= s[-nrow(s), 2])
      if (length(ov)) add("error", "teams", paste("overlapping ranges (an interviewer would be in two teams):",
                                                  paste(sprintf("%s and %s", ok[o][ov], ok[o][ov + 1]), collapse = "; ")))
    }
  }
  needs_period <- isTRUE(cfg$outputs$flaganal) || isTRUE(cfg$outputs$ant_oor)
  if (needs_period) {
    st <- tryCatch(as.Date(cfg$period$start), error = function(e) NA)
    if (is.null(cfg$period$start) || is.na(st)) add("error", "main", "period$start must be YYYY-MM-DD (needed for flag/anthro outputs)")
    else if (st > Sys.Date()) add("warning", "main", "period start is later than today")
  }
  if (is.null(data)) data <- tryCatch(ipm_load(cfg, quiet = TRUE), error = function(e) {add("error", "load", conditionMessage(e)); NULL})
  if (is.null(data)) return(do.call(rbind, iss))
  chk <- function(ds, v, what, numeric = TRUE) {
    if (is.null(v) || !nzchar(v)) return(invisible())
    if (!ds %in% names(data$raw)) return(invisible())
    x <- data$raw[[ds]]
    if (!v %in% names(x)) add("error", ds, sprintf("%s variable '%s' not found", what, v))
    else if (numeric && !is.numeric(x[[v]])) add("error", ds, sprintf("%s variable '%s' must be numeric", what, v))
    else if (all(is.na(x[[v]]))) add("warning", ds, sprintf("%s variable '%s' is empty (no data yet?) - outputs that need it are skipped", what, v))
  }
  for (ds in names(cfg$datasets)) {
    d <- cfg$datasets[[ds]]
    if (!ds %in% names(data$raw)) { add("error", ds, paste("file not found:", d$file)); next }
    if (is.null(d$parent)) {
      if (is.null(d$interviewer)) add("warning", ds, "no interviewer variable: dataset excluded")
      if (is.null(d$day)) add("warning", ds, "no day-of-interview variable: dataset excluded")
    } else {
      if (!d$parent %in% names(cfg$datasets)) add("error", ds, paste("parent dataset not configured:", d$parent))
      miss <- setdiff(d$keys, names(data$raw[[ds]]))
      if (!length(d$keys)) add("error", ds, "linked dataset needs keys")
      if (length(miss)) add("error", ds, paste("keys not found:", paste(miss, collapse = ",")))
    }
    chk(ds, d$interviewer, "interviewer"); chk(ds, d$result, "result"); chk(ds, d$day, "day")
    chk(ds, d$start_hour, "start hour"); chk(ds, d$end_hour, "end hour")
    vars <- names(data$raw[[ds]])
    for (m in d$flag_modules) if (!length(expand_varlist(m, vars)) && m != "*") add("warning", ds, paste("module matches no variable:", m))
    for (u in d$flag_units) if (!u %in% vars) add("error", ds, paste("unit variable not found:", u))
  }
  ex <- cfg$extras %||% list()
  if (isTRUE(cfg$outputs$meannohhm)) { e <- ex$hhm; if (is.null(e$dataset)) add("error", "extras", "hhm dataset not set") else { chk(e$dataset, e$sex, "sex"); chk(e$dataset, e$age, "age") } }
  if (isTRUE(cfg$outputs$everborn) || isTRUE(cfg$outputs$u5deaths)) { e <- ex$bh; if (is.null(e$dataset)) add("error", "extras", "birth history dataset not set") else { chk(e$dataset, e$death, "death"); chk(e$dataset, e$age_death, "age at death"); if (!is.null(e$age_death_unit)) chk(e$dataset, e$age_death_unit, "age at death unit") } }
  if (isTRUE(cfg$outputs$ant_heap) || isTRUE(cfg$outputs$ant_oor)) { e <- ex$ant; if (is.null(e$dataset)) add("error", "extras", "anthropometry dataset not set") else { chk(e$dataset, e$height, "height"); for (f in unlist(e$flags)) chk(e$dataset, f, "anthro flag") }
    if (isTRUE(cfg$outputs$ant_oor) && !length(unlist(ex$ant$flags))) add("error", "extras", "no anthropometry flag variable set") }
  if (isTRUE(cfg$outputs$fl)) { e <- ex$fl; if (is.null(e$dataset)) add("error", "extras", "foundational learning dataset not set") else {
    chk(e$dataset, e$result, "FL result"); chk(e$dataset, e$start_hour, "FL start hour"); chk(e$dataset, e$end_hour, "FL end hour")
    chk(e$dataset, e$read_agree, "FL wants to read"); chk(e$dataset, e$read_try, "FL tries another language"); chk(e$dataset, e$story, "FL story"); chk(e$dataset, e$numeracy_first, "FL first numeracy task")
    chk(e$dataset, e$numeracy_next, "FL next numeracy task"); for (f in unlist(e$practice)) chk(e$dataset, f, "FL reading practice")
    if (is.null(e$result)) add("error", "extras", "foundational learning result variable not set") } }
  if (!length(iss)) return(data.frame(level = character(), where = character(), message = character()))
  do.call(rbind, iss)
}

# ---- MICS auto-configuration (language-agnostic) ----

# fold accents / curly quotes so label regexes are plain ASCII (platform independent)
ascii_fold <- function(x) {
  x <- as.character(x)
  cp <- c(0xe0:0xe5, 0xe7:0xef, 0xf1:0xf6, 0xf9:0xfd, 0xff, 0xc0:0xc5, 0xc7:0xcf, 0xd1:0xd6, 0xd9:0xdd, 0x2018, 0x2019, 0x02bc)
  to <- strsplit("aaaaaaceeeeiiiinooooouuuuyyAAAAAACEEEEIIIINOOOOOUUUUY'''", "")[[1]]
  from <- intToUtf8(cp, multiple = TRUE)
  for (i in seq_along(from)) x <- gsub(from[i], to[i], x, fixed = TRUE, useBytes = TRUE)
  x <- iconv(x, "UTF-8", "ASCII", sub = " ")
  x[is.na(x)] <- ""
  tolower(x)
}

# multilingual label patterns (EN / FR / ES / PT), matched on ascii_fold()ed labels
mics_lab <- list(
  interviewer = "interview(er|eur)|enquet(eur|rice|eu)|entrevistador|encuestador|inquiridor|recenseu|agent enqu",
  hh_interviewer = "household interviewer|enqueteu?r?(rice)? menage|entrevistador del hogar|hint",
  result = "^(result|resultat|resultado)|result of|resultat de|resultado d",
  start = "(start|debut|inicio|comienzo|commencement).*(hour|heure|hora)|(hour|heure|hora).*(start|debut|inicio)",
  end = "(end|fin|final|termino).*(hour|heure|hora)|(hour|heure|hora).*(end|fin|termino)",
  supervisor = "supervis|chef d.?equipe|chef d.?quipe|team leader|jefe|chefe|controleu",
  birth = "birth|naissance|nacimiento|nascimento",
  completed = "^complet|rempli|achev|conclu|termin",
  line = "line number|^line|numero de (la )?ligne|numero de linea|numero da linha|^net number|^numero du moustiquaire|^name$|'s name|^name of|^nom$|^nom (de|du|d.) |^nombre$"
)

# standard MICS questionnaire panels and their usual variable names (MICS5-7)
mics_panels <- list(
  HH  = list(interviewer = "HH3",  result = "HH46",  supervisor = "HH4"),
  WM  = list(interviewer = "WM5",  result = "WM17",  supervisor = "WM4"),
  MWM = list(interviewer = "MWM5", result = "MWM17", supervisor = "MWM4"),
  UF  = list(interviewer = "UF5",  result = "UF17",  supervisor = "UF6"),
  FS  = list(interviewer = "FS5",  result = "FS17",  supervisor = "FS6")
)

find_by_label <- function(lab, pattern, vars = names(lab), not = NULL) {
  fl <- ascii_fold(lab[vars])
  hit <- vars[grepl(pattern, fl)]
  if (!is.null(not)) hit <- hit[!grepl(not, ascii_fold(lab[hit]))]
  if (length(hit)) hit[1] else NULL
}

# day/month/year triples (XnD, XnM, XnY consecutive) -> list of D variables
dmy_triples <- function(v) {
  d <- v[grepl("^[A-Z]+[0-9]+[A-Z]?D$", v)]
  d[vapply(d, function(x) { i <- match(x, v); i + 2 <= length(v) && v[i + 1] == sub("D$", "M", x) && v[i + 2] == sub("D$", "Y", x) }, logical(1))]
}
# hour/minute pairs (XnH, XnM consecutive)
hm_pairs <- function(v, prefix) {
  h <- v[grepl(paste0("^", prefix, "[0-9]+[A-Z]?H$"), v)]
  h[vapply(h, function(x) { i <- match(x, v); i + 1 <= length(v) && v[i + 1] == sub("H$", "M", x) }, logical(1))]
}
panel_of <- function(x) sub("^([A-Z]+?)[0-9].*$", "\\1", x)
in_panel <- function(v, P) v[grepl(paste0("^", P, "[0-9]"), v) | v == paste0(P, "INT")]

# completed-code value label test (for result variables without a usable label)
has_completed_code <- function(vl) {
  !is.null(vl) && length(vl) && any(unname(vl) == 1 & grepl(mics_lab$completed, ascii_fold(names(vl))))
}

detect_questionnaire <- function(m) {
  v <- m$vars; lab <- m$lab
  for (dd in dmy_triples(v)) {
    P <- panel_of(dd)
    if (grepl(mics_lab$birth, ascii_fold(lab[dd]))) next
    pv <- in_panel(v, P)
    std <- mics_panels[[P]]
    res <- if (!is.null(std) && std$result %in% v) std$result else find_by_label(lab, mics_lab$result, pv)
    if (is.null(res)) { cand <- pv[vapply(pv, function(x) has_completed_code(m$vallab[[x]]), logical(1))]; if (length(cand)) res <- cand[1] }
    if (is.null(res)) next
    int <- if (!is.null(std) && std$interviewer %in% v) std$interviewer else {
      cand <- pv[grepl(mics_lab$interviewer, ascii_fold(lab[pv])) & !grepl(mics_lab$hh_interviewer, ascii_fold(lab[pv])) & !grepl("HINT$", pv)]
      cand <- c(cand[!grepl("INT$", cand)], cand)
      if (length(cand)) cand[1] else if (paste0(P, "INT") %in% v) paste0(P, "INT") else NULL
    }
    if (is.null(int)) next
    hp <- hm_pairs(v, P)
    st <- find_by_label(lab, mics_lab$start, hp); en <- find_by_label(lab, mics_lab$end, hp)
    if (is.null(st) && length(hp) >= 2) st <- hp[1]
    if (is.null(en) && length(hp) >= 2) en <- hp[length(hp)]
    sup <- if (!is.null(std) && std$supervisor %in% v) std$supervisor else find_by_label(lab, mics_lab$supervisor, pv)
    return(list(panel = P, interviewer = int, result = res, day = dd, start_hour = st, end_hour = en, supervisor = sup))
  }
  NULL
}

# one string per variable, whatever the attribute holds (some exports store a label or format as a vector of 2+)
var_attr1 <- function(v, which = "label", alt = NULL) {
  a <- attr(v, which, exact = TRUE)
  if (is.null(a) && !is.null(alt)) a <- attr(v, alt, exact = TRUE)
  if (is.null(a) || !length(a)) return("")
  a <- as.character(a); a <- a[!is.na(a) & nzchar(a)]
  if (!length(a)) "" else if (which == "label") paste(unique(a), collapse = " ") else a[1]
}


# Administrative variables of a questionnaire's initial module, not asked to the respondent: identifiers,
# interviewer/supervisor codes, interview date and times, geography, CAPI selections and checks, notes.
# Consent, result of interview, language, translator, privacy and phone-survey consent stay in the analysis.
panel_admin_vars <- function(q, vars, lab) {
  P <- q$panel; pv <- in_panel(vars, P)
  i <- match(q$day, vars); dmy <- if (!is.na(i)) vars[i:min(i + 2, length(vars))] else character()
  hm <- unlist(lapply(c(q$start_hour, q$end_hour), function(h) { j <- match(h, vars); if (is.na(j)) character() else vars[j:min(j + 1, length(vars))] }))
  by_name <- c(paste0(P, c("1", "2", "3", "INT")), q$interviewer, q$supervisor, dmy, hm)
  adm <- paste(mics_lab$line, mics_lab$interviewer, mics_lab$supervisor,
               "cluster|grappe|conglomerado|household number|numero (du |de )?menage|numero de hogar|numero do domicilio",
               "selected|selection|seleccion|rank|rang |roster|^note|location|localisation|region|district|province|zone|milieu|strat|^area|^zona",
               "day of|month of|year of|jour d|mois d|annee d|dia d|mes d|ano d|minute|hour|heure|hora", sep = "|")
  adm <- paste(adm, "^(number|numbers) of|^nombre |^cantidad de|^numero de|^total |weight|poids|ponderacion|peso|^fin$|^end$|^final$", sep = "|")
  derived <- setdiff(vars[startsWith(vars, P)], pv)                # HHSEX, HHWEIGHT, HHAGE ... (not P + digit): derived, not asked
  unique(c(intersect(by_name, pv), pv[grepl(adm, ascii_fold(lab[pv]))], pv[grepl("[$]", pv)], derived))
}

#' Build a configuration automatically from a folder of MICS datasets
#'
#' Language-agnostic: detection relies first on MICS variable-name structure
#' (questionnaire panels HH/WM/MWM/UF/FS, day-month-year and hour-minute
#' variable triplets, *INT variables), then on variable labels in English,
#' French, Spanish or Portuguese, then on value labels (code 1 = completed).
#' Datasets without their own result variable (hl, bh, mm, fg, tn ...) are
#' linked to their parent questionnaire. Dataset roles (household members,
#' birth history, anthropometry) are found from content, not file names.
#' @param data_dir folder with .sav/.dta datasets
#' @param survey_name name shown in the report
#' @param files optional subset of file names
#' @export
mics_autoconfig <- function(data_dir, survey_name = basename(normalizePath(data_dir)), files = NULL) {
  files <- files %||% list.files(data_dir, pattern = "\\.(sav|dta)$", ignore.case = TRUE)
  if (!length(files)) stop("No .sav or .dta files found in ", data_dir)
  meta0 <- list()
  for (f in files) {
    x <- tryCatch(read_any(file.path(data_dir, f), n_max = 50), error = function(e) stop(f, ": ", conditionMessage(e), call. = FALSE))
    names(x) <- toupper(names(x))
    lab <- vapply(x, var_attr1, character(1), which = "label")
    meta0[[f]] <- list(file = f, vars = names(x), lab = lab, vallab = lapply(x, function(v) attr(v, "labels")))
  }
  q0 <- lapply(meta0, detect_questionnaire)
  kind0 <- vapply(files, function(f) mics_file_kind(meta0[[f]], q0[[f]]), character(1))
  dup <- mics_dedupe(data_dir, meta0, q0, kind0)                   # the same questionnaire uploaded twice: keep one (#86)
  keep <- setdiff(files, vapply(dup, `[[`, "", "file"))
  nms <- make.unique(make.names(tolower(base_name(keep))))   # "hh (1).sav" (a browser copy) is hh
  meta <- stats::setNames(meta0[keep], nms); kind <- stats::setNames(kind0[keep], nms)
  qs <- stats::setNames(q0[keep], nms)
  if (!any(!vapply(qs, is.null, logical(1)))) stop(mics_no_questionnaire_msg(kind, meta), call. = FALSE)
  ds <- list(); qinfo <- list()
  for (nm in names(meta)) {
    q <- qs[[nm]]
    d <- list(file = meta[[nm]]$file)
    if (!is.null(q)) { qinfo[[nm]] <- q; d[c("interviewer", "result", "day", "start_hour", "end_hour", "supervisor")] <- q[c("interviewer", "result", "day", "start_hour", "end_hour", "supervisor")] }
    ds[[nm]] <- d
  }
  if (!length(qinfo)) stop("No MICS questionnaire detected (need interviewer, result and day-month-year variables). Configure datasets manually.")
  # most specific panels first, household last
  qn <- names(qinfo)[order(vapply(qinfo, function(q) q$panel == "HH", logical(1)))]
  hhq <- names(qinfo)[vapply(qinfo, function(q) q$panel == "HH", logical(1))]
  hhq <- if (length(hhq)) hhq[1] else NULL                         # no household questionnaire loaded (e.g. only wm.sav): NULL, not NA
  for (nm in setdiff(names(ds), names(qinfo))) {
    v <- meta[[nm]]$vars
    parent <- NULL
    for (p in qn) { P <- qinfo[[p]]$panel; if (P != "HH" && any(c(paste0(P, c("1", "INT")), qinfo[[p]]$interviewer) %in% v)) { parent <- p; break } }
    if (is.null(parent)) parent <- hhq
    if (is.null(parent)) next
    P <- qinfo[[parent]]$panel; pv <- meta[[parent]]$vars
    keys <- if (P == "HH") c("HH1", "HH2") else c("HH1", "HH2", "LN")
    if (!all(keys %in% v & keys %in% pv)) keys <- paste0(P, 1:(if (P == "HH") 2 else 3))
    keys <- keys[keys %in% v & keys %in% pv]
    ds[[nm]]$parent <- parent; ds[[nm]]$keys <- keys
    if (qinfo[[parent]]$day %in% v) ds[[nm]]$day <- qinfo[[parent]]$day
  }
  # flag modules: MICS naming; a module copied from another dataset is left to its home dataset
  panels <- c(names(mics_panels), unique(vapply(qinfo, `[[`, "", "panel")), "AN", "HAZ", "WAZ", "WHZ", "BMI", "ST")
  modvars <- lapply(meta, function(m) { mods <- suggest_mics_modules(m$vars, exclude = panels); stats::setNames(lapply(mods, function(md) expand_varlist(md, m$vars)), mods) })
  for (nm in names(ds)) {
    keep <- character()
    for (md in names(modvars[[nm]])) {
      a <- modvars[[nm]][[md]]; drop <- FALSE
      for (o in setdiff(names(meta), nm)) {
        b <- modvars[[o]][[md]]
        if (!is.null(b) && all(a %in% b) && (length(b) > length(a) || (length(b) == length(a) && length(meta[[o]]$vars) < length(meta[[nm]]$vars)))) { drop <- TRUE; break }
      }
      if (!drop) keep <- c(keep, md)
    }
    vars <- meta[[nm]]$vars; lab <- meta[[nm]]$lab
    pan_ign <- character()
    if (!is.null(qinfo[[nm]])) {                     # the questionnaire's own initial module (consent, result, language...)
      P <- qinfo[[nm]]$panel
      if (length(in_panel(vars, P))) { keep <- c(paste0(P, "*"), keep); pan_ign <- panel_admin_vars(qinfo[[nm]], vars, lab) }
    }
    if (!length(keep)) next
    ds[[nm]]$flag_modules <- keep
    inmod <- expand_varlist(keep, vars)
    adm_any <- paste(mics_lab$line, mics_lab$interviewer, mics_lab$supervisor, "cluster number|household number|numero de grappe|numero (du |de )?menage", sep = "|")
    ign <- union(pan_ign, inmod[grepl(adm_any, ascii_fold(lab[inmod])) | grepl("LN$|_(FIRST|LAST)$", inmod)])   # IDs and staff codes inside any module (e.g. WQ4)
    if (length(ign)) ds[[nm]]$flag_ignore <- ign
    units <- inmod[grepl("U$", inmod)]
    units <- units[vapply(units, function(u) { i <- match(u, vars); i < length(vars) && vars[i + 1] == sub("U$", "N", u) }, logical(1))]
    if (length(units)) ds[[nm]]$flag_units <- units
  }
  # roles by content
  extras <- list()
  notq <- setdiff(names(meta), names(qinfo))
  pick <- function(cands) if (length(cands)) cands[order(!cands %in% notq)][1] else NULL
  hl <- pick(names(meta)[vapply(meta, function(m) all(c("HL1", "HL4", "HL6") %in% m$vars), logical(1))])
  if (!is.null(hl)) extras$hhm <- list(dataset = hl, sex = "HL4", age = "HL6")
  bh <- pick(names(meta)[vapply(meta, function(m) "BH5" %in% m$vars && any(c("BH9C", "BH9N") %in% m$vars), logical(1))])
  if (!is.null(bh)) extras$bh <- if ("BH9C" %in% meta[[bh]]$vars) list(dataset = bh, death = "BH5", age_death = "BH9C")
                                 else list(dataset = bh, death = "BH5", age_death = "BH9N", age_death_unit = "BH9U")
  an <- names(meta)[vapply(meta, function(m) "AN11" %in% m$vars, logical(1))]
  if (length(an)) {
    a <- an[1]; fl <- meta[[a]]$vars[grepl("^(HAZ|WAZ|WHZ)FLAG$", meta[[a]]$vars)]
    extras$ant <- list(dataset = a, height = "AN11", flags = fl)
    ml <- meta[[a]]$lab; mv <- meta[[a]]$vars[grepl("measurer|mesureur|toiseur|medidor|antropometrista", ascii_fold(ml[meta[[a]]$vars]), ignore.case = TRUE)]
    if (length(mv) || "AN7" %in% meta[[a]]$vars) extras$ant$measurer <- if ("AN7" %in% meta[[a]]$vars) "AN7" else mv[1]
  }
  # foundational learning (MICS7 5-17 questionnaire): FL28 result, FL2H start with the child; FL is the last module, so it ends with the interview
  fq <- names(meta)[vapply(meta, function(m) all(c("FL28", "FL2H") %in% m$vars), logical(1))]
  if (length(fq)) {
    a <- fq[1]; v <- meta[[a]]$vars; pk <- function(c) { c <- intersect(c, v); if (length(c)) c[1] else NULL }
    extras$fl <- Filter(Negate(is.null), list(dataset = a, result = "FL28", start_hour = "FL2H", end_hour = ds[[a]]$end_hour,
      read_agree = pk(c("FL10", "FL10A")), read_try = pk("FL10C"), practice = intersect(c("FL14", "FL15", "FL17"), v), story = pk(c("FL19INTRO", "FL20A")),
      numeracy_first = pk("FL23A"), numeracy_next = pk("FL24A")))
    if (!length(extras$fl$practice)) extras$fl$practice <- NULL
  }
  teams <- derive_team_ranges(data_dir, ds, meta, qinfo)
  dates_of <- function(nm) {
    d <- ds[[nm]]; v <- meta[[nm]]$vars; i <- match(d$day, v)
    if (is.na(i) || i + 2 > length(v)) return(NULL)
    x <- tryCatch(read_any_cols(file.path(data_dir, meta[[nm]]$file), v[i:(i + 2)]), error = function(e) NULL)
    if (is.null(x)) return(NULL)
    dd <- as.Date(ymd_date(x[[3]], x[[2]], x[[1]]))
    if (!any(!is.na(dd))) NULL else list(first = format(min(dd, na.rm = TRUE)), last = format(max(dd, na.rm = TRUE)), interviews = sum(!is.na(dd)))
  }
  by_q <- Filter(Negate(is.null), lapply(stats::setNames(names(qinfo), names(qinfo)), dates_of))
  st <- NULL; fw <- NULL
  dq <- hhq %||% names(qinfo)[1]                                  # fieldwork dates: household questionnaire, else the first questionnaire loaded
  i <- if (!is.null(dq)) match(ds[[dq]]$day, meta[[dq]]$vars) else NA_integer_
  if (length(i) == 1 && !is.na(i) && i + 2 <= length(meta[[dq]]$vars)) {
    v <- meta[[dq]]$vars
    hh <- read_any_cols(file.path(data_dir, meta[[dq]]$file), v[i:(i + 2)])
    dd <- as.Date(ymd_date(hh[[3]], hh[[2]], hh[[1]]))
    if (any(!is.na(dd))) {
      first <- min(dd, na.rm = TRUE); last <- max(dd, na.rm = TRUE)
      st <- format(max(first, last - 20))                       # default: the last 21 days of fieldwork
      fw <- list(first = format(first), last = format(last), days = as.integer(last - first) + 1L,
                 interviews = sum(!is.na(dd)), source = meta[[dq]]$file, by_questionnaire = by_q)
    }
  }
  cfg <- list(
    survey_name = survey_name, data_dir = data_dir, results_dir = file.path(data_dir, "ipm_results"),
    period = list(start = st, days = 21),
    fieldwork = fw,                                              # dates found in the household questionnaire (information)
    teams = teams,
    outputs = as.list(stats::setNames(rep(TRUE, length(ipm_output_names)), names(ipm_output_names))),
    hhm_groups = names(hhm_group_defs),
    extras = extras,
    datasets = ds
  )
  if (is.null(extras$hhm)) cfg$outputs$meannohhm <- FALSE
  if (is.null(extras$bh)) { cfg$outputs$everborn <- FALSE; cfg$outputs$u5deaths <- FALSE }
  if (is.null(extras$ant)) { cfg$outputs$ant_heap <- FALSE; cfg$outputs$ant_oor <- FALSE }
  else if (!length(extras$ant$flags)) cfg$outputs$ant_oor <- FALSE
  if (is.null(extras$fl)) cfg$outputs$fl <- FALSE
  cfg$inventory <- mics_inventory(ds, kind, dup)
  normalise_config(cfg)
}

# ---- What each uploaded file is, duplicates, missing files (#86) ----
# The usual MICS7 data files: what each one is, the questionnaire it is linked to, and what is lost without it
mics_kinds <- list(
  hh = list(label = "Household questionnaire", parent = NULL, core = TRUE,
            lost = "household interviews, teams and interview dates, and the files linked to it (hl, tn): most outputs"),
  hl = list(label = "Household members (list)", parent = "hh", core = TRUE,
            lost = "household members by age and sex: members listed, eligible members per household and age distribution"),
  tn = list(label = "Mosquito nets", parent = "hh", core = FALSE, lost = "mosquito nets"),
  wm = list(label = "Women's questionnaire", parent = NULL, core = TRUE,
            lost = "women's interviews, and the interviewer and date of the files linked to it (bh, fg, mm)"),
  bh = list(label = "Birth history", parent = "wm", core = TRUE, lost = "children ever born, birth history and under-5 deaths (F10, F11)"),
  fg = list(label = "Female genital mutilation (daughters)", parent = "wm", core = FALSE, lost = "FGM of daughters"),
  mm = list(label = "Maternal mortality (siblings)", parent = "wm", core = FALSE, lost = "maternal mortality (F12)"),
  mn = list(label = "Men's questionnaire", parent = NULL, core = FALSE, lost = "men's interviews"),
  ch = list(label = "Children under 5 questionnaire", parent = NULL, core = TRUE, lost = "under-5 interviews and anthropometry (F9)"),
  fs = list(label = "Children 5-17 questionnaire", parent = NULL, core = TRUE, lost = "5-17 interviews and foundational learning")
)
base_name <- function(f) sub("[[:space:]]*[(][0-9]+[)]$", "", tools::file_path_sans_ext(f))   # "hh (1).sav" (a second download) is hh
kind_label <- function(k) if (!is.null(mics_kinds[[k]])) mics_kinds[[k]]$label else if (k == "other") "Other file" else paste0("Questionnaire (", toupper(k), ")")

# kind of a file from its content (not its name): questionnaire panel, else the variables of the linked MICS files
mics_file_kind <- function(m, q = NULL) {
  if (!is.null(q)) { k <- unname(c(HH = "hh", WM = "wm", MWM = "mn", UF = "ch", FS = "fs")[q$panel]); return(if (is.na(k)) tolower(q$panel) else k) }
  v <- m$vars
  if ("BH5" %in% v || "BH4Y" %in% v) return("bh")
  if (all(c("HL1", "HL4", "HL6") %in% v)) return("hl")
  if (any(grepl("^MM[0-9]", v))) return("mm")
  if (any(grepl("^FG[0-9]", v))) return("fg")
  if (any(grepl("^TN[0-9]", v))) return("tn")
  "other"
}

# Files that are the same questionnaire (hh.sav and "hh (1).sav", hh.sav and hh.dta): keep the one with the latest
# interview, then the most records; the others are listed with the reason
mics_dedupe <- function(data_dir, meta, q, kind) {
  key <- ifelse(kind == "other", make.names(tolower(base_name(names(kind)))), kind)
  out <- list()
  for (k in unique(key[duplicated(key)])) {
    fs <- names(kind)[key == k]
    st <- lapply(fs, function(f) {
      m <- meta[[f]]; n <- tryCatch(nrow(read_any_cols(file.path(data_dir, f), m$vars[1])), error = function(e) NA_integer_); last <- as.Date(NA)
      i <- if (!is.null(q[[f]])) match(q[[f]]$day, m$vars) else NA
      if (!is.na(i) && i + 2 <= length(m$vars)) {
        x <- tryCatch(read_any_cols(file.path(data_dir, f), m$vars[i:(i + 2)]), error = function(e) NULL)
        if (!is.null(x) && ncol(x) == 3) { d <- as.Date(ymd_date(x[[3]], x[[2]], x[[1]])); if (any(!is.na(d))) last <- max(d, na.rm = TRUE) }
      }
      list(n = n, last = last)
    })
    last <- do.call(c, lapply(st, `[[`, "last")); n <- vapply(st, `[[`, 0L, "n")
    o <- order(-as.numeric(last), -n, nchar(fs), fs, na.last = TRUE); w <- fs[o[1]]      # same data: the plain name (hh.sav before "hh (1).sav")
    desc <- function(j) paste(c(if (!is.na(last[j])) paste("last interview", format(last[j], "%d %b %Y")), if (!is.na(n[j])) paste(format(n[j], big.mark = ","), "records")), collapse = ", ")
    for (j in o[-1]) out[[length(out) + 1]] <- list(file = fs[j], kind = kind[[fs[j]]], kept = w,
      reason = if (identical(desc(j), desc(o[1]))) sprintf("%s is a second copy of %s (%s, %s): %s was used.", fs[j], w, kind_label(kind[[w]]), desc(o[1]), w)
               else sprintf("%s and %s are both the %s: %s was used (%s); %s was ignored (%s).", w, fs[j], tolower(kind_label(kind[[w]])), w, desc(o[1]), fs[j], desc(j)))
  }
  out
}

# Message when no questionnaire was uploaded (e.g. only bh.sav): what each file is and what to add
mics_no_questionnaire_msg <- function(kind, meta) {
  what <- vapply(names(kind), function(nm) sprintf("%s is the %s", meta[[nm]]$file, tolower(kind_label(kind[[nm]]))), "")
  need <- unique(unlist(lapply(kind, function(k) mics_kinds[[k]]$parent)))
  need <- unique(c(need, if ("wm" %in% need) "hh"))
  add <- if (length(need)) paste0("Add ", paste(vapply(need, function(k) sprintf("%s.sav (%s)", k, tolower(mics_kinds[[k]]$label)), ""), collapse = " and "),
                                  ": the interviewer, team and interview date come from the questionnaire. ")
         else "Add the questionnaire files (hh.sav, wm.sav, ch.sav, fs.sav ...). "
  paste0("No questionnaire among the files: ", paste(what, collapse = "; "), ". ", add,
         "The files already loaded are kept: drop the missing ones to add them.")
}

# Inventory for the app: one row per file used, duplicates ignored, usual files missing, notes on links
mics_inventory <- function(ds, kind, dup) {
  files <- lapply(names(ds), function(nm) { d <- ds[[nm]]
    list(file = d$file, dataset = nm, kind = kind[[nm]], label = kind_label(kind[[nm]]),
         use = if (!is.null(d$result)) "questionnaire" else if (!is.null(d$parent)) paste("linked to", ds[[d$parent]]$file) else "not used") })
  notes <- character()
  for (nm in names(ds)) {
    d <- ds[[nm]]; exp <- mics_kinds[[kind[[nm]]]]$parent
    if (!is.null(d$result)) next
    if (is.null(d$parent)) notes <- c(notes, sprintf("%s (%s) is not used: no questionnaire it can be linked to%s.", d$file, tolower(kind_label(kind[[nm]])),
                                                      if (!is.null(exp)) sprintf(" - add %s.sav (%s)", exp, tolower(mics_kinds[[exp]]$label)) else ""))
    else if (!is.null(exp) && !exp %in% kind) notes <- c(notes, sprintf("%s (%s) belongs to %s.sav (%s), which is not loaded: it is linked to %s instead, so its interviewer and date are those of that questionnaire.",
                                                                         d$file, tolower(kind_label(kind[[nm]])), exp, tolower(mics_kinds[[exp]]$label), ds[[d$parent]]$file))
  }
  miss <- setdiff(names(mics_kinds), kind)
  list(files = files, duplicates = dup, notes = notes,
       missing = lapply(miss, function(k) list(kind = k, file = paste0(k, ".sav"), label = mics_kinds[[k]]$label, core = mics_kinds[[k]]$core, lost = mics_kinds[[k]]$lost)))
}

#' @rdname mics_autoconfig
#' @export
mics7_autoconfig <- mics_autoconfig

read_any_cols <- function(path, cols) {
  ext <- tolower(tools::file_ext(path))
  x <- tryCatch(if (ext == "sav") haven::read_sav(path, col_select = tidyselect::any_of(c(cols, tolower(cols))))
                else haven::read_dta(path, col_select = tidyselect::any_of(c(cols, tolower(cols)))),
                error = function(e) read_any(path))
  names(x) <- toupper(names(x))
  x[, intersect(cols, names(x)), drop = FALSE]
}

# Derive interviewer ranges per team from the supervisor / team leader variable
derive_team_ranges <- function(data_dir, ds, meta, qinfo) {
  pairs <- list()
  for (nm in names(qinfo)) {
    sup <- qinfo[[nm]]$supervisor; int <- qinfo[[nm]]$interviewer
    if (is.null(sup)) next
    x <- read_any_cols(file.path(data_dir, meta[[nm]]$file), c(int, sup))
    if (ncol(x) < 2) next
    pairs[[nm]] <- data.table(interv = as.numeric(x[[int]]), sup = as.numeric(x[[sup]]))
  }
  if (!length(pairs)) return(list(ranges = character()))
  p <- rbindlist(pairs)[!is.na(interv) & !is.na(sup)]
  modal <- p[, .N, by = .(interv, sup)][order(-N)][, .SD[1], by = interv]
  r <- modal[, .(lo = min(interv), hi = max(interv)), by = sup][order(lo)]
  list(ranges = sprintf("%d-%d", as.integer(r$lo), as.integer(r$hi)), supervisor = as.character(r$sup))
}


#' Check of the flag settings, variable by variable
#'
#' Lists, for every dataset and module to test, each variable with its label and whether it will be tested,
#' ignored, or combined with its unit; also reports modules that match no variable and "variables to ignore"
#' that do not exist. Use it, as in the Stata application, to review the settings before running.
#' @param cfg configuration
#' @param meta named list of dataset metadata with \code{varlab} (named character: label by variable), as
#'   returned in \code{ipm_load(cfg, n_max = 400)$meta}
#' @return list(variables = data.table, modules = data.table, problems = character)
#' @export
ipm_flag_check <- function(cfg, meta) {
  cfg <- normalise_config(cfg)
  rows <- list(); probs <- character()
  for (nm in names(cfg$datasets)) {
    d <- cfg$datasets[[nm]]; m <- meta[[nm]]; if (is.null(m) || !length(d$flag_modules)) next
    vars <- names(m$varlab)
    ign <- expand_varlist(d$flag_ignore, vars)
    miss <- setdiff(unlist(strsplit(paste(d$flag_ignore, collapse = " "), "[[:space:]]+")), c(vars, ""))
    miss <- miss[!grepl("[*?-]", miss)]
    if (length(miss)) probs <- c(probs, sprintf("%s: variables to ignore not found: %s", nm, paste(miss, collapse = ", ")))
    units <- d$flag_units; partners <- vapply(units, function(u) { i <- match(u, vars); if (is.na(i) || i == length(vars)) "" else vars[i + 1] }, "")
    for (md in d$flag_modules) {
      mv <- expand_varlist(md, vars)
      if (!length(mv)) { probs <- c(probs, sprintf("%s: module %s matches no variable", nm, md)); next }
      txt <- if (!is.null(m$fmt)) { f <- m$fmt[mv]; !is.na(f) & grepl("^A", f) & suppressWarnings(as.integer(sub("^A", "", f))) > 1 } else rep(FALSE, length(mv))
      st <- ifelse(mv %in% ign, "ignored", ifelse(txt, "text - not tested", ifelse(mv %in% c(units, partners), "unit + number (tested together)", "tested")))
      rows[[length(rows) + 1]] <- data.table(dataset = nm, module = sub("[*]$", "", md), variable = mv, label = unname(m$varlab[mv]), status = st)
    }
  }
  v <- if (length(rows)) rbindlist(rows) else data.table(dataset = character(), module = character(), variable = character(), label = character(), status = character())
  mods <- v[, .(variables = .N, tested = sum(!status %in% c("ignored", "text - not tested")), ignored = sum(status == "ignored"),
                ignored_list = paste(variable[status == "ignored"], collapse = " ")), by = .(dataset, module)]
  list(variables = v, modules = mods, problems = probs)
}
