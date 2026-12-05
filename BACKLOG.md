# ipmR backlog

Bugs and improvements are logged here and released in batches of about 10 or more, not one release per fix.
Work happens on the `dev` branch; a batch is merged into `main` with a new version number, which publishes the release.

Status: `open`, `done (0.6.1)` = fixed on the dev branch and waiting for the next release, `done (x.y.z)` = released in that version.
Source: PM = Pierre Martel's review (Oct 2026), HW = Hrair, CL = found while testing.

## Data and datasets

| # | Issue | Source | Status |
|---|---|---|---|
| 1 | Datasets page: show the variables inherited from the parent dataset (e.g. "from parent: WM6D/M/Y", "from parent: HH3") instead of leaving the Interviewer/Day boxes looking empty; test the linking on a MICS6 survey (Lesotho 2018). | PM | done (0.5.0) |
| 2 | Data page "What was found" does not update when the interviewer (or other) variable is changed on the Datasets page. | PM | done (0.5.0) |
| 3 | Fieldwork dates are read from the household questionnaire only; also show first/last interview per questionnaire (WM, MN, CH...) on the Data page. | HW | done (0.5.0) |

## Flag settings

| # | Issue | Source | Status |
|---|---|---|---|
| 4 | Keep the initial module of each questionnaire (HH*, WM*, MN*, UF*, FS*): consent, result of interview, MICS Plus phone numbers... are important for IPM. | PM | done (0.5.0) |
| 5 | Choose "variables to ignore" from a list of the existing variables (with labels), not only by typing names. | PM | done (0.5.0) |
| 6 | Check of the flag settings per module (variables selected / ignored, with labels), as in the Stata application, before running. | PM | done (0.5.0) |
| 7 | Better default list of variables to ignore (CAPI-filled, derived, identifiers, non-questions); explain in the app why this choice matters for the flag rates. | PM | done (0.6.0) |

## Results and summary

| # | Issue | Source | Status |
|---|---|---|---|
| 8 | List of highly flagged questions, as in the Stata report, at the top of the summary. | PM | done (0.5.0) |
| 9 | Modules: show questions flagged / questions tested (e.g. 12/150) and include modules with many flagged questions even when the % is low (long modules are diluted). | PM | done (0.5.0) |
| 10 | Teams: "questions to target" instead of modules; caution that an interviewer can be flagged because team-mates are the ones doing poor work (consider "teams to observe/re-interview"). | PM | done (0.5.0) |
| 11 | Figures: sharp when enlarged (vector/SVG, readable numbers below the dots), and all figures viewable on one scrolling page. | PM | done (0.6.0) |
| 12 | Interactive flag plots: hovering a dot shows the flag table (answers of all interviewers of the team). | PM | done (0.6.0) |
| 22 | Descriptive charts (outputs 2-8) cover the whole fieldwork by week, as in the Stata IPM; shade the weeks of the period of analysis on each chart, and offer an option to show only those weeks. | HW | done (0.6.0) |
| 13 | AI-assisted reading of the Data & questionnaires table and other outputs. | PM | done (0.7.0.9002: tables and every figure) |

## Downloads and performance

| # | Issue | Source | Status |
|---|---|---|---|
| 14 | "Build report and files" is cut by the connection on shinyapps.io (limited account); make the build robust (background task, progress, partial downloads). | PM | done (0.6.0) |
| 23 | The idle timeout counts a long report build or run as inactivity: if the user does not touch the page for 30 min while it runs, the session (and the finished report) is deleted when the build ends. Treat a running task as activity. | CL | done (0.5.0) |
| 24 | Report build: the progress bar stays on "Writing report: flaganal" for many minutes with no detail; show progress inside the flag section (dataset, team, number of tables written). | HW | done (0.5.0) |
| 15 | A long run or AI call blocks every other user of the same server (single R process): run them as background tasks. | CL | done (0.6.0) |

## AI

| # | Issue | Source | Status |
|---|---|---|---|
| 16 | Preview only showed the evidence block, not the full request: now shows the exact request (endpoint, model, instructions, evidence, request, answer format, sizes, Ollama context window) for the plan and for a question, downloadable as JSON. | HW | done (0.5.0) |
| 17 | Switching connection (e.g. Claude to Ollama) can keep the previous connection's model name until the model list loads; reset the model at once and never send a model name from another connection. | CL | done (0.5.0) |
| 18 | Compact evidence mode for local models (High/Medium teams only, fewer readings): about a third of the size. | HW | done (0.6.0) |
| 19 | Number check gives false alarms on ranges: "5-16%" is read as the numbers 5 and -16 ("number(s) -16, -95 not found"). Read ranges as two positive numbers. | CL (gemma4 test) | done (0.5.0) |
| 20 | Plan display shows "hh EU hh EU" when the model puts the module in both the dataset and module fields; normalise before display. | CL (gemma4 test) | done (0.5.0) |
| 21 | Check that every High/Medium team of the scorecard is in the AI plan, and list the ones the model left out. | CL (gemma4 test) | done (0.5.0) |

## From a country IPM review (Oct 2026)

| # | Issue | Source | Status |
|---|---|---|---|
| 25 | Team labels T1-T17 instead of the supervisor codes (HH4) the field teams use; label teams by supervisor code when it is known. | HW | done (0.6.0) |
| 26 | Chi-square on sparse, many-category variables (e.g. BH4D day of birth, 31 values) gives false flags; add a minimum-expected-count rule or collapse rare categories (optional, keeping Stata parity by default). | HW | closed: simulation shows sparse chi-square is conservative and pooling does not reduce flags |
| 27 | Net-level (tn) records are not independent (several nets per household): test at household level or flag the caveat. | HW | done (0.6.0) |
| 28 | Height heaping by measurer (AN7), not only by team: that is what teams act on. | HW | done (0.6.0) |
| 29 | Foundational learning (FL) checks: assessment duration, no attempt, story reached, practice-question exits. | HW | done (0.6.1) |
| 30 | The "x times what chance would produce" headline overstates the effect (sparse cells, non-independent tests); reword and explain. | HW | done (0.6.0) |
| 31 | The app does not show its version: add "ipmR x.y.z" to the header or footer so users can check which release the server runs. | HW | done (0.6.0) |
| 32 | The app does not start when no AI connection is configured on the server ("attempt to set an attribute on NULL"); since 0.4.0. | CL | done (0.6.0) |
| 33 | Flag settings check: "RHS of == is length 0" under the module table when no module is selected (req(length(x)) does not stop on 0; same pattern in 4 other places). | HW | done (0.6.0) |
| 36 | One impossible or missing date on the first record (e.g. 31 Feb) blanked every date of the dataset (outputs empty, no period proposed). | CL (review Nov 2026) | done (0.6.1) |
| 37 | Interviewers were tested on their number of records, not on their answers to the question: flags from 1-4 answers (83 of 3,809 in Somalia) and 22% of tests on interviewers with < 5 answers, diluting the flag rate. Default now counts answers. | CL (review) | done (0.6.1) |
| 38 | The period of analysis covered one day more than asked (21 days = 22; label ended the day after the last interview). | CL (review) | done (0.6.1) |
| 39 | Records up to 6 days before week 1 were counted in week 1 (truncation instead of floor). | CL (review) | done (0.6.1) |
| 40 | With teams defined by a supervisor variable, linked files without that variable (hl, bh, mm, tn) lost their team and dropped out of every output; they now take the team of the parent record. | CL (review) | done (0.6.1) |
| 41 | One empty file or variable (common early in fieldwork) stopped the whole run; now a warning and the dataset is skipped. | CL (review) | done (0.6.1) |
| 42 | Missing, reversed or overlapping team ranges were accepted without error. | CL (review) | done (0.6.1) |
| 35 | Loading only an individual questionnaire (e.g. wm.sav, Madagascar MICS6) without the household file stops with "argument is of length zero" (no household questionnaire was taken as NA); fieldwork dates now come from the questionnaire loaded. | HW | done (0.6.1) |
| 34 | The report and the rule-based plan fail ("object 'rate' not found", "argument is of length zero") when the flag analysis is not part of the run. | CL (FL test on Somalia data) | done (0.6.1) |
| 43 | The app header and reports showed ipmR 0.6.0 in release 0.6.1 (version written by hand in R/report.R); now checked against DESCRIPTION by a test. | HW | done (0.6.2) |
| 44 | Three different ways to load the data (folder, files/zip, path) are confusing: one drop box that accepts a folder, files or a .zip, dropped or chosen. | HW | done (0.6.2) |
| 45 | Flag tests took 60 s on Somalia (one test at a time); vectorised engine with exact closed-form chi-square, identical results: 5 s. | CL (review Nov 2026) | done (0.6.2) |
| 46 | Stored graphs kept the whole data of the function that built them (1.1 GB of outputs on Somalia, 8 GB peak when writing the report); environments slimmed, images unchanged: 0.26 GB. | CL (review) | done (0.6.2) |
| 47 | Flag tables documents took about 4 minutes (officer adds tables one by one, slower with each); written as Word XML in one step: 8 s. Same for the large tables of the main report. | CL (review) | done (0.6.2) |
| 48 | Use several cores where available (graphs of the report), with automatic worker count and a fallback to one process. | HW | done (0.6.2) |
| 49 | Summary and scorecard used two separate rule sets and could contradict each other; one engine now feeds summary, scorecard, plan, AI and report. | CL (review Nov 2026) | done (dev) |
| 50 | Findings were not precise or actionable enough (long text, many signs); each issue now has a level (questionnaire / team / interviewer), a one-line headline with numbers, and a short action with owner and timing. | HW | done (0.9.0) |
| 51 | All questions flagged in most teams were 'high' and inflated team and interviewer flag counts; now questionnaire problems, counted once and left out of team/interviewer comparisons. | CL (review) | done (dev) |
| 52 | The within-team flag test cannot see a whole team doing the same thing wrong; added team vs rest-of-survey comparison (interview length, completion, 'don't know', household listing, FL). | HW | done (0.9.0) |
| 53 | Many small signs added up to High priority (T2 Somalia: 13 signs, 1 high); one issue per interviewer and area, none when the whole team has the same issue. | CL (review) | done (dev) |
| 54 | Low priority shown in green (reads as 'fine'); now grey. Priority rule rewritten and explained in app, report and AI evidence. | CL (review) | done (dev) |

## Speed, rule engine and new app (phases 2-4)

| # | Issue | Source | Status |
|---|---|---|---|
| 44 | One box to load the data: drop the export folder, the .sav / .dta files or a .zip on it, or click it to choose; only data files are sent (other files in the folder are ignored) | HW | done (0.6.2) |
| 45 | Flag tests: one grouped pass per block of questions instead of one test at a time, with an exact closed-form chi-square: 60 s to 5 s | HW | done (0.6.2) |
| 46 | Graphs no longer keep a hidden copy of the data they were built from (ggplot environments): stored outputs from 1.1 GB to 0.26 GB, which also makes the app's background runs and downloads lighter | HW | done (0.6.2) |
| 47 | Flag tables documents and the report's large tables are written as Word XML and put into the saved file in one step, instead of one element at a time: the 27 flag tables files from about 4 minutes to 8 s | HW | done (0.6.2) |
| 48 | Graphs of the report are drawn on several processes (forked on Linux, background R sessions on Windows; option workers, "auto" = cores - 1, at most 6 and one per 0.6 GB of free memory) | HW | done (0.6.2) |
| 49 | The summary, the team scorecard, the rule-based action plan, the AI evidence and the report now all read the same list of issues (ipm_scorecard()), so they can no longer contradict each other | HW | done (0.7.0) |
| 50 | Every issue is a questionnaire problem (a question or module flagged in most teams), a whole-team issue or an interviewer issue, with a one-line headline, the numbers, a short action, owner and timing | HW | done (0.7.0) |
| 51 | Questions flagged in most teams are questionnaire problems: listed once, and left out when teams and interviewers are compared (Somalia: 88 questions; flag rate without them 4.0% instead of 7.1%) | HW | done (0.7.0) |
| 52 | New team vs rest-of-survey comparison, for problems the within-team flag test cannot see (the whole team doing the same thing): interview length, completion, share of "don't know" answers, household members listed, FL assessment | HW | done (0.7.0) |
| 53 | One issue per interviewer and area (e.g | HW | done (0.7.0) |
| 54 | Team priority: High = team-wide excess of flags or 2+ high-severity issues; Medium = 1 high-severity issue or 3+ issues; Low otherwise | HW | done (0.7.0) |
| 55 | New home page after a run, "Briefing": what to act on this week - teams to act on (one line each with the first action), interviewers to observe now, questionnaire problems, a team health grid (each team x 8 areas: flags,... | HW | done (0.7.0) |
| 56 | Run history: each run keeps the list of issues found (codes, figures and headlines - no records) per survey and data export, so the next run shows what is new, what persists ("3rd run in a row, since 27 Nov") and what was... | HW | done (0.7.0) |
| 57 | The 6 setup steps are grouped under one "Setup" menu; after a run the app opens on the briefing | HW | done (0.7.0) |
| 58 | Briefing: High priority teams are shown in full; Medium priority teams are one line each, under "N Medium priority teams" (click to open) | HW | done (0.7.0) |
| 59 | The survey name is asked on the data page as well as on the settings page, and is empty until typed (it names the briefing, the reports and the run history); without a name the survey is called "MICS survey" | HW | done (0.7.0) |
| 60 | The period of analysis is written "14 Nov - 04 Dec 2018" everywhere (was "14Nov2018-04Dec2018") | HW | done (0.7.0) |
| 61 | New "Teams" page: one team at a time - priority, every issue with its figures, a bar comparing the team with its benchmark and the action; its interviewers (flags, interview length, completion, main issue); week-by-week charts... | HW | done (0.7.0) |
| 62 | New "Interviewers" page: the interviewer's issues, interview length and completion per questionnaire vs the team and the survey, a week-by-week chart and the modules with the most flags (questionnaire problems left out) | HW | done (0.7.0) |
| 63 | Supervisor brief: one page per team for the supervisor - what to do this week, the team issues, the interviewers to observe and a trend chart | HW | done (0.7.0) |
| 64 | Briefing: click a team or interviewer to open its page; the evidence window shows the same bars and has an "Open the team page" button | HW | done (0.7.0) |
| 65 | Follow-up of each issue: "Follow up" sets it to assigned (to whom), done or escalated, with a note | HW | done (0.7.0) |
| 66 | New "Questionnaire" page: questions (or modules) x teams, coloured by the share of tests flagged - a row dark in most teams is a questionnaire problem, a row dark in one or two teams is a team problem; point at a cell for the... | HW | done (0.7.0) |
| 67 | Ask the AI from the team, interviewer and questionnaire pages: the question is asked about that team, interviewer or the questionnaire, with suggested questions; answers stay on the page | HW | done (0.7.0) |
| 68 | Dark mode (switch in the top bar); phone layout (short title, cards two by two, tables scroll); one colour for medium priority everywhere; "Run now with these settings" on the data page, so a routine run is: drop the data,... | HW | done (0.7.0) |

## 0.9.0

| # | Issue | Source | Status |
|---|---|---|---|
| 76 | Two flag rates for the same team (T5: 5.0% in the scorecard, 4.3% in the issue "whole team has an excess of flags"): the scorecard counted all questions, the issues left out the questions flagged in most teams. The scorecard, interviewer table, rule-based plan, Word plan and AI evidence now use the rate without questionnaire problems, and say so. | HW | done (0.9.0) |
| 77 | The app does not start ("could not find function progression") when the R workspace has an object called `p` (a progressr progress counter restored from .RData on a work PC): the app's paragraphs used `p()`, now `tags$p()`. | HW | done (0.9.0) |
| 78 | Setup took six pages (Data, Settings & outputs, Datasets, Teams, Flag settings, Run) with long texts, even when everything was filled in automatically: now one page in three steps (Data, Review, Run), review parts with a status, only those needing a look open, a bar with what is left and the Run button. | HW | done (0.9.0) |
| 79 | The issue rules and priority thresholds were fixed in the code and the advanced flag parameters were hidden at the bottom of a page: Advanced analysis panel with all parameters, help, presets (Standard, Early fieldwork, Strict, Stata-compatible), changed settings listed with a reset and in the report. | HW | done (0.9.0) |
| 80 | Settings were only kept by saving and loading a YAML file: they are now remembered per survey name on the computer or server, and offered with the next data export. | HW | done (0.9.0) |
| 81 | The report always had everything (all sections and companion files) and the only sign it was ready was a short notification: the sections and files are now chosen in Downloads, only those are built (fewer graphs, faster), and a "Report complete" window with the download buttons opens when it is ready. | HW | done (0.9.0) |
| 82 | No way to look at a variable that was not flagged (e.g. "what does HC3 look like in team 2?", "how many don't know on WB4?"): Data explorer page with frequencies, numbers, last digit and break-down by team, interviewer, week or another variable, with a test. | HW | done (0.9.0) |
| 83 | The MICS7 Field Check Tables were only produced in SPSS by the central office (syntaxes F1-F20, targets.sps): Field check tables page with the same tables by team or interviewer, the targets as parameters, a summary grid of the targets not met, graphs, a performance overview by halves of fieldwork and the Excel workbook. | HW | done (0.9.0) |
| 84 | The question and module flag summaries could only be seen in the app (a colleague asked for a download to share them): "Flag summary to share (HTML)" and "Question and module flags (Excel)" on the Questionnaire page. | HW | done (0.9.0) |

## 0.9.1

| # | Issue | Source | Status |
|---|---|---|---|
| 85 | F8Q showed "Test not conducted" under the blank test: households not selected for the blank test were counted. The blank test now shows E. coli detected, not detected, households selected and % with E. coli only. | HW | done (0.9.1) |
| 86 | Uploading only bh.sav gave "No MICS questionnaire detected", nothing said which usual files were missing, the same questionnaire uploaded twice was read twice, and each drop replaced the files already loaded: each file is now named (what it is, what it is linked to), missing files are listed with what is lost, duplicates are resolved and reported, and drops add files (Clear the data to start again). | HW | done (0.9.1) |
| 87 | No check for questionnaires filled in without asking beyond the per-question flags: three trial answer-pattern checks (too-uniform answers, near-copies, fewer answers), scored per questionnaire, off by default (`answer_checks`), tested on 34 surveys with planted fakers. Not yet used in the briefing, scorecard or plan. | HW | done (0.9.1) |
