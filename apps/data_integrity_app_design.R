# data_integrity_app_design.R
#
# Exploring data integrity: is the data correct, what is missing, which values are outliers, what
# is the shape of the distribution, is the spread equal, and does a transformation help?
# Topics: checking values, missing values, outliers, shape, equal spread and transformations.
# Companion app of descriptives_app_design.R (same data module, house style and language switch).
#
# Tabs
#   Start:          the steps (each opens its tab), three principles and a short glossary.
#   Data:           upload a CSV file or use one of six built-in examples (simulated; each can be
#                   downloaded as CSV). Set the measurement level of each variable. Codes for
#                   missing values (e.g. -99 or 9) can be entered in the sidebar.
#   Check values:   text in a number column, possible codes for missing values, values outside the
#                   plausible limits that you set, duplicate rows and duplicate IDs, variables with
#                   one value, empty rows. A list of all flagged values, a plot of one variable,
#                   and a form to record a decision (correct, set to missing, keep).
#   Missing values: missing per variable, the patterns of missing values, how many rows are left when
#                   variables are analysed together, a comparison of rows with and without a missing
#                   value, and a demonstration of filling in the mean (why you should not).
#   Outliers:       four rules side by side (Tukey 1.5 x IQR and 3 x IQR, z-score, robust z-score),
#                   the masking effect of the z-score, a "what if" table (keep, set to missing,
#                   winsorise), and decisions with a reason.
#   Shape:          histogram with a normal curve, Q-Q plot with a band that shows how much a normal
#                   sample of the same size wiggles, skewness and kurtosis in words, a line-up (find
#                   your own Q-Q plot among eight normal ones), and a gallery of Q-Q patterns.
#   Equal spread:   spread per group (SD, IQR, ratio of the largest to the smallest SD) and the
#                   spread around a straight line (residuals against predicted values).
#   Transform:      ln, log10, square root, 1/x and x squared, before and after; can be added as a
#                   new variable.
#   Report:         the log of decisions, before and after, the cleaned data (CSV), the log (CSV)
#                   and a draft text for the method section.
#
# Didactic choices
#   - No null hypothesis tests (no Shapiro-Wilk, no z-tests of skewness and kurtosis, no Levene).
#     The app explains why, and uses descriptive and visual tools instead.
#   - Common misunderstandings are formulated correctly: the direction of skewness, the patterns
#     in a Q-Q plot (a bow = skewness, an S = tails), the central limit theorem (it is about the
#     distribution of the sample mean, not about the data), the normality assumption (about
#     residuals or values within groups), the residual plot (residuals against predicted values)
#     and "not significant, so equal" (absence of evidence).
#   - Every decision about the data needs a reason, which goes into the log and the report.
#   - Decisions are stored per row number and column number, so they survive a change of language.
#
# Privacy: do not upload names, e-mail addresses or numbers that lead to a person. For the check
# on duplicates, use a pseudonymous respondent number. In Shinylive the data stay in the browser.
#
# Language: English or Dutch, chosen at the top right. All texts are in the table `texts`.
# In Dutch the tables and plots use a decimal comma.
#
# Works in Shinylive (webR): only shiny, bslib and ggplot2 (with grid, which comes with R) are
# used. The fixed texts inside the plots are ASCII-only.

library(shiny)
suppressPackageStartupMessages(library(bslib))   # no "masked from 'package:utils'" in the console
library(ggplot2)

# Downloads in Chrome and Edge under shinylive (Chromium issue 468227): without the
# 'download' attribute, the browser takes the file name from the server. All download buttons
# in this app use this version.
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

# ---- Settings ----------------------------------------------------------------

default_lang <- "en"   # "en" or "nl": language when the app opens

max_groups     <- 8     # most groups for "Split by" (one colour per group)
max_preview    <- 15    # rows in the data preview
max_map_rows   <- 600   # most rows in the map of missing values (more rows: a regular selection)
n_sim_band     <- 199   # simulated normal samples for the band in the Q-Q plot

example_ids <- c("groups", "survey", "waiting", "depots", "shops", "students")

# Values that are often used as a code for missing values; flagged when they lie far from the rest
suspect_codes <- c(-99999, -9999, -999, -99, -9, 99, 999, 9999, 99999)

# Thresholds of the outlier rules
z_limit      <- 3     # |z| larger than this
robust_limit <- 3.5   # |robust z| larger than this (Iglewicz and Hoaglin)

# Colours (same system as descriptives_app_design.R)
col_series <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
col_main   <- "#257de0"   # blue: the data
col_flag   <- "#f47230"   # orange: flagged values, filled-in values
col_band   <- "#d4d4d4"   # grey: band of normal samples
col_ref    <- "#666666"   # reference lines
col_miss   <- "#0e3d7e"   # dark blue: missing in the map
col_pres   <- "#e6f0fc"   # very light blue: present in the map

# ---- Texts -------------------------------------------------------------------
# Texts inside plots (keys starting with p_, and gal_names, rule_short) are ASCII-only.

texts <- list()

texts$en <- list(
  dec = ".",
  window_title = "Exploring data integrity: check, clean and look at your data",
  title = "Data integrity",
  tab_data = "Data", tab_check = "Check values", tab_missing = "Missing values", tab_outliers = "Outliers",
  tab_shape = "Shape", tab_spread = "Equal spread", tab_transform = "Transform", tab_report = "Report",
  # start page
  tab_start = "Start",
  start_intro = c("This app helps you to check your data before you analyse them. Work through the steps in this order: each step builds on the previous one.",
                  "Every change to the data is a decision with a reason. The decisions are collected in a log; the tab Report turns them into a draft text for your method section.",
                  "Shape and Equal spread look at two different things: the shape of one distribution, and whether the variation is the same in groups and around a line. They can go wrong separately; a transformation can help for both, in particular when the spread grows with the level."),
  start_click = "Click a step to open its tab.",
  start_steps = list(
    list(tab = "data", q = "What is in the file?", tech = "Measurement level per variable, codes for missing values, preview."),
    list(tab = "check", q = "Are the values possible?", tech = "Plausible limits, codes such as -99, text in a number column, duplicate rows and IDs."),
    list(tab = "missing", q = "What is missing, and is that by chance?", tech = "Missing per variable, patterns, complete rows, rows with and without a missing value compared."),
    list(tab = "outliers", q = "Which values lie far from the rest, and why?", tech = "Tukey's fences, z-score and robust z-score, a 'what if' table, decisions."),
    list(tab = "shape", q = "What does one distribution look like?", tech = "Histogram with normal curve, Q-Q plot with band, line-up, skewness and kurtosis."),
    list(tab = "spread", q = "Is the variation equal in groups and around a line?", tech = "Ratio of the SDs per group; residuals around a straight line (and: does a straight line fit?)."),
    list(tab = "transform", q = "Does a transformation help?", tech = "ln, log10, square root, 1/x, x squared: before and after."),
    list(tab = "report", q = "What did you do, and why?", tech = "Log of decisions, before and after, draft text for the method section, cleaned data.")),
  start_principles_head = "Three principles",
  start_principles = c("Never overwrite the original file. Work on a copy and keep a log of every change.",
                       "A flag is a question, not a verdict. Look up the source before you change a value, and write down the reason.",
                       "Decide on your rules (limits, outlier rule) before you look at the results. If a decision changes the conclusion, report the analysis with and without it."),
  glossary_head = "Glossary",
  glossary = list(
    c("Measurement level", "Scale (interval or ratio: numbers with equal distances), ordinal (ordered categories) or nominal (categories without order). It decides which statistics and plots make sense."),
    c("Plausible limits", "The lowest and the highest value that is possible, e.g. 1 and 5 on a 5-point scale. A value outside them is probably an error."),
    c("Code for missing values", "A number such as -99 or 9 that means 'no answer'. If you do not declare it, it is counted as a real value."),
    c("Duplicate", "A row that occurs twice, e.g. a form that was sent twice."),
    c("Missing by chance: MCAR, MAR, MNAR", "MCAR (missing completely at random): whether a value is missing is related to nothing. MAR (missing at random): it is related to other variables you measured. MNAR (missing not at random): it is related to the missing value itself. With MAR and MNAR the complete rows can give a distorted picture."),
    c("Complete rows (listwise)", "Only the rows in which all variables of an analysis are present."),
    c("Pairwise", "Per pair of variables, the rows in which both values are present. Different numbers then rest on different rows."),
    c("IQR", "Interquartile range: Q3 − Q1, the width of the middle 50% of the values."),
    c("Tukey's fences", "Q1 − 1.5 × IQR and Q3 + 1.5 × IQR (far out: 3 × IQR). A boxplot shows the values outside them separately."),
    c("z-score", "How many standard deviations a value lies from the mean: (x − mean) / SD."),
    c("Robust z-score", "The same with the median and 1.4826 × MAD (median absolute deviation). Hardly affected by extreme values."),
    c("Masking", "Extreme values make the SD larger, so that their own z-scores become smaller and they are not flagged."),
    c("Winsorising", "Replacing an extreme value by the most extreme value that is not flagged."),
    c("Q-Q plot", "Each value against the value expected for a normal distribution. Normal data lie close to the diagonal."),
    c("Skewness", "Asymmetry. Positive: a long tail to the right; negative: a long tail to the left."),
    c("Kurtosis", "The weight of the tails compared with a normal distribution (0). Positive: more extreme values."),
    c("Normal distribution", "A symmetric, bell-shaped distribution, fully determined by its mean and SD. About 68%, 95% and 99.7% of the values lie within 1, 2 and 3 SD of the mean. A reference, not a requirement."),
    c("Residual", "Observed value minus the value predicted by the line."),
    c("Homoscedasticity", "Equal spread: the spread around the line, or within the groups, is the same everywhere."),
    c("Transformation", "Applying a function such as ln or the square root to all values, to change the shape of the distribution."),
    c("Geometric mean", "The mean of ln(x), transformed back: exp(mean of ln x). Less sensitive to a long tail to the right.")),
  # sidebar
  h_data = "Data",
  source = "Source of the data",
  src_upload = "Upload a CSV file",
  src_example = "Example data",
  example = "Example",
  ex_title = c(groups = "Three measurements in two groups", survey = "Employee survey with errors",
               waiting = "Waiting times at customer service", depots = "Delivery times of three depots",
               shops = "Advertising and revenue of 80 shops", students = "Exam results with missing values"),
  ex_info = c(groups = "50 measurements in two groups. Lesson: an input error that looks like an outlier; a symmetric and a skewed variable.",
              survey = "164 forms of an employee survey with five items (1 to 5). The data contain errors of several kinds. Answer 9 means 'no answer'. Lesson: check before you compute.",
              waiting = "400 contacts by phone or chat. Lesson: a long tail to the right is not an error; many 'outliers' are genuine values; a log transformation.",
              depots = "Delivery times of 60 parcels per depot. Lesson: is the spread equal in the groups?",
              shops = "80 shops. Lesson: residuals that fan out (funnel) or bend (curve).",
              students = "150 students, two exams. Exam 2 is missing for some students. Lesson: is a value missing by chance? What does filling in the mean do?"),
  ex_slug = c(groups = "three_measurements", survey = "employee_survey", waiting = "waiting_times",
              depots = "delivery_times", shops = "shops", students = "exam_results"),
  note_example = "Simulated data: no real persons.",
  download_example = "Download this example (CSV)",
  file_example = "example_%s.csv",
  file = "CSV file (.csv or .txt)",
  browse = "Browse...",
  note_upload = c("First row: names of the variables. Separator: comma, semicolon or tab.",
                  "Privacy: do not upload names, e-mail addresses or numbers that lead to a person. For the check on duplicates, use a pseudonymous respondent number."),
  missing_code = "Code for missing values (optional)",
  note_missing = "For example -99 or 9; several codes with a semicolon: -99; 999. Values with this code become missing in every tab.",
  msg_no_data = "Upload a file or choose example data.",
  err_read = "The file could not be read. Is it a CSV file with the names of the variables in the first row?",
  err_empty = "The file has no data.",
  status = "%d rows, %d variables",
  status_removed = "%d rows removed (see Report)",
  h_settings = "Settings",
  decimals = "Decimals",
  qmethod = "Quartiles",
  q_type7 = "Interpolation (common in statistics software)",
  q_halves = "Median of each half",
  apply_log = "Use the data after my decisions",
  note_apply = "Switch off to see the data as read. The decisions stay in the log.",
  lev = c(scale = "Scale (interval or ratio)", ordinal = "Ordinal (ordered categories)", nominal = "Nominal (categories)",
          identifier = "Identifier (not analysed)"),
  none = "(none)",
  var = "Variable",
  split = "Split by",
  group = "Groups",
  card_options = "Options",
  # data tab
  card_vars = "Variables and measurement levels",
  card_preview = "Preview of the data used now",
  col_var = "Variable", col_level = "Measurement level", col_distinct = "Different values",
  col_missing = "Missing", col_first = "First values", col_row = "Row",
  new_var = "new",
  notes_levels = c("The app guesses the level. Check it: codes like 1 to 5 can be ordinal, numbers with many different values are scale (interval or ratio).",
                   "Identifier: a respondent number or another code per row. It is not analysed, but you can use it to find duplicates (tab Check values)."),
  preview_note = "First %d of %d rows. The first column is the row number in the file; row numbers stay the same when rows are removed.",
  msg_no_numeric = "There is no numeric variable.",
  msg_no_vars = "There are no variables to analyse.",
  msg_too_few = "Too few values (at least 3, not all the same).",
  msg_no_values = "This variable has no values.",
  msg_no_groups = "Choose a variable with groups (nominal or ordinal, 2 to 8 categories).",
  # check values
  card_ck_summary = "Summary of the checks",
  ck_i_mixed = "Text in a number column: %d variable(s)",
  ck_i_codes = "Possible codes for missing values (such as -99): %d",
  ck_i_nolim = "Plausible limits: not set yet (see below)",
  ck_i_limits = "Values outside the plausible limits: %d (limits set for %d variables)",
  ck_i_dups = "Rows that are an exact copy of an earlier row: %d",
  ck_i_noid = "Duplicate IDs: choose an ID variable (below)",
  ck_i_ids = "IDs that appear more than once: %d, of which %d with different answers (ID variable: %s)",
  ck_i_const = "Variables with only one value: %d",
  ck_i_empty = "Rows without any value: %d",
  ck_code_detail = "%s: %s (%d times)",
  ck_summary_note = "A flag is a question, not a verdict: look up the original data (form, file, measurement) before you change anything.",
  card_limits = "Plausible limits",
  note_limits = "Fill in the lowest and highest value that is possible, e.g. 1 and 5 for a 5-point scale, or 16 and 70 for the age of employees. Leave a field empty for no limit. Decimal point or comma.",
  col_min = "Lowest", col_max = "Highest", col_lower = "Lower limit", col_upper = "Upper limit",
  card_dups = "Duplicates",
  ck_id = "ID variable",
  note_id = "Only a pseudonymous number (e.g. R001), never a name or e-mail address.",
  ck_copies = "Exact copies:",
  ck_copy_line = "Row %d is a copy of row %d",
  ck_ids_diff = "Same %s, different answers:",
  ck_id_line = "%s: rows %s",
  ck_no_dups = "No duplicate rows or IDs found.",
  ck_dup_note = "Exact copies are selected: the first row is kept. With the same ID and different answers, find out which form is right before you remove one.",
  ck_dup_rows = "Rows to remove",
  ck_dup_btn = "Remove the selected rows",
  card_mixed = "Text in a number column",
  ck_mixed_note = "Such a column is read as text, so it cannot be analysed as numbers. Convert it: the values that are not numbers become missing. Better still: look up the right value and correct it in your file.",
  ck_mix_var = "Variable",
  ck_mix_btn = "Convert to numbers",
  row_value = "row %s: %s",
  card_flags = "Flagged values",
  ck_no_flags = "No values flagged.",
  col_value = "Value", col_problem = "Check", col_id = "ID",
  ck_more = "The first rows are shown; in total %d.",
  ck_download = "Download the list (CSV)",
  file_flags = "flagged_values.csv",
  prob_mixed = "Text in a number column",
  prob_code = "Possible code for missing",
  prob_limit = "Outside the limits (%s to %s)",
  prob_dup_row = "Copy of row %d",
  prob_dup_id = "Same ID in rows %s",
  prob_empty = "Row without any value",
  card_ck_one = "Look at one variable and decide",
  ck_var = "Variable",
  ck_plot_note = "%d flagged value(s) of this variable are orange, with their row number.",
  ck_plot_none = "No flagged values in this variable.",
  # decisions
  dec_head = "Decision",
  dec_rows = "Rows",
  dec_rows_ph = "Choose one or more rows",
  dec_action = "What do you do?",
  action_ch = c(correct = "Correct the value", exclude = "Set to missing", winsor = "Winsorise",
                keep = "Keep (and write down why)"),
  dec_value = "Correct value",
  dec_reason = "Reason (required)",
  dec_add = "Add to the log",
  dec_added = "Added to the log as decision %d. See the tab Report.",
  dec_not_applied = "Note: the switch 'Use the data after my decisions' is off.",
  dec_err_rows = "Choose at least one row.",
  dec_err_reason = "Write a reason (at least 3 characters).",
  dec_err_one = "Correct one value at a time: choose one row.",
  dec_err_value = "Type the correct value as a number.",
  # missing values
  card_mi_vars = "Missing per variable",
  card_mi_map = "Map of missing values",
  card_mi_cc = "What is left when variables are analysed together?",
  card_mi_rel = "Is the missing related to another variable?",
  mi_y = "Variable with missing values",
  mi_x = "Compare on",
  note_mi_rel = "The rows where the first variable is missing are compared with the other rows.",
  card_mi_imp = "Filling in the mean: a demonstration of why you should not",
  mi_explain_head = "Missing by chance or not? Three kinds of missing values",
  mi_total = "%d of %d values (%s%%) are missing; %d of %d rows (%s%%) have at least one missing value.",
  mi_codes_used = "Codes treated as missing: %s.",
  mi_complete = "nothing (complete rows)",
  col_rows = "Rows", col_pct = "%", col_missing_in = "Missing in",
  mi_patterns_head = "Patterns (%d in total)",
  mi_more_patterns = "%d more patterns with fewer rows.",
  mi_cc_line = "Rows without any missing value: %d of %d (%s%%), on %d variables.",
  mi_pairs_head = "Rows with both values present, per pair of numeric variables (pairwise):",
  mi_cc_notes = c("Most analyses use only the rows in which all their variables are present (listwise). With many variables, little may be left.",
                  "Other analyses use, per pair of variables, the rows in which both values are present (pairwise), e.g. a table of correlations. Each number then rests on different rows. Report n per analysis."),
  mi_nothing = "These data have no missing values: nothing to compare.",
  mi_same = "Choose two different variables.",
  mi_none = "%s has no missing values. Choose another variable.",
  mi_all = "%s has no values.",
  mi_cmp_cat_note = "If the share of missing values differs clearly between the categories, the values are probably not missing by chance.",
  mi_diff_line = "Difference in %s: %s SD (mean of the rows with a missing value minus the mean of the other rows, in SDs of the other rows).",
  mi_small_group = "Fewer than 20 rows with a missing value: a difference can easily arise by chance.",
  mi_cmp_note = "If the two groups differ, the values are probably not missing by chance. An analysis of only the complete rows can then give a distorted picture.",
  mi_imp_num = "Filling in the mean needs a numeric variable with missing values.",
  st_n = "n", st_mean = "Mean", st_median = "Median", st_sd = "SD", st_var = "Variance", st_iqr = "IQR",
  st_madr = "MAD robust", st_skew = "Skewness", st_kurt = "Kurtosis",
  st_r_with = "r with %s",
  mi_imp_notes = c("The mean stays the same, but the SD becomes smaller: all filled-in values lie exactly in the middle.",
                   "Relations with other variables become weaker (r closer to 0), and n seems larger than the information you really have.",
                   "Better: report how many values are missing, compare the rows with and without a missing value (above), and if needed use a method such as multiple imputation (outside this course)."),
  mi_explain = c("1. Completely by chance (MCAR, missing completely at random): whether a value is missing has nothing to do with anything. Example: a form was lost. The complete rows are then a random part of all rows: you lose precision, but the picture is not distorted.",
                 "2. Related to something you measured (MAR, missing at random): e.g. exam 2 is missing more often for students with a lower score on exam 1, and you know that score. Compare the rows with and without a missing value (above) to see such a relation.",
                 "3. Related to the missing value itself (MNAR, missing not at random): e.g. the question about pay is missing more often for employees who are dissatisfied with their pay. You cannot see this in the data. Think about the reasons, and be careful with conclusions.",
                 "You can never prove from the data that values are missing completely by chance. A comparison can show that they are not."),
  # outliers
  card_ol_plot = "Values and the rule",
  card_ol_table = "Values flagged by at least one rule",
  card_whatif = "What if? Statistics with and without the flagged values",
  ol_explain_head = "How do the rules work?",
  ol_handle_head = "What do you do with an outlier?",
  ol_rule = "Rule",
  rule_ch = c(tukey = "Boxplot rule: 1.5 x IQR (Tukey)", tukey3 = "Far out: 3 x IQR (Tukey)",
              z = "z-score: |z| > 3", robust = "Robust z-score: |z| > 3.5"),
  rule_short = c(tukey = "Tukey 1.5 x IQR", tukey3 = "Tukey 3 x IQR", z = "|z| > 3", robust = "robust |z| > 3.5"),
  rule_note = c(tukey = "Outside Q1 - 1.5 x IQR or Q3 + 1.5 x IQR: the points that a boxplot shows separately.",
                tukey3 = "Outside Q1 - 3 x IQR or Q3 + 3 x IQR: only the values far away.",
                z = "More than 3 SDs from the mean. Mean and SD are themselves pulled by extreme values. In a normal distribution about 0.3% of the values lie beyond 3 SD: with 1000 values about 3, so a few flags are to be expected, also without errors.",
                robust = "More than 3.5 robust SDs (1.4826 x MAD) from the median. Hardly pulled by extreme values."),
  p_all = "All",
  ol_masking = "The robust z-score flags %d value(s) that the z-score does not flag. Extreme values make the SD larger, so that they hide themselves (masking).",
  ol_skewed = "Many flagged values in a skewed distribution: these may be genuine values in the long tail rather than errors. Check the source before you change anything, and look at the tabs Shape and Transform.",
  p_missing_left = "Missing values left out: %d",
  ol_none = "No value is flagged by any of the rules.",
  col_rz = "robust z",
  ol_col_tukey = "Tukey: IQRs outside the box (limit 1.5 / 3)", ol_col_z = "z (limit 3)", ol_col_rz = "robust z (limit 3.5)",
  ol_table_note = "Orange: beyond the limit of that rule (Tukey: orange from 1.5 IQRs, bold from 3 IQRs, far out). Shaded: the rule you chose; the table is sorted by it. Tukey: the distance from the box (Q1 or Q3) in IQRs; – = inside the box. With a split, the rules are computed per group.",
  wi_now = "As now", wi_excl = "Flagged set to missing", wi_win = "Flagged winsorised", wi_read = "As read (before decisions)",
  wi_rows = c(n = "n", mean = "Mean", sd = "SD", median = "Median", iqr = "IQR", min = "Lowest", max = "Highest",
              skew = "Skewness"),
  wi_note = "%d value(s) flagged with the rule %s. The columns show what would happen with all flagged values; the data only change when you add a decision.",
  wi_split_note = "With a split, the rule is applied within each group; the statistics are for all groups together.",
  ex_ol_intro = "Worked out for the most extreme value: row %s, value %s%s.",
  ex_tukey = "Quartiles Q1 and Q3, interquartile range IQR = Q3 - Q1. Values outside the fences are flagged.",
  ex_tukey_f = "Q1 = %s, Q3 = %s, IQR = %s; fences 1.5 × IQR: %s and %s; fences 3 × IQR: %s and %s",
  ex_z = "How many standard deviations is the value from the mean?",
  ex_z_f = "z = (x − mean) / SD = (%s − %s) / %s = %s",
  ex_rz = "The same idea with the median and the MAD (median of the absolute deviations from the median). The factor 1.4826 makes 1.4826 × MAD equal to the SD for normal data.",
  ex_rz_f = "robust z = (x − median) / (1.4826 × MAD) = (%s − %s) / (1.4826 × %s) = %s",
  ex_masking = "Masking: an extreme value enlarges the SD, so its own z-score becomes smaller. With n values, |z| can never be larger than (n − 1)/√n: with n = 10 that is at most 2.85, so with 10 values the z-rule can never flag anything. The median and the MAD hardly change because of one extreme value.",
  ol_handle = c("First find the cause. A rule only shows that a value is unusual, not that it is wrong.",
                "Error (typing, measurement, unit, code for missing)? Look up the right value and correct it. If you cannot, set it to missing.",
                "Genuine but extreme value? Keep it. In a skewed distribution (incomes, waiting times) extreme values are to be expected. Consider a transformation or a method that is not sensitive to extreme values (median, IQR).",
                "Value from another population (e.g. a manager in a survey of students)? Then it does not belong to the question; remove it and say so.",
                "Winsorising replaces a flagged value by the most extreme value inside the fences. It keeps the row, but changes the data: always report it. (Another form uses percentiles, e.g. the 5th and 95th.)",
                "Removing values because the result then looks better is not allowed. Decide on rules before you look at the results, write down every decision with a reason, and report the analysis with and without the values if they change the conclusion."),
  # shape
  note_shape = "Is the distribution symmetric, are the tails like those of a normal distribution? Look at the plots first, then at the numbers.",
  card_sh_plot = "Histogram and Q-Q plot",
  sh_normal_head = "What is a normal distribution?",
  sh_normal = c("A normal distribution is a symmetric, bell-shaped distribution. Mean, median and mode are equal, and the shape is fully determined by the mean and the standard deviation.",
                "About 68% of the values lie within 1 SD of the mean, about 95% within 2 SD and 99.7% within 3 SD (the 68-95-99.7 rule). The table under the graph compares your data with these percentages.",
                "It is a model, not a requirement for your data. Many real variables are not normal: amounts and waiting times are often skewed to the right, scores close to a maximum often skewed to the left, and a Likert item has only a few values.",
                "The normal distribution is a reference: how does my distribution differ from it? Symmetric or skewed, heavier or lighter tails, one peak or two?",
                "That helps to choose the numbers: close to normal, the mean and the SD describe the data well; clearly skewed or with outliers, the median and the IQR often describe them better.",
                "The dashed curve and the Q-Q plot compare your data with a normal distribution with the same mean and SD. When normality matters for an analysis, and when it does not, is explained under \u201cWhat does 'normally distributed' mean as an assumption?\u201d"),
  norm_head = "Compared with a normal distribution",
  norm_rows = c("Within mean \u00b1 1 SD (|z| \u2264 1)", "Within mean \u00b1 2 SD (|z| \u2264 2)",
                "Within mean \u00b1 3 SD (|z| \u2264 3)", "Below mean \u2212 2 SD (z < \u22122)",
                "Above mean + 2 SD (z > 2)"),
  norm_expected = "Normal distribution",
  norm_observed = "These data",
  norm_notes = c("z = (x \u2212 mean) / SD: how many standard deviations a value lies from the mean.",
                 "Close to the percentages of the normal distribution: the SD can be read as usual, about two thirds of the values lie within 1 SD of the mean.",
                 "Clearly more than 68% within 1 SD, together with values beyond 3 SD: heavier tails; a few extreme values make the SD large, so that most values lie close to the mean in SD units. Fewer beyond 2 SD than expected: lighter tails, or a variable with few different values.",
                 "Unequal tails (below against above): a skewed distribution. Many values above mean + 2 SD and none below: skewed to the right.",
                 "With a small n these percentages vary a lot by chance. Look at the shape in the graph as well."),
  p_norm_caption = "Dashed line: normal distribution with the same mean and SD",
  sh_read_head = "How do you read a Q-Q plot? (gallery)",
  sh_why_head = "Why no normality test here?",
  sh_assume_head = "What does 'normally distributed' mean as an assumption?",
  card_lineup = "Line-up: can you find your own data?",
  note_lineup = "Your Q-Q plot is hidden among eight Q-Q plots of samples from a normal distribution of the same size. If you cannot find your data, they do not differ much from normal data of this size. (All values of the variable, without split.)",
  sh_new = "New line-up",
  sh_guess = "Which plot shows your data?",
  sh_show = "Show the answer",
  lu_choose = "Choose a number first.",
  lu_right = "Right: your data are in plot %d. They differ visibly from normal samples of this size.",
  lu_wrong = "Your data are in plot %d.",
  lu_wrong_note = "Hard to find? Then the shape of your data is not very different from what normal samples of this size show.",
  col_outside_band = "Outside band",
  col_words = "In words (rule of thumb)",
  sw_sym = "roughly symmetric", sw_right = "skewed to the right (long tail to the right)",
  sw_left = "skewed to the left (long tail to the left)", sw_mod = "moderately", sw_strong = "strongly",
  kw_heavy = "heavier tails than normal", kw_light = "lighter tails than normal", kw_normal = "tails about as normal",
  sh_notes = c("Skewness and kurtosis as in most statistics software (kurtosis: 0 for a normal distribution). Rules of thumb: |skewness| < 0.5 roughly symmetric, 0.5 to 1 moderately skewed, above 1 strongly skewed; kurtosis above 1 heavier tails, below -1 lighter tails.",
               "Outside band: points outside the grey band in the Q-Q plot. Also with normal data a few points lie outside it (about 1 in 20). A pattern matters more than the count: a bow, an S, or points far away at the ends."),
  sh_read = c("Each point is one value. Horizontally: where the value would lie if the data were normal (in SDs). Vertically: where it really lies (z-score). Normal data lie close to the diagonal.",
              "The grey band shows how much the points of normal samples of this size wiggle around the line. The smaller n, the wider the band.",
              "A bow (both ends on the same side of the line) points to skewness: ends above the line = skewed to the right, ends below = skewed to the left.",
              "An S (the ends on opposite sides) points to the tails: low end below and high end above the line = heavier tails (more extreme values) than normal; the reverse = lighter tails.",
              "Steps: values that are rounded or an answer scale with few values (e.g. 1 to 5). A single point far away: a possible outlier.",
              "These two patterns are often swapped. The gallery below shows each pattern with its histogram."),
  sh_why = c("Tests such as Shapiro-Wilk, and z-scores of skewness and kurtosis, answer the question whether the population is exactly normal. That is never exactly true, and it is not the question.",
             "With a large n such a test almost always 'finds' a deviation, also when it does not matter. With a small n it almost never finds one, also when it does matter. The outcome says more about n than about your data.",
             "The useful question is: how large is the deviation, and does it matter for the analysis you want to do? For that you look at the plots (with the band for your n) and at the size of skewness and kurtosis.",
             "That is why this app shows no p-values. Your teacher or your statistics software may ask for them later; you then know what they do and do not say."),
  sh_assume = c("For a t-test, ANOVA or regression, the assumption is not that each variable is normally distributed. It is about the residuals (regression, ANOVA) or the values within each group (t-test). Look at the shape per group (Split by) or at the residuals (tab Equal spread).",
                "The central limit theorem is about the distribution of the sample mean: with a larger sample, the mean of repeated samples is closer to normally distributed. The data themselves do not become more normal with a larger n: a skewed variable stays skewed.",
                "The rule of thumb 'n > 30 is enough' is not a law. With strongly skewed data or extreme values you need more, and the mean may not be the right summary at all.",
                "What to do if the shape is far from normal? Report the median and IQR, consider a transformation (tab Transform), or use a method that does not assume normality."),
  # spread
  card_sp_groups = "Spread per group",
  note_sp_groups = "Do the groups have about the same spread? This matters for the comparison of means (t-test, ANOVA).",
  card_sp_line = "Spread around a straight line (residuals)",
  note_sp_line = "Is the spread around the line the same everywhere (homoscedasticity), and is a straight line suitable (linearity)?",
  sp_x = "x (predictor)", sp_y = "y (outcome)",
  sp_same = "Choose two different variables.",
  sp_ratio = "Largest SD / smallest SD = %s (%s and %s).",
  sp_ratio_big = "The spread differs clearly (ratio 2 or more, a rule of thumb). Compare means with a method that does not assume equal spread (e.g. Welch's t-test), and describe the difference in spread itself: it can be a finding.",
  sp_ratio_small = "The spread is about the same (ratio below 2, a rule of thumb). With small groups the SDs vary a lot by chance.",
  sp_notes = c("Rule of thumb: a ratio of the largest to the smallest SD below 2 (variances: below 4) is usually no problem, certainly with groups of about equal size.",
               "Levene's test is often used with the reasoning 'not significant, so the variances are equal'. That is a reasoning error: not finding a difference is no proof that there is none (absence of evidence is not evidence of absence)."),
  sp_eq = "Straight line (least squares): %s",
  sp_thirds = c("Low predicted values", "Middle", "High predicted values"),
  col_pred_range = "Predicted values", col_resid_sd = "SD of the residuals",
  sp_resid_ratio = "Largest / smallest SD of the residuals over the three thirds: %s.",
  sp_resid_big = "The spread around the line changes clearly (ratio 2 or more, a rule of thumb): a funnel. Standard errors and confidence intervals of the regression are then not reliable. If the spread grows with the level, a log transformation of y can help.",
  sp_resid_small = "The spread around the line is about the same everywhere (ratio below 2, a rule of thumb).",
  sp_resid_notes = c("Read the plot on the right: a band of points without a pattern around 0 is good. A funnel (spread grows or shrinks) = unequal spread. A curve (the orange line bends) = the relation is not straight.",
                     "Plot the residuals against the predicted values, not against the observed y: residuals always go up with y, also when the model is good."),
  # transform
  tr_fun = "Transformation",
  fun_ch = c(ln = "ln(x): natural logarithm", log10 = "log10(x)", sqrt = "Square root", inv = "1/x",
             sq = "x squared"),
  fun_note = c(ln = "For a long tail to the right (incomes, waiting times, amounts). Differences become ratios: a difference of 0.1 in ln is about 10%; this holds for small differences only (0.5 is about 65%).",
               log10 = "The same shape as ln, other units: 1 step = a factor 10.",
               sqrt = "A milder transformation for a tail to the right, e.g. for counts.",
               inv = "A strong transformation. The order reverses: large values become small.",
               sq = "For a long tail to the left (e.g. scores close to the maximum)."),
  tr_shift = "The variable has values of 0 or below, so %s is added first: %s. Differences on the log scale are then about ratios of x plus that constant, not of x itself.",
  tr_add_head = "Add as a new variable",
  tr_add = "Add to the data",
  tr_err_new = "Choose an original variable (not one that was made by a transformation).",
  card_tr_plot = "Before and after",
  tr_geo = "Mean back-transformed to the original units (geometric mean): %s. Compare: mean %s, median %s. Results on the log scale are about the geometric mean, not about the ordinary mean.",
  tr_geo_shift = "Mean back-transformed to the original units, with the constant subtracted again: %s. Because the constant was added first, this is not exactly the geometric mean of x. Compare: mean %s, median %s.",
  tr_notes = c("A transformation changes the question: an analysis of ln(x) is about ratios, not about differences in the original units. Explain this when you report.",
               "Outliers are pulled in by a log or square root. That is not a reason to transform: transform because of the shape of the whole distribution or because the spread grows with the level.",
               "The new variable appears in all tabs and in the cleaned data (tab Report)."),
  # report
  card_log = "Log of decisions",
  rp_empty = "No decisions yet. Decisions are made in the tabs Check values, Outliers and Transform.",
  rp_undo = "Remove the last decision",
  rp_clear = "Remove all decisions",
  rp_drop = "Remove row(s)", rp_convert = "Convert text to numbers", rp_transform = "New variable %s = %s",
  origin = c(ck = "Check values", ol = "Outliers", dup = "Duplicates", mix = "Text in number column", tr = "Transform"),
  col_tab = "Tab", col_rows_log = "Row(s)", col_action = "Decision", col_change = "Old → new", col_reason = "Reason",
  rp_not_applied = "The switch 'Use the data after my decisions' is off: the decisions are not applied.",
  card_before_after = "Before and after",
  rp_rows = "Rows in the file: %d; rows used now: %d.",
  rp_values = "Values changed or set to missing: %d.",
  rp_new_vars = "New variables: %s.",
  rp_no_change = "No values changed.",
  rp_before = "before", rp_after = "after",
  rp_compare_note = "Before: the data as read (with the codes for missing values). After: with all decisions.",
  card_methods = "Draft text for the method section",
  m_intro = "The data (%d rows, %d variables) were checked for errors, missing values and outliers before the analysis.",
  m_codes = "The codes %s were treated as missing values.",
  m_drop = "%d row(s) were removed (rows %s); reason: %s.",
  m_convert = "In %s, %d value(s) that were not numbers were set to missing; reason: %s.",
  m_transform = "A new variable %s = %s was made from %s; reason: %s.",
  m_correct = "%s, row %s: the value %s was corrected to %s; reason: %s.",
  m_exclude = "%s: %d value(s) were set to missing (rows %s; values %s); reason: %s.",
  m_winsor = "%s: %d value(s) were winsorised (rows %s; rule %s; %s became %s); reason: %s.",
  m_keep = "%s: %d flagged value(s) were kept (rows %s; values %s); reason: %s.",
  m_none = "No values were changed.",
  m_missing = "%d variables have missing values, at most %s%% (%s).",
  m_end = "The analyses use %d rows.",
  m_note = "A draft: check it, add how the limits were chosen, and rewrite it in your own words.",
  card_downloads = "Downloads",
  rp_dl_data = "Cleaned data (CSV)",
  rp_dl_log = "Log of decisions (CSV)",
  file_clean = "data_cleaned.csv",
  file_log = "log_of_decisions.csv",
  note_downloads = "The cleaned data contain the rows used now, with all decisions applied and the new variables. Keep the original file: never overwrite it.",
  # plot texts (ASCII)
  p_lower = "lower limit", p_upper = "upper limit",
  p_check_sub = "%d values; %d flagged (orange, with row number)",
  p_many_flags = "More than 20 flagged values: row numbers left out.",
  p_miss_title = "Missing values per variable",
  p_miss_sub = "Number (and percentage) of rows",
  p_pct_missing = "Missing",
  p_missing = "missing", p_present = "present",
  p_map_title = "Each row of the data, sorted by pattern",
  p_map_sub = "Dark: missing value",
  p_map_sub_sel = "Dark: missing value. A regular selection of %d of the %d rows",
  p_rows_n = "Rows (%d)",
  p_observed = "observed", p_filled = "filled in (mean)",
  p_without = "Without filling in", p_with = "Mean filled in",
  p_impute_sub = "%d missing values filled in with the mean (orange)",
  p_count = "Count",
  p_out_sub = "Rule: %s. Flagged: %d (orange, with row number). Dashed: fences of the rule",
  p_density = "Density",
  p_qq_x = "Expected if normal (z)", p_qq_y = "Observed (z)",
  p_hist_title = "Histogram with normal curve", p_qq_title = "Q-Q plot with band of normal samples",
  p_shape_sub = "n = %d. Grey band: where points of normal samples of this size lie (95%% per point). Orange: %d points outside the band",
  p_lineup_title = "Which plot shows your data?",
  p_lineup_sub = "Eight plots show samples from a normal distribution, one shows your data",
  gal_names = c(right = "Skewed right", left = "Skewed left", heavy = "Heavy tails", light = "Light tails",
                two = "Two peaks", outlier = "One outlier"),
  p_gal_title = "Typical shapes (simulated, n = 150): histogram and Q-Q plot",
  p_gal_sub = "Bow = skewness; S = tails; gap in the middle = two peaks; one point far away = outlier",
  p_gal_normal = "Normal data of three sizes: how much wiggle is normal?",
  p_resid_left = "Data and straight line", p_resid_right = "Residuals against predicted values",
  p_predicted = "Predicted value", p_residual = "Residual",
  p_resid_caption = "Orange: smooth curve (lowess). Dotted: thirds of the predicted values",
  p_resid_title = "%s against %s",
  p_n_pairs = "n = %d pairs",
  p_before = "Before", p_after = "After",
  p_tr_title = "%s before and after %s",
  p_sp_title = "%s per group (%s)",
  p_sp_sub = "Box: middle 50% of the values; line: median",
  p_cmp_title = "%s in rows with and without a missing value",
  p_cmp_sub = "Box: middle 50% of the values; line: median",
  p_cmp_cat_title = "Share of missing %s per category of %s",
  p_pct_y_missing = "Percentage missing (%s)",
  p_y_missing = "%s missing", p_y_present = "%s present",
  # example data: names and categories
  exd = list(
    g_names = c("Group", "Variable 1", "Variable 2", "Variable 3"),
    sv_names = c("Respondent", "Department", "Age", "Hours per week", "Q1 Workload", "Q2 Colleagues",
                 "Q3 Manager", "Q4 Development", "Q5 Pay"),
    sv_depts = c("Sales", "Customer service", "Logistics", "IT"),
    sv_hours_text = c("fulltime", "approx. 30"),
    wt_names = c("Channel", "Waiting time (min)", "Satisfaction"),
    wt_channel = c("Phone", "Chat"),
    dp_names = c("Depot", "Delivery time (min)"),
    dp_depots = c("North", "Centre", "South"),
    sh_names = c("Shop", "Advertising (x 1000)", "Revenue (x 1000)", "Visitors per day"),
    st_names = c("Student", "Programme", "Exam 1", "Exam 2", "Attendance (%)"),
    st_prog = c("Business", "Logistics")
  )
)

texts$nl <- list(
  dec = ",",
  window_title = "Data-integriteit verkennen: controleer, schoon op en bekijk je data",
  title = "Data-integriteit",
  tab_data = "Data", tab_check = "Waarden controleren", tab_missing = "Ontbrekend", tab_outliers = "Uitschieters",
  tab_shape = "Vorm", tab_spread = "Gelijke spreiding", tab_transform = "Transformeren", tab_report = "Verslag",
  # start page
  tab_start = "Start",
  start_intro = c("Deze app helpt je om je data te controleren voordat je ze analyseert. Doorloop de stappen in deze volgorde: elke stap bouwt voort op de vorige.",
                  "Elke verandering aan de data is een beslissing met een reden. De beslissingen komen in een logboek; het tabblad Verslag maakt er een concepttekst voor je methodesectie van.",
                  "Vorm en Gelijke spreiding kijken naar twee verschillende dingen: de vorm van één verdeling, en of de variatie in groepen en rond een lijn even groot is. Ze kunnen los van elkaar misgaan; een transformatie kan voor allebei helpen, vooral als de spreiding meegroeit met het niveau."),
  start_click = "Klik op een stap om het tabblad te openen.",
  start_steps = list(
    list(tab = "data", q = "Wat staat er in het bestand?", tech = "Meetniveau per variabele, codes voor ontbrekende waarden, voorbeeld van de data."),
    list(tab = "check", q = "Zijn de waarden mogelijk?", tech = "Plausibele grenzen, codes zoals -99, tekst in een getalkolom, dubbele rijen en ID's."),
    list(tab = "missing", q = "Wat ontbreekt er, en is dat toeval?", tech = "Ontbrekend per variabele, patronen, complete rijen, rijen met en zonder ontbrekende waarde vergeleken."),
    list(tab = "outliers", q = "Welke waarden liggen ver van de rest, en waarom?", tech = "Grenzen van Tukey, z-score en robuuste z-score, een 'wat als'-tabel, beslissingen."),
    list(tab = "shape", q = "Hoe ziet één verdeling eruit?", tech = "Histogram met normale curve, Q-Q-plot met band, line-up, scheefheid en kurtosis."),
    list(tab = "spread", q = "Is de variatie in groepen en rond een lijn even groot?", tech = "Verhouding van de SD's per groep; residuen rond een rechte lijn (en: past een rechte lijn?)."),
    list(tab = "transform", q = "Helpt een transformatie?", tech = "ln, log10, wortel, 1/x, x kwadraat: voor en na."),
    list(tab = "report", q = "Wat heb je gedaan, en waarom?", tech = "Logboek van beslissingen, voor en na, concepttekst voor de methodesectie, opgeschoonde data.")),
  start_principles_head = "Drie principes",
  start_principles = c("Overschrijf nooit het oorspronkelijke bestand. Werk met een kopie en houd een logboek bij van elke verandering.",
                       "Een markering is een vraag, geen oordeel. Zoek de bron op voordat je een waarde verandert, en schrijf de reden op.",
                       "Leg je regels (grenzen, regel voor uitschieters) vast voordat je naar de resultaten kijkt. Verandert een beslissing de conclusie, rapporteer de analyse dan met en zonder die beslissing."),
  glossary_head = "Begrippenlijst",
  glossary = list(
    c("Meetniveau", "Scale (interval of ratio: getallen met gelijke afstanden), ordinaal (geordende categorieën) of nominaal (categorieën zonder volgorde). Het bepaalt welke statistieken en grafieken zinvol zijn."),
    c("Plausibele grenzen", "De laagste en de hoogste waarde die mogelijk is, bijvoorbeeld 1 en 5 op een 5-puntsschaal. Een waarde daarbuiten is waarschijnlijk een fout."),
    c("Code voor ontbrekende waarden", "Een getal zoals -99 of 9 dat 'geen antwoord' betekent. Als je het niet opgeeft, telt het mee als echte waarde."),
    c("Dubbel record", "Een rij die twee keer voorkomt, bijvoorbeeld een formulier dat twee keer is verstuurd."),
    c("Toevallig ontbrekend: MCAR, MAR, MNAR", "MCAR (missing completely at random): of een waarde ontbreekt, hangt nergens mee samen. MAR (missing at random): het hangt samen met andere variabelen die je hebt gemeten. MNAR (missing not at random): het hangt samen met de ontbrekende waarde zelf. Bij MAR en MNAR kunnen de complete rijen een vertekend beeld geven."),
    c("Complete rijen (listwise)", "Alleen de rijen waarin alle variabelen van een analyse aanwezig zijn."),
    c("Pairwise", "Per paar variabelen de rijen waarin beide waarden aanwezig zijn. Verschillende getallen rusten dan op verschillende rijen."),
    c("IKA", "Interkwartielafstand: Q3 − Q1, de breedte van de middelste 50% van de waarden."),
    c("Grenzen van Tukey", "Q1 − 1,5 × IKA en Q3 + 1,5 × IKA (ver weg: 3 × IKA). Een boxplot laat de waarden daarbuiten apart zien."),
    c("z-score", "Hoeveel standaarddeviaties een waarde van het gemiddelde ligt: (x − gemiddelde) / SD."),
    c("Robuuste z-score", "Hetzelfde met de mediaan en 1,4826 × MAD (mediaan van de absolute afwijkingen). Wordt nauwelijks beïnvloed door extreme waarden."),
    c("Maskering", "Extreme waarden maken de SD groter, waardoor hun eigen z-scores kleiner worden en ze niet worden gemarkeerd."),
    c("Winsoriseren", "Een extreme waarde vervangen door de meest extreme waarde die niet is gemarkeerd."),
    c("Q-Q-plot", "Elke waarde tegen de waarde die je bij een normale verdeling verwacht. Normale data liggen dicht bij de diagonaal."),
    c("Scheefheid", "Asymmetrie. Positief: een lange staart naar rechts; negatief: een lange staart naar links."),
    c("Kurtosis", "Het gewicht van de staarten vergeleken met een normale verdeling (0). Positief: meer extreme waarden."),
    c("Normale verdeling", "Een symmetrische, klokvormige verdeling, helemaal bepaald door gemiddelde en SD. Ongeveer 68%, 95% en 99,7% van de waarden ligt binnen 1, 2 en 3 SD van het gemiddelde. Een referentie, geen eis."),
    c("Residu", "Waargenomen waarde min de waarde die de lijn voorspelt."),
    c("Homoscedasticiteit", "Gelijke spreiding: de spreiding rond de lijn, of binnen de groepen, is overal even groot."),
    c("Transformatie", "Een functie zoals ln of de wortel op alle waarden toepassen, om de vorm van de verdeling te veranderen."),
    c("Meetkundig gemiddelde", "Het gemiddelde van ln(x), teruggerekend: exp(gemiddelde van ln x). Minder gevoelig voor een lange staart naar rechts.")),
  # sidebar
  h_data = "Data",
  source = "Bron van de data",
  src_upload = "Een CSV-bestand uploaden",
  src_example = "Voorbeelddata",
  example = "Voorbeeld",
  ex_title = c(groups = "Drie metingen in twee groepen", survey = "Medewerkersenquête met fouten",
               waiting = "Wachttijden klantenservice", depots = "Levertijden van drie depots",
               shops = "Reclame en omzet van 80 winkels", students = "Tentamenresultaten met ontbrekende waarden"),
  ex_info = c(groups = "50 metingen in twee groepen. Les: een invoerfout die op een uitschieter lijkt; een symmetrische en een scheve variabele.",
              survey = "164 formulieren van een medewerkersenquête met vijf items (1 tot 5). In de data zitten fouten van verschillende soorten. Antwoord 9 betekent 'geen antwoord'. Les: eerst controleren, dan rekenen.",
              waiting = "400 contacten via telefoon of chat. Les: een lange staart naar rechts is geen fout; veel 'uitschieters' zijn echte waarden; een log-transformatie.",
              depots = "Levertijden van 60 pakketten per depot. Les: is de spreiding gelijk in de groepen?",
              shops = "80 winkels. Les: residuen die uitwaaieren (trechter) of buigen (kromme).",
              students = "150 studenten, twee tentamens. Bij een deel van de studenten ontbreekt tentamen 2. Les: ontbreekt een waarde toevallig? Wat doet invullen met het gemiddelde?"),
  ex_slug = c(groups = "drie_metingen", survey = "medewerkersenquete", waiting = "wachttijden",
              depots = "levertijden", shops = "winkels", students = "tentamenresultaten"),
  note_example = "Gesimuleerde data: geen echte personen.",
  download_example = "Dit voorbeeld downloaden (CSV)",
  file_example = "voorbeeld_%s.csv",
  file = "CSV-bestand (.csv of .txt)",
  browse = "Bladeren...",
  note_upload = c("Eerste rij: namen van de variabelen. Scheidingsteken: komma, puntkomma of tab.",
                  "Privacy: upload geen namen, e-mailadressen of nummers die naar een persoon leiden. Gebruik voor de controle op dubbele records een pseudoniem respondentnummer."),
  missing_code = "Code voor ontbrekende waarden (optioneel)",
  note_missing = "Bijvoorbeeld -99 of 9; meerdere codes met een puntkomma: -99; 999. Waarden met deze code worden in alle tabbladen ontbrekend.",
  msg_no_data = "Upload een bestand of kies voorbeelddata.",
  err_read = "Het bestand kon niet worden gelezen. Is het een CSV-bestand met de namen van de variabelen in de eerste rij?",
  err_empty = "Het bestand bevat geen data.",
  status = "%d rijen, %d variabelen",
  status_removed = "%d rijen verwijderd (zie Verslag)",
  h_settings = "Instellingen",
  decimals = "Decimalen",
  qmethod = "Kwartielen",
  q_type7 = "Interpolatie (gangbaar in statistiekprogramma's)",
  q_halves = "Mediaan van elke helft",
  apply_log = "Data na mijn beslissingen gebruiken",
  note_apply = "Zet uit om de data te zien zoals ingelezen. De beslissingen blijven in het logboek.",
  lev = c(scale = "Scale (interval of ratio)", ordinal = "Ordinaal (geordende categorieën)", nominal = "Nominaal (categorieën)",
          identifier = "Identificatie (niet geanalyseerd)"),
  none = "(geen)",
  var = "Variabele",
  split = "Opsplitsen naar",
  group = "Groepen",
  card_options = "Opties",
  # data tab
  card_vars = "Variabelen en meetniveaus",
  card_preview = "Voorbeeld van de data die nu worden gebruikt",
  col_var = "Variabele", col_level = "Meetniveau", col_distinct = "Verschillende waarden",
  col_missing = "Ontbrekend", col_first = "Eerste waarden", col_row = "Rij",
  new_var = "nieuw",
  notes_levels = c("De app raadt het meetniveau. Controleer het: codes zoals 1 tot 5 kunnen ordinaal zijn, getallen met veel verschillende waarden zijn scale (interval of ratio).",
                   "Identificatie: een respondentnummer of een andere code per rij. Die wordt niet geanalyseerd, maar je kunt er dubbele records mee vinden (tabblad Waarden controleren)."),
  preview_note = "Eerste %d van %d rijen. De eerste kolom is het rijnummer in het bestand; rijnummers blijven gelijk als er rijen worden verwijderd.",
  msg_no_numeric = "Er is geen numerieke variabele.",
  msg_no_vars = "Er zijn geen variabelen om te analyseren.",
  msg_too_few = "Te weinig waarden (minstens 3, niet allemaal gelijk).",
  msg_no_values = "Deze variabele heeft geen waarden.",
  msg_no_groups = "Kies een variabele met groepen (nominaal of ordinaal, 2 tot 8 categorieën).",
  # check values
  card_ck_summary = "Overzicht van de controles",
  ck_i_mixed = "Tekst in een getalkolom: %d variabele(n)",
  ck_i_codes = "Mogelijke codes voor ontbrekende waarden (zoals -99): %d",
  ck_i_nolim = "Plausibele grenzen: nog niet ingesteld (zie hieronder)",
  ck_i_limits = "Waarden buiten de plausibele grenzen: %d (grenzen ingesteld voor %d variabelen)",
  ck_i_dups = "Rijen die een exacte kopie zijn van een eerdere rij: %d",
  ck_i_noid = "Dubbele ID's: kies een ID-variabele (hieronder)",
  ck_i_ids = "ID's die vaker voorkomen: %d, waarvan %d met verschillende antwoorden (ID-variabele: %s)",
  ck_i_const = "Variabelen met maar één waarde: %d",
  ck_i_empty = "Rijen zonder enige waarde: %d",
  ck_code_detail = "%s: %s (%d keer)",
  ck_summary_note = "Een markering is een vraag, geen oordeel: zoek de oorspronkelijke gegevens op (formulier, bestand, meting) voordat je iets verandert.",
  card_limits = "Plausibele grenzen",
  note_limits = "Vul de laagste en hoogste waarde in die mogelijk is, bijvoorbeeld 1 en 5 bij een 5-puntsschaal, of 16 en 70 voor de leeftijd van medewerkers. Laat een veld leeg voor geen grens. Decimale punt of komma.",
  col_min = "Laagste", col_max = "Hoogste", col_lower = "Ondergrens", col_upper = "Bovengrens",
  card_dups = "Dubbele records",
  ck_id = "ID-variabele",
  note_id = "Alleen een pseudoniem nummer (bijvoorbeeld R001), nooit een naam of e-mailadres.",
  ck_copies = "Exacte kopieën:",
  ck_copy_line = "Rij %d is een kopie van rij %d",
  ck_ids_diff = "Zelfde %s, verschillende antwoorden:",
  ck_id_line = "%s: rijen %s",
  ck_no_dups = "Geen dubbele rijen of ID's gevonden.",
  ck_dup_note = "Exacte kopieën zijn geselecteerd: de eerste rij blijft staan. Bij hetzelfde ID met verschillende antwoorden: zoek eerst uit welk formulier klopt voordat je er een verwijdert.",
  ck_dup_rows = "Te verwijderen rijen",
  ck_dup_btn = "Geselecteerde rijen verwijderen",
  card_mixed = "Tekst in een getalkolom",
  ck_mixed_note = "Zo'n kolom wordt als tekst gelezen en kan dus niet als getallen worden geanalyseerd. Zet hem om: de waarden die geen getal zijn worden ontbrekend. Nog beter: zoek de juiste waarde op en verbeter die in je bestand.",
  ck_mix_var = "Variabele",
  ck_mix_btn = "Omzetten naar getallen",
  row_value = "rij %s: %s",
  card_flags = "Gemarkeerde waarden",
  ck_no_flags = "Geen waarden gemarkeerd.",
  col_value = "Waarde", col_problem = "Controle", col_id = "ID",
  ck_more = "De eerste rijen worden getoond; in totaal %d.",
  ck_download = "De lijst downloaden (CSV)",
  file_flags = "gemarkeerde_waarden.csv",
  prob_mixed = "Tekst in een getalkolom",
  prob_code = "Mogelijke code voor ontbrekend",
  prob_limit = "Buiten de grenzen (%s tot %s)",
  prob_dup_row = "Kopie van rij %d",
  prob_dup_id = "Zelfde ID in rijen %s",
  prob_empty = "Rij zonder enige waarde",
  card_ck_one = "Eén variabele bekijken en beslissen",
  ck_var = "Variabele",
  ck_plot_note = "%d gemarkeerde waarde(n) van deze variabele zijn oranje, met hun rijnummer.",
  ck_plot_none = "Geen gemarkeerde waarden in deze variabele.",
  # decisions
  dec_head = "Beslissing",
  dec_rows = "Rijen",
  dec_rows_ph = "Kies een of meer rijen",
  dec_action = "Wat doe je?",
  action_ch = c(correct = "Waarde verbeteren", exclude = "Ontbrekend maken", winsor = "Winsoriseren",
                keep = "Behouden (en opschrijven waarom)"),
  dec_value = "Juiste waarde",
  dec_reason = "Reden (verplicht)",
  dec_add = "Toevoegen aan het logboek",
  dec_added = "Toegevoegd aan het logboek als beslissing %d. Zie het tabblad Verslag.",
  dec_not_applied = "Let op: de schakelaar 'Data na mijn beslissingen gebruiken' staat uit.",
  dec_err_rows = "Kies minstens één rij.",
  dec_err_reason = "Schrijf een reden (minstens 3 tekens).",
  dec_err_one = "Verbeter één waarde tegelijk: kies één rij.",
  dec_err_value = "Typ de juiste waarde als getal.",
  # missing values
  card_mi_vars = "Ontbrekend per variabele",
  card_mi_map = "Kaart van ontbrekende waarden",
  card_mi_cc = "Wat blijft er over als variabelen samen worden geanalyseerd?",
  card_mi_rel = "Hangt het ontbreken samen met een andere variabele?",
  mi_y = "Variabele met ontbrekende waarden",
  mi_x = "Vergelijken op",
  note_mi_rel = "De rijen waarin de eerste variabele ontbreekt, worden vergeleken met de andere rijen.",
  card_mi_imp = "Invullen met het gemiddelde: een demonstratie van waarom je het niet moet doen",
  mi_explain_head = "Toevallig ontbrekend of niet? Drie soorten ontbrekende waarden",
  mi_total = "%d van %d waarden (%s%%) ontbreken; %d van %d rijen (%s%%) hebben minstens één ontbrekende waarde.",
  mi_codes_used = "Codes die als ontbrekend gelden: %s.",
  mi_complete = "niets (complete rijen)",
  col_rows = "Rijen", col_pct = "%", col_missing_in = "Ontbreekt in",
  mi_patterns_head = "Patronen (%d in totaal)",
  mi_more_patterns = "Nog %d patronen met minder rijen.",
  mi_cc_line = "Rijen zonder enige ontbrekende waarde: %d van %d (%s%%), over %d variabelen.",
  mi_pairs_head = "Rijen waarin beide waarden aanwezig zijn, per paar numerieke variabelen (pairwise):",
  mi_cc_notes = c("De meeste analyses gebruiken alleen de rijen waarin al hun variabelen aanwezig zijn (listwise). Met veel variabelen blijft er soms weinig over.",
                  "Andere analyses gebruiken per paar variabelen de rijen waarin beide waarden aanwezig zijn (pairwise), bijvoorbeeld een tabel met correlaties. Elk getal rust dan op andere rijen. Rapporteer n per analyse."),
  mi_nothing = "Deze data hebben geen ontbrekende waarden: er valt niets te vergelijken.",
  mi_same = "Kies twee verschillende variabelen.",
  mi_none = "%s heeft geen ontbrekende waarden. Kies een andere variabele.",
  mi_all = "%s heeft geen waarden.",
  mi_cmp_cat_note = "Als het aandeel ontbrekende waarden duidelijk verschilt tussen de categorieën, ontbreken de waarden waarschijnlijk niet toevallig.",
  mi_diff_line = "Verschil in %s: %s SD (gemiddelde van de rijen met een ontbrekende waarde min het gemiddelde van de andere rijen, in SD's van de andere rijen).",
  mi_small_group = "Minder dan 20 rijen met een ontbrekende waarde: een verschil kan makkelijk door toeval ontstaan.",
  mi_cmp_note = "Als de twee groepen verschillen, ontbreken de waarden waarschijnlijk niet toevallig. Een analyse van alleen de complete rijen kan dan een vertekend beeld geven.",
  mi_imp_num = "Invullen met het gemiddelde vraagt om een numerieke variabele met ontbrekende waarden.",
  st_n = "n", st_mean = "Gemiddelde", st_median = "Mediaan", st_sd = "SD", st_var = "Variantie", st_iqr = "IKA",
  st_madr = "MAD robuust", st_skew = "Scheefheid", st_kurt = "Kurtosis",
  st_r_with = "r met %s",
  mi_imp_notes = c("Het gemiddelde blijft gelijk, maar de SD wordt kleiner: alle ingevulde waarden liggen precies in het midden.",
                   "Samenhang met andere variabelen wordt zwakker (r dichter bij 0), en n lijkt groter dan de informatie die je echt hebt.",
                   "Beter: rapporteer hoeveel waarden ontbreken, vergelijk de rijen met en zonder ontbrekende waarde (hierboven), en gebruik zo nodig een methode zoals meervoudige imputatie (buiten deze cursus)."),
  mi_explain = c("1. Volledig toevallig (MCAR, missing completely at random): of een waarde ontbreekt, hangt nergens mee samen. Voorbeeld: een formulier is kwijtgeraakt. De complete rijen zijn dan een willekeurig deel van alle rijen: je verliest precisie, maar het beeld wordt niet vertekend.",
                 "2. Samenhangend met iets wat je hebt gemeten (MAR, missing at random): bijvoorbeeld: bij studenten met een lager cijfer voor tentamen 1 ontbreekt tentamen 2 vaker, en dat cijfer ken je. Vergelijk de rijen met en zonder ontbrekende waarde (hierboven) om zo'n samenhang te zien.",
                 "3. Samenhangend met de ontbrekende waarde zelf (MNAR, missing not at random): bijvoorbeeld: de vraag over salaris ontbreekt vaker bij medewerkers die ontevreden zijn over hun salaris. Dit kun je niet zien in de data. Denk na over de redenen en wees voorzichtig met conclusies.",
                 "Je kunt nooit met de data bewijzen dat waarden volledig toevallig ontbreken. Een vergelijking kan wel laten zien dat ze dat niet doen."),
  # outliers
  card_ol_plot = "Waarden en de regel",
  card_ol_table = "Waarden die door minstens één regel worden gemarkeerd",
  card_whatif = "Wat als? Statistieken met en zonder de gemarkeerde waarden",
  ol_explain_head = "Hoe werken de regels?",
  ol_handle_head = "Wat doe je met een uitschieter?",
  ol_rule = "Regel",
  rule_ch = c(tukey = "Boxplotregel: 1,5 × IKA (Tukey)", tukey3 = "Ver weg: 3 × IKA (Tukey)",
              z = "z-score: |z| > 3", robust = "Robuuste z-score: |z| > 3,5"),
  rule_short = c(tukey = "Tukey 1,5 x IKA", tukey3 = "Tukey 3 x IKA", z = "|z| > 3", robust = "robuuste |z| > 3,5"),
  rule_note = c(tukey = "Buiten Q1 - 1,5 × IKA of Q3 + 1,5 × IKA: de punten die een boxplot apart laat zien.",
                tukey3 = "Buiten Q1 - 3 × IKA of Q3 + 3 × IKA: alleen de waarden die ver weg liggen.",
                z = "Meer dan 3 SD's van het gemiddelde. Gemiddelde en SD worden zelf door extreme waarden meegetrokken. In een normale verdeling ligt ongeveer 0,3% van de waarden voorbij 3 SD: bij 1000 waarden zo'n 3, dus een paar markeringen zijn te verwachten, ook zonder fouten.",
                robust = "Meer dan 3,5 robuuste SD's (1,4826 × MAD) van de mediaan. Wordt nauwelijks meegetrokken door extreme waarden."),
  p_all = "Alle",
  ol_masking = "De robuuste z-score markeert %d waarde(n) die de z-score niet markeert. Extreme waarden maken de SD groter, waardoor ze zichzelf verbergen (maskering).",
  ol_skewed = "Veel gemarkeerde waarden in een scheve verdeling: dit kunnen echte waarden in de lange staart zijn in plaats van fouten. Zoek de bron op voordat je iets verandert, en kijk bij de tabbladen Vorm en Transformeren.",
  p_missing_left = "Ontbrekende waarden weggelaten: %d",
  ol_none = "Geen enkele waarde wordt door een van de regels gemarkeerd.",
  col_rz = "robuuste z",
  ol_col_tukey = "Tukey: IKA's buiten de box (grens 1,5 / 3)", ol_col_z = "z (grens 3)", ol_col_rz = "robuuste z (grens 3,5)",
  ol_table_note = "Oranje: voorbij de grens van die regel (Tukey: oranje vanaf 1,5 IKA's, vet vanaf 3 IKA's, ver weg). Gearceerd: de regel die je hebt gekozen; de tabel is daarop gesorteerd. Tukey: de afstand tot de box (Q1 of Q3) in IKA's; – = binnen de box. Bij opsplitsen worden de regels per groep berekend.",
  wi_now = "Zoals nu", wi_excl = "Gemarkeerde ontbrekend", wi_win = "Gemarkeerde gewinsoriseerd", wi_read = "Zoals ingelezen (vóór beslissingen)",
  wi_rows = c(n = "n", mean = "Gemiddelde", sd = "SD", median = "Mediaan", iqr = "IKA", min = "Laagste", max = "Hoogste",
              skew = "Scheefheid"),
  wi_note = "%d waarde(n) gemarkeerd met de regel %s. De kolommen laten zien wat er met alle gemarkeerde waarden zou gebeuren; de data veranderen pas als je een beslissing toevoegt.",
  wi_split_note = "Bij opsplitsen wordt de regel binnen elke groep toegepast; de statistieken gelden voor alle groepen samen.",
  ex_ol_intro = "Uitgewerkt voor de meest extreme waarde: rij %s, waarde %s%s.",
  ex_tukey = "Kwartielen Q1 en Q3, interkwartielafstand IKA = Q3 - Q1. Waarden buiten de grenzen worden gemarkeerd.",
  ex_tukey_f = "Q1 = %s, Q3 = %s, IKA = %s; grenzen 1,5 × IKA: %s en %s; grenzen 3 × IKA: %s en %s",
  ex_z = "Hoeveel standaarddeviaties ligt de waarde van het gemiddelde af?",
  ex_z_f = "z = (x − gemiddelde) / SD = (%s − %s) / %s = %s",
  ex_rz = "Hetzelfde idee met de mediaan en de MAD (mediaan van de absolute afwijkingen van de mediaan). Door de factor 1,4826 is 1,4826 × MAD gelijk aan de SD bij normale data.",
  ex_rz_f = "robuuste z = (x − mediaan) / (1,4826 × MAD) = (%s − %s) / (1,4826 × %s) = %s",
  ex_masking = "Maskering: een extreme waarde maakt de SD groter, waardoor zijn eigen z-score kleiner wordt. Bij n waarden kan |z| nooit groter zijn dan (n − 1)/√n: bij n = 10 is dat hoogstens 2,85, dus met 10 waarden markeert de z-regel nooit iets. De mediaan en de MAD veranderen nauwelijks door één extreme waarde.",
  ol_handle = c("Zoek eerst de oorzaak. Een regel laat alleen zien dat een waarde ongewoon is, niet dat ze fout is.",
                "Fout (typen, meten, eenheid, code voor ontbrekend)? Zoek de juiste waarde op en verbeter die. Lukt dat niet, maak de waarde dan ontbrekend.",
                "Echte maar extreme waarde? Behoud haar. In een scheve verdeling (inkomens, wachttijden) zijn extreme waarden te verwachten. Overweeg een transformatie of een methode die niet gevoelig is voor extreme waarden (mediaan, IKA).",
                "Waarde uit een andere populatie (bijvoorbeeld een leidinggevende in een enquête onder studenten)? Dan hoort ze niet bij de vraag; verwijder haar en meld dat.",
                "Winsoriseren vervangt een gemarkeerde waarde door de meest extreme waarde binnen de grenzen. De rij blijft, maar de data veranderen: rapporteer het altijd. (Een andere vorm gebruikt percentielen, bijvoorbeeld het 5e en 95e.)",
                "Waarden weghalen omdat het resultaat er dan beter uitziet, mag niet. Leg regels vast voordat je de resultaten bekijkt, schrijf elke beslissing met een reden op, en rapporteer de analyse met en zonder de waarden als ze de conclusie veranderen."),
  # shape
  note_shape = "Is de verdeling symmetrisch, lijken de staarten op die van een normale verdeling? Kijk eerst naar de grafieken, dan naar de getallen.",
  card_sh_plot = "Histogram en Q-Q-plot",
  sh_normal_head = "Wat is een normale verdeling?",
  sh_normal = c("Een normale verdeling is een symmetrische, klokvormige verdeling. Gemiddelde, mediaan en modus zijn gelijk, en de vorm wordt helemaal bepaald door het gemiddelde en de standaardafwijking.",
                "Ongeveer 68% van de waarden ligt binnen 1 SD van het gemiddelde, ongeveer 95% binnen 2 SD en 99,7% binnen 3 SD (de 68-95-99,7-regel). De tabel onder de grafiek vergelijkt je data met deze percentages.",
                "Het is een model, geen eis aan je data. Veel echte variabelen zijn niet normaal verdeeld: bedragen en wachttijden zijn vaak rechtsscheef, scores dicht bij een maximum vaak linksscheef, en een Likert-item heeft maar een paar waarden.",
                "De normale verdeling is een referentie: hoe wijkt mijn verdeling ervan af? Symmetrisch of scheef, zwaardere of lichtere staarten, één top of twee?",
                "Dat helpt bij het kiezen van de getallen: dicht bij normaal beschrijven het gemiddelde en de SD de data goed; duidelijk scheef of met uitschieters beschrijven de mediaan en de IKA ze vaak beter.",
                "De stippellijn en de Q-Q-plot vergelijken je data met een normale verdeling met hetzelfde gemiddelde en dezelfde SD. Wanneer normaliteit ertoe doet voor een analyse, en wanneer niet, staat bij \u201cWat betekent 'normaal verdeeld' als aanname?\u201d"),
  norm_head = "Vergeleken met een normale verdeling",
  norm_rows = c("Binnen gemiddelde \u00b1 1 SD (|z| \u2264 1)", "Binnen gemiddelde \u00b1 2 SD (|z| \u2264 2)",
                "Binnen gemiddelde \u00b1 3 SD (|z| \u2264 3)", "Onder gemiddelde \u2212 2 SD (z < \u22122)",
                "Boven gemiddelde + 2 SD (z > 2)"),
  norm_expected = "Normale verdeling",
  norm_observed = "Deze data",
  norm_notes = c("z = (x \u2212 gemiddelde) / SD: hoeveel standaardafwijkingen een waarde van het gemiddelde ligt.",
                 "Dicht bij de percentages van de normale verdeling: de SD is op de gewone manier te lezen, ongeveer twee derde van de waarden ligt binnen 1 SD van het gemiddelde.",
                 "Duidelijk meer dan 68% binnen 1 SD, samen met waarden voorbij 3 SD: zwaardere staarten; een paar extreme waarden maken de SD groot, waardoor de meeste waarden in SD-eenheden dicht bij het gemiddelde liggen. Minder voorbij 2 SD dan verwacht: lichtere staarten, of een variabele met weinig verschillende waarden.",
                 "Ongelijke staarten (onder tegenover boven): een scheve verdeling. Veel waarden boven gemiddelde + 2 SD en geen eronder: rechtsscheef.",
                 "Bij een kleine n variëren deze percentages sterk door toeval. Kijk ook naar de vorm in de grafiek."),
  p_norm_caption = "Stippellijn: normale verdeling met hetzelfde gemiddelde en dezelfde SD",
  sh_read_head = "Hoe lees je een Q-Q-plot? (galerij)",
  sh_why_head = "Waarom hier geen normaliteitstoets?",
  sh_assume_head = "Wat betekent 'normaal verdeeld' als aanname?",
  card_lineup = "Line-up: vind je je eigen data?",
  note_lineup = "Jouw Q-Q-plot staat verstopt tussen acht Q-Q-plots van steekproeven uit een normale verdeling van dezelfde grootte. Vind je je data niet, dan wijken ze weinig af van normale data van deze grootte. (Alle waarden van de variabele, zonder opsplitsen.)",
  sh_new = "Nieuwe line-up",
  sh_guess = "Welke plot laat jouw data zien?",
  sh_show = "Het antwoord tonen",
  lu_choose = "Kies eerst een nummer.",
  lu_right = "Goed: jouw data staan in plot %d. Ze wijken zichtbaar af van normale steekproeven van deze grootte.",
  lu_wrong = "Jouw data staan in plot %d.",
  lu_wrong_note = "Moeilijk te vinden? Dan verschilt de vorm van je data niet veel van wat normale steekproeven van deze grootte laten zien.",
  col_outside_band = "Buiten band",
  col_words = "In woorden (vuistregel)",
  sw_sym = "ongeveer symmetrisch", sw_right = "rechtsscheef (lange staart naar rechts)",
  sw_left = "linksscheef (lange staart naar links)", sw_mod = "matig", sw_strong = "sterk",
  kw_heavy = "zwaardere staarten dan normaal", kw_light = "lichtere staarten dan normaal", kw_normal = "staarten ongeveer als normaal",
  sh_notes = c("Scheefheid en kurtosis zoals in de meeste statistiekprogramma's (kurtosis: 0 bij een normale verdeling). Vuistregels: |scheefheid| < 0,5 ongeveer symmetrisch, 0,5 tot 1 matig scheef, boven 1 sterk scheef; kurtosis boven 1 zwaardere staarten, onder -1 lichtere staarten.",
               "Buiten band: punten buiten de grijze band in de Q-Q-plot. Ook bij normale data ligt een enkel punt erbuiten (ongeveer 1 op 20). Een patroon zegt meer dan het aantal: een boog, een S, of punten ver weg aan de uiteinden."),
  sh_read = c("Elk punt is één waarde. Horizontaal: waar de waarde zou liggen als de data normaal waren (in SD's). Verticaal: waar ze echt ligt (z-score). Normale data liggen dicht bij de diagonaal.",
              "De grijze band laat zien hoeveel de punten van normale steekproeven van deze grootte rond de lijn wiebelen. Hoe kleiner n, hoe breder de band.",
              "Een boog (beide uiteinden aan dezelfde kant van de lijn) wijst op scheefheid: uiteinden boven de lijn = rechtsscheef, uiteinden eronder = linksscheef.",
              "Een S (de uiteinden aan tegenovergestelde kanten) wijst op de staarten: laag uiteinde onder en hoog uiteinde boven de lijn = zwaardere staarten (meer extreme waarden) dan normaal; andersom = lichtere staarten.",
              "Trapjes: afgeronde waarden of een antwoordschaal met weinig waarden (bijvoorbeeld 1 tot 5). Eén punt ver weg: een mogelijke uitschieter.",
              "Deze twee patronen worden vaak verwisseld. De galerij hieronder laat elk patroon zien met zijn histogram."),
  sh_why = c("Toetsen zoals Shapiro-Wilk, en z-scores van scheefheid en kurtosis, beantwoorden de vraag of de populatie precies normaal is. Dat is nooit precies waar, en het is niet de vraag.",
             "Bij een grote n 'vindt' zo'n toets bijna altijd een afwijking, ook als die er niet toe doet. Bij een kleine n vindt hij er bijna nooit een, ook als die er wel toe doet. De uitkomst zegt meer over n dan over je data.",
             "De bruikbare vraag is: hoe groot is de afwijking, en doet die ertoe voor de analyse die je wilt doen? Daarvoor kijk je naar de grafieken (met de band voor jouw n) en naar de grootte van scheefheid en kurtosis.",
             "Daarom toont deze app geen p-waarden. Je docent of je statistiekprogramma vraagt er later misschien om; je weet dan wat ze wel en niet zeggen."),
  sh_assume = c("Bij een t-toets, ANOVA of regressie is de aanname niet dat elke variabele normaal verdeeld is. Ze gaat over de residuen (regressie, ANOVA) of over de waarden binnen elke groep (t-toets). Kijk naar de vorm per groep (Opsplitsen naar) of naar de residuen (tabblad Gelijke spreiding).",
                "De centrale limietstelling gaat over de verdeling van het steekproefgemiddelde: bij een grotere steekproef is het gemiddelde van herhaalde steekproeven beter normaal verdeeld. De data zelf worden niet normaler bij een grotere n: een scheve variabele blijft scheef.",
                "De vuistregel 'n > 30 is genoeg' is geen wet. Bij sterk scheve data of extreme waarden heb je meer nodig, en is het gemiddelde misschien helemaal niet de goede samenvatting.",
                "Wat als de vorm ver van normaal is? Rapporteer de mediaan en de IKA, overweeg een transformatie (tabblad Transformeren), of gebruik een methode die geen normaliteit aanneemt."),
  # spread
  card_sp_groups = "Spreiding per groep",
  note_sp_groups = "Hebben de groepen ongeveer dezelfde spreiding? Dat doet ertoe bij het vergelijken van gemiddelden (t-toets, ANOVA).",
  card_sp_line = "Spreiding rond een rechte lijn (residuen)",
  note_sp_line = "Is de spreiding rond de lijn overal gelijk (homoscedasticiteit), en past een rechte lijn (lineariteit)?",
  sp_x = "x (voorspeller)", sp_y = "y (uitkomst)",
  sp_same = "Kies twee verschillende variabelen.",
  sp_ratio = "Grootste SD / kleinste SD = %s (%s en %s).",
  sp_ratio_big = "De spreiding verschilt duidelijk (verhouding 2 of meer, een vuistregel). Vergelijk gemiddelden met een methode die geen gelijke spreiding aanneemt (bijvoorbeeld de t-toets van Welch), en beschrijf het verschil in spreiding zelf: het kan een bevinding zijn.",
  sp_ratio_small = "De spreiding is ongeveer gelijk (verhouding onder 2, een vuistregel). Bij kleine groepen variëren de SD's sterk door toeval.",
  sp_notes = c("Vuistregel: een verhouding van de grootste tot de kleinste SD onder 2 (varianties: onder 4) is meestal geen probleem, zeker bij groepen van ongeveer gelijke grootte.",
               "De toets van Levene wordt vaak gebruikt met de redenering 'niet significant, dus de varianties zijn gelijk'. Dat is een denkfout: geen verschil vinden is geen bewijs dat er geen verschil is (absence of evidence is not evidence of absence)."),
  sp_eq = "Rechte lijn (kleinste kwadraten): %s",
  sp_thirds = c("Lage voorspelde waarden", "Midden", "Hoge voorspelde waarden"),
  col_pred_range = "Voorspelde waarden", col_resid_sd = "SD van de residuen",
  sp_resid_ratio = "Grootste / kleinste SD van de residuen over de drie derden: %s.",
  sp_resid_big = "De spreiding rond de lijn verandert duidelijk (verhouding 2 of meer, een vuistregel): een trechter. Standaardfouten en betrouwbaarheidsintervallen van de regressie zijn dan niet betrouwbaar. Groeit de spreiding mee met het niveau, dan kan een log-transformatie van y helpen.",
  sp_resid_small = "De spreiding rond de lijn is overal ongeveer gelijk (verhouding onder 2, een vuistregel).",
  sp_resid_notes = c("Lees de rechtergrafiek: een band van punten zonder patroon rond 0 is goed. Een trechter (spreiding wordt groter of kleiner) = ongelijke spreiding. Een kromme (de oranje lijn buigt) = het verband is niet recht.",
                     "Zet de residuen uit tegen de voorspelde waarden, niet tegen de waargenomen y: residuen lopen altijd op met y, ook als het model goed is."),
  # transform
  tr_fun = "Transformatie",
  fun_ch = c(ln = "ln(x): natuurlijke logaritme", log10 = "log10(x)", sqrt = "Wortel", inv = "1/x",
             sq = "x kwadraat"),
  fun_note = c(ln = "Voor een lange staart naar rechts (inkomens, wachttijden, bedragen). Verschillen worden verhoudingen: een verschil van 0,1 in ln is ongeveer 10%; dat geldt alleen bij kleine verschillen (0,5 is ongeveer 65%).",
               log10 = "Dezelfde vorm als ln, andere eenheden: 1 stap = een factor 10.",
               sqrt = "Een mildere transformatie voor een staart naar rechts, bijvoorbeeld bij aantallen.",
               inv = "Een sterke transformatie. De volgorde draait om: grote waarden worden klein.",
               sq = "Voor een lange staart naar links (bijvoorbeeld scores dicht bij het maximum)."),
  tr_shift = "De variabele heeft waarden van 0 of lager, daarom wordt eerst %s opgeteld: %s. Verschillen op de log-schaal gaan dan over verhoudingen van x plus die constante, niet van x zelf.",
  tr_add_head = "Toevoegen als nieuwe variabele",
  tr_add = "Toevoegen aan de data",
  tr_err_new = "Kies een oorspronkelijke variabele (niet een die door een transformatie is gemaakt).",
  card_tr_plot = "Voor en na",
  tr_geo = "Gemiddelde teruggerekend naar de oorspronkelijke eenheden (meetkundig gemiddelde): %s. Vergelijk: gemiddelde %s, mediaan %s. Resultaten op de log-schaal gaan over het meetkundig gemiddelde, niet over het gewone gemiddelde.",
  tr_geo_shift = "Gemiddelde teruggerekend naar de oorspronkelijke eenheden, met de constante er weer af: %s. Omdat eerst de constante is opgeteld, is dit niet precies het meetkundig gemiddelde van x. Vergelijk: gemiddelde %s, mediaan %s.",
  tr_notes = c("Een transformatie verandert de vraag: een analyse van ln(x) gaat over verhoudingen, niet over verschillen in de oorspronkelijke eenheden. Leg dat uit als je rapporteert.",
               "Uitschieters worden door een log of wortel naar binnen getrokken. Dat is geen reden om te transformeren: transformeer vanwege de vorm van de hele verdeling of omdat de spreiding meegroeit met het niveau.",
               "De nieuwe variabele verschijnt in alle tabbladen en in de opgeschoonde data (tabblad Verslag)."),
  # report
  card_log = "Logboek van beslissingen",
  rp_empty = "Nog geen beslissingen. Beslissingen neem je in de tabbladen Waarden controleren, Uitschieters en Transformeren.",
  rp_undo = "Laatste beslissing verwijderen",
  rp_clear = "Alle beslissingen verwijderen",
  rp_drop = "Rij(en) verwijderen", rp_convert = "Tekst omzetten naar getallen", rp_transform = "Nieuwe variabele %s = %s",
  origin = c(ck = "Waarden controleren", ol = "Uitschieters", dup = "Dubbele records", mix = "Tekst in getalkolom", tr = "Transformeren"),
  col_tab = "Tabblad", col_rows_log = "Rij(en)", col_action = "Beslissing", col_change = "Oud → nieuw", col_reason = "Reden",
  rp_not_applied = "De schakelaar 'Data na mijn beslissingen gebruiken' staat uit: de beslissingen worden niet toegepast.",
  card_before_after = "Voor en na",
  rp_rows = "Rijen in het bestand: %d; rijen die nu worden gebruikt: %d.",
  rp_values = "Waarden veranderd of ontbrekend gemaakt: %d.",
  rp_new_vars = "Nieuwe variabelen: %s.",
  rp_no_change = "Geen waarden veranderd.",
  rp_before = "voor", rp_after = "na",
  rp_compare_note = "Voor: de data zoals ingelezen (met de codes voor ontbrekende waarden). Na: met alle beslissingen.",
  card_methods = "Concepttekst voor de methodesectie",
  m_intro = "De data (%d rijen, %d variabelen) zijn vóór de analyse gecontroleerd op fouten, ontbrekende waarden en uitschieters.",
  m_codes = "De codes %s zijn als ontbrekende waarden behandeld.",
  m_drop = "%d rij(en) zijn verwijderd (rijen %s); reden: %s.",
  m_convert = "In %s zijn %d waarde(n) die geen getal waren ontbrekend gemaakt; reden: %s.",
  m_transform = "Een nieuwe variabele %s = %s is gemaakt van %s; reden: %s.",
  m_correct = "%s, rij %s: de waarde %s is verbeterd in %s; reden: %s.",
  m_exclude = "%s: %d waarde(n) zijn ontbrekend gemaakt (rijen %s; waarden %s); reden: %s.",
  m_winsor = "%s: %d waarde(n) zijn gewinsoriseerd (rijen %s; regel %s; %s werd %s); reden: %s.",
  m_keep = "%s: %d gemarkeerde waarde(n) zijn behouden (rijen %s; waarden %s); reden: %s.",
  m_none = "Er zijn geen waarden veranderd.",
  m_missing = "%d variabelen hebben ontbrekende waarden, hoogstens %s%% (%s).",
  m_end = "De analyses gebruiken %d rijen.",
  m_note = "Een concept: controleer het, vul aan hoe de grenzen zijn gekozen, en herschrijf het in je eigen woorden.",
  card_downloads = "Downloads",
  rp_dl_data = "Opgeschoonde data (CSV)",
  rp_dl_log = "Logboek van beslissingen (CSV)",
  file_clean = "data_opgeschoond.csv",
  file_log = "logboek_beslissingen.csv",
  note_downloads = "De opgeschoonde data bevatten de rijen die nu worden gebruikt, met alle beslissingen toegepast en de nieuwe variabelen. Bewaar het oorspronkelijke bestand: overschrijf het nooit.",
  # plot texts (ASCII)
  p_lower = "ondergrens", p_upper = "bovengrens",
  p_check_sub = "%d waarden; %d gemarkeerd (oranje, met rijnummer)",
  p_many_flags = "Meer dan 20 gemarkeerde waarden: rijnummers weggelaten.",
  p_miss_title = "Ontbrekende waarden per variabele",
  p_miss_sub = "Aantal (en percentage) rijen",
  p_pct_missing = "Ontbrekend",
  p_missing = "ontbrekend", p_present = "aanwezig",
  p_map_title = "Elke rij van de data, gesorteerd op patroon",
  p_map_sub = "Donker: ontbrekende waarde",
  p_map_sub_sel = "Donker: ontbrekende waarde. Een regelmatige selectie van %d van de %d rijen",
  p_rows_n = "Rijen (%d)",
  p_observed = "waargenomen", p_filled = "ingevuld (gemiddelde)",
  p_without = "Zonder invullen", p_with = "Gemiddelde ingevuld",
  p_impute_sub = "%d ontbrekende waarden ingevuld met het gemiddelde (oranje)",
  p_count = "Aantal",
  p_out_sub = "Regel: %s. Gemarkeerd: %d (oranje, met rijnummer). Gestippeld: grenzen van de regel",
  p_density = "Dichtheid",
  p_qq_x = "Verwacht bij normaal (z)", p_qq_y = "Waargenomen (z)",
  p_hist_title = "Histogram met normale curve", p_qq_title = "Q-Q-plot met band van normale steekproeven",
  p_shape_sub = "n = %d. Grijze band: waar punten van normale steekproeven van deze grootte liggen (95%% per punt). Oranje: %d punten buiten de band",
  p_lineup_title = "Welke plot laat jouw data zien?",
  p_lineup_sub = "Acht plots tonen steekproeven uit een normale verdeling, een toont jouw data",
  gal_names = c(right = "Rechtsscheef", left = "Linksscheef", heavy = "Zware staarten", light = "Lichte staarten",
                two = "Twee toppen", outlier = "Een uitschieter"),
  p_gal_title = "Typische vormen (gesimuleerd, n = 150): histogram en Q-Q-plot",
  p_gal_sub = "Boog = scheefheid; S = staarten; gat in het midden = twee toppen; een punt ver weg = uitschieter",
  p_gal_normal = "Normale data van drie groottes: hoeveel wiebelen is normaal?",
  p_resid_left = "Data en rechte lijn", p_resid_right = "Residuen tegen voorspelde waarden",
  p_predicted = "Voorspelde waarde", p_residual = "Residu",
  p_resid_caption = "Oranje: vloeiende curve (lowess). Gestippeld: derden van de voorspelde waarden",
  p_resid_title = "%s tegen %s",
  p_n_pairs = "n = %d paren",
  p_before = "Voor", p_after = "Na",
  p_tr_title = "%s voor en na %s",
  p_sp_title = "%s per groep (%s)",
  p_sp_sub = "Box: middelste 50% van de waarden; lijn: mediaan",
  p_cmp_title = "%s in rijen met en zonder ontbrekende waarde",
  p_cmp_sub = "Box: middelste 50% van de waarden; lijn: mediaan",
  p_cmp_cat_title = "Aandeel ontbrekend %s per categorie van %s",
  p_pct_y_missing = "Percentage ontbrekend (%s)",
  p_y_missing = "%s ontbreekt", p_y_present = "%s aanwezig",
  # example data: names and categories
  exd = list(
    g_names = c("Groep", "Variabele 1", "Variabele 2", "Variabele 3"),
    sv_names = c("Respondent", "Afdeling", "Leeftijd", "Uren per week", "V1 Werkdruk", "V2 Collega's",
                 "V3 Leidinggevende", "V4 Ontwikkeling", "V5 Salaris"),
    sv_depts = c("Verkoop", "Klantenservice", "Logistiek", "ICT"),
    sv_hours_text = c("fulltime", "ca. 30"),
    wt_names = c("Kanaal", "Wachttijd (min)", "Tevredenheid"),
    wt_channel = c("Telefoon", "Chat"),
    dp_names = c("Depot", "Levertijd (min)"),
    dp_depots = c("Noord", "Midden", "Zuid"),
    sh_names = c("Winkel", "Reclame (x 1000)", "Omzet (x 1000)", "Bezoekers per dag"),
    st_names = c("Student", "Opleiding", "Tentamen 1", "Tentamen 2", "Aanwezigheid (%)"),
    st_prog = c("Bedrijfskunde", "Logistiek")
  )
)
# ---- Helpers: numbers and formats --------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

# Number typed in a text field: a decimal point or a decimal comma; NA if it is not a number
parse_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- trimws(x)
  if (x == "") return(NA_real_)
  suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}

# Fixed number of decimals, with the decimal mark of the language; NA becomes a dash
fmt_fixed <- function(x, d, dec = ".") {
  x[!is.na(x) & abs(x) < 0.5 * 10^-d] <- 0     # no "-0.000"
  out <- formatC(x, format = "f", digits = d, decimal.mark = dec, big.mark = "")
  out[is.na(x)] <- "–"
  out
}

# Short number: up to 6 significant digits, no trailing zeros
fmt_short <- function(x, dec = ".", digits = 6) {
  vapply(x, function(v) {
    if (is.na(v)) return("–")
    format(signif(v, digits), trim = TRUE, drop0trailing = TRUE, scientific = FALSE, decimal.mark = dec)
  }, character(1))
}

fmt_int <- function(x) ifelse(is.na(x), "–", formatC(x, format = "d", big.mark = ""))

# Axis labels with the decimal mark of the language
axis_labels <- function(dec) {
  function(b) {
    out <- format(b, trim = TRUE, scientific = FALSE, decimal.mark = dec, drop0trailing = TRUE)
    out[is.na(b)] <- NA
    out
  }
}
pct_axis <- function(dec) function(b) paste0(axis_labels(dec)(b), "%")

# Deterministic jitter in [-1, 1] from the row number (golden ratio); no random numbers needed
soft_jitter <- function(i) ((i * 0.6180339887) %% 1) * 2 - 1

# ---- Helpers: reading data ----------------------------------------------------

# Read an uploaded CSV / text file. Returns list(ok, data) or list(ok = FALSE, code).
read_data_file <- function(path) {
  lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(lines)) return(list(ok = FALSE, code = "err_read"))
  if (length(lines) > 0) lines[1] <- sub("^﻿", "", lines[1])
  if (any(!validUTF8(lines))) lines <- iconv(lines, from = "latin1", to = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2) return(list(ok = FALSE, code = "err_empty"))

  count_char <- function(s, ch) lengths(regmatches(s, gregexpr(ch, s, fixed = TRUE)))
  counts <- c(tab = count_char(lines[1], "\t"), semi = count_char(lines[1], ";"),
              comma = count_char(lines[1], ","))
  sep <- c(tab = "\t", semi = ";", comma = ",")[[names(which.max(counts))]]
  if (max(counts) == 0) sep <- ","
  dec <- if (sep == ";") "," else "."
  na_str <- c("", "NA", "N/A", "n/a", "NaN")

  d <- tryCatch(
    utils::read.table(text = lines, sep = sep, dec = dec, header = TRUE, quote = "\"",
                      na.strings = na_str, check.names = FALSE, stringsAsFactors = FALSE,
                      strip.white = TRUE, comment.char = "", fill = TRUE),
    error = function(e) NULL)
  if (is.null(d) || ncol(d) == 0) return(list(ok = FALSE, code = "err_read"))
  if (nrow(d) == 0) return(list(ok = FALSE, code = "err_empty"))

  # Column names: no empty or duplicate names
  nm <- trimws(names(d))
  nm[nm == "" | is.na(nm)] <- paste0("V", seq_along(nm))[nm == "" | is.na(nm)]
  names(d) <- make.unique(nm)
  # Drop columns that are completely empty (e.g. from a separator at the end of each line)
  d <- d[, vapply(d, function(v) any(!is.na(v) & trimws(as.character(v)) != ""), logical(1)),
         drop = FALSE]
  if (ncol(d) == 0) return(list(ok = FALSE, code = "err_empty"))
  # Text columns that are numbers with a decimal comma: make numeric
  for (j in seq_along(d)) {
    v <- d[[j]]
    if (is.character(v)) {
      v[trimws(v) %in% na_str] <- NA
      d[[j]] <- to_number_if_possible(v)
    } else if (is.logical(v)) {
      d[[j]] <- ifelse(is.na(v), NA_character_, as.character(v))
    }
  }
  list(ok = TRUE, data = d)
}

# A text column whose values are all numbers (decimal point or comma) becomes numeric
to_number_if_possible <- function(v) {
  if (!is.character(v)) return(v)
  num <- suppressWarnings(as.numeric(gsub(",", ".", trimws(v), fixed = TRUE)))
  if (all(is.na(v) | !is.na(num)) && any(!is.na(num))) num else v
}

# Codes for missing values typed in the sidebar, e.g. "-99; 999"
parse_codes <- function(txt) {
  tok <- trimws(unlist(strsplit(txt %||% "", ";", fixed = TRUE)))
  tok[nzchar(tok)]
}

apply_missing <- function(d, codes) {
  if (length(codes) == 0) return(d)
  num <- suppressWarnings(as.numeric(gsub(",", ".", codes, fixed = TRUE)))
  num <- num[!is.na(num)]
  for (j in seq_along(d)) {
    v <- d[[j]]
    if (is.numeric(v)) {
      if (length(num)) v[!is.na(v) & v %in% num] <- NA
    } else {
      v[trimws(v) %in% codes] <- NA
      v <- to_number_if_possible(v)
    }
    d[[j]] <- v
  }
  d
}

# Possible codes for missing values: a value like -99 or 999 far outside the other values
suspect_values <- function(d) {
  out <- list()
  for (nm in names(d)) {
    v <- d[[nm]]
    if (!is.numeric(v)) next
    x <- v[!is.na(v)]
    for (cv in suspect_codes) {
      k <- sum(x == cv)
      if (k == 0) next
      rest <- x[x != cv]
      if (length(rest) < 4) next
      q <- stats::quantile(rest, c(0.25, 0.75), names = FALSE)
      iqr <- q[2] - q[1]
      if (iqr <= 0) next
      if (cv < q[1] - 3 * iqr || cv > q[2] + 3 * iqr)
        out[[length(out) + 1]] <- data.frame(var = nm, value = cv, n = k, stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else NULL
}

# First guess of the measurement level
detect_level <- function(v) {
  x <- v[!is.na(v)]
  if (length(x) == 0) return("nominal")
  if (is.numeric(v)) {
    u <- unique(x)
    whole <- all(abs(x - round(x)) < 1e-9)
    if (whole && length(x) >= 20 && length(u) == length(x) && all(diff(sort(x)) == 1))
      return("identifier")
    if (whole && length(u) <= 2) return("nominal")
    if (whole && length(u) <= 7) return("ordinal")
    return("scale")
  }
  u <- unique(x)
  if (length(x) >= 20 && length(u) >= 0.9 * length(x)) return("identifier")
  "nominal"
}

# Standard order of categories: numbers numerically, text alphabetically
natural_levels <- function(v) {
  x <- v[!is.na(v)]
  if (is.numeric(x)) return(as.character(sort(unique(x))))
  u <- unique(as.character(x))
  u[order(tolower(u), u)]
}

# ---- Helpers: statistics ------------------------------------------------------

# Quartile or percentile (p between 0 and 1) of sorted values without NA
quant <- function(s, p, method = "type7") {
  n <- length(s)
  if (n == 0) return(NA_real_)
  if (method == "halves" && p %in% c(0.25, 0.75)) {
    h <- n %/% 2
    if (h == 0) return(NA_real_)
    return(stats::median(if (p == 0.25) s[seq_len(h)] else s[(n - h + 1):n]))
  }
  unname(stats::quantile(s, p, type = 7))
}

skew_G1 <- function(v) {
  n <- length(v)
  if (n < 3) return(NA_real_)
  m2 <- mean((v - mean(v))^2); m3 <- mean((v - mean(v))^3)
  if (m2 == 0) return(NA_real_)
  g1 <- m3 / m2^1.5
  g1 * sqrt(n * (n - 1)) / (n - 2)
}

kurt_G2 <- function(v) {
  n <- length(v)
  if (n < 4) return(NA_real_)
  m2 <- mean((v - mean(v))^2); m4 <- mean((v - mean(v))^4)
  if (m2 == 0) return(NA_real_)
  g2 <- m4 / m2^2 - 3
  ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
}

# Smooth curve per group: lowess (locally straight lines, robust against outliers), computed here
# instead of with loess in ggplot. Loess ran wild in thinly filled tails (e.g. a few very large
# orders) and gave numerical warnings. A group with fewer than 10 different x-values gets no curve.
smooth_curves <- function(sd, min_x = 10) {
  out <- list(); left_out <- FALSE
  for (g in levels(sd$group)) {
    d <- sd[sd$group == g, ]
    if (length(unique(d$x)) < min_x) { left_out <- TRUE; next }
    fit <- tryCatch(stats::lowess(d$x, d$y, f = 2 / 3, iter = 3), error = function(e) NULL)
    if (is.null(fit) || sum(is.finite(fit$y)) < 2) { left_out <- TRUE; next }
    out[[g]] <- data.frame(x = fit$x, y = fit$y, group = factor(g, levels = levels(sd$group)))
  }
  list(data = if (length(out)) do.call(rbind, out) else NULL, left_out = left_out)
}


# ---- Helpers: tables ----------------------------------------------------------

html_table <- function(df, right = integer(0), class = "table table-sm stat-table") {
  tags$table(
    class = class,
    tags$thead(tags$tr(lapply(seq_along(df), function(j)
      tags$th(names(df)[j], class = if (j %in% right) "text-end")))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i)
      tags$tr(lapply(seq_along(df), function(j)
        tags$td(df[i, j], class = if (j %in% right) "text-end")))))
  )
}


# ---- Plots: common parts ------------------------------------------------------

base_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "#555555", size = 11),
    plot.caption = element_text(colour = "#555555", size = 10, hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.4),
    axis.title = element_text(colour = "#333333"),
    axis.text = element_text(colour = "#555555"),
    strip.text = element_text(face = "bold", hjust = 0, size = 11),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_blank(),
    plot.margin = margin(8, 12, 8, 8)
  )

# A plot made of several ggplots, drawn with grid
composite <- function(draw) structure(list(draw = draw), class = "composite_plot")
draw_any <- function(p) {
  if (inherits(p, "composite_plot")) p$draw() else print(p)
  invisible(NULL)
}

group_cols <- function(lev) setNames(col_series[seq_along(lev)], lev)

# Manual scales with named values. The names are also given as limits, so that the scale knows its
# groups even when no layer uses it (e.g. no line drawn); ggplot2 3.5 would otherwise warn.
man_colour <- function(values, ...) scale_colour_manual(values = values, limits = names(values), ...)
man_fill <- function(values, ...) scale_fill_manual(values = values, limits = names(values), ...)
man_linetype <- function(values, ...) scale_linetype_manual(values = values, limits = names(values), ...)

# Run code with a fixed seed, without changing the random numbers of the rest of the session
with_seed <- function(seed, expr) {
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = .GlobalEnv)
          else if (exists(".Random.seed", envir = .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv))
  set.seed(seed)
  expr
}

# Text to number: decimal point or decimal comma; NA if it is not a number
as_number <- function(v) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(v)), fixed = TRUE)))

# ---- Built-in examples --------------------------------------------------------

# Simulated data with a fixed seed, so that every student sees the same data. Names and categories
# follow the language. Returns list(data, levels, orders, limits); limits are plausible limits per
# variable name, c(lower, upper).
make_example <- function(id, L) {
  E <- L$exd
  seed <- c(groups = 3001, survey = 3002, waiting = 3003, depots = 3004, shops = 3005, students = 3006)[[id]]
  with_seed(seed, switch(id,
    groups = {
      n <- 50
      grp <- rep(1:2, c(24, 26))
      v1 <- round(rnorm(n, 870, 62))
      v1[38] <- 91.7                                  # input error: 917 was typed as 91.7
      v2 <- round(pmin(9, pmax(0.5, rnorm(n, 5, 1.9))), 2)
      v3 <- round(rgamma(n, shape = 1.5, rate = 1.7), 2)
      d <- data.frame(grp, v1, v2, v3)
      names(d) <- E$g_names
      list(data = d, levels = setNames(c("nominal", "scale", "scale", "scale"), E$g_names))
    },
    survey = {
      n <- 160
      id <- sprintf("R%03d", seq_len(n))
      dept <- sample(E$sv_depts, n, replace = TRUE, prob = c(0.30, 0.25, 0.30, 0.15))
      age <- round(pmin(66, pmax(18, rnorm(n, 41, 11))))
      hours <- sample(c("40", "36", "32", "24", "38", "20"), n, replace = TRUE,
                      prob = c(0.35, 0.25, 0.15, 0.10, 0.10, 0.05))
      hours[c(15, 98)] <- E$sv_hours_text           # text in a number column
      hours[60] <- "32,5"
      lat <- rnorm(n)
      mu <- c(2.9, 3.9, 3.4, 3.1, 2.7)
      items <- lapply(mu, function(m) as.integer(pmin(5, pmax(1, round(m + 0.8 * lat + rnorm(n, 0, 0.8))))))
      older <- age > 55
      p_miss <- 0.06 + 0.22 * (dept == E$sv_depts[1]) + 0.18 * older
      items[[5]][stats::runif(n) < p_miss] <- NA    # pay: missing more often in one department and above 55 (MAR)
      items[[1]][c(30, 77)] <- NA
      items[[4]][c(7, 33, 90, 142)] <- 9L           # code 9 = no answer
      items[[5]][12] <- 9L
      items[[3]][44] <- 6L                          # outside the scale 1 to 5
      items[[2]][120] <- 0L
      age[23] <- 4                                  # impossible age
      age[71] <- 245                                # an extra digit
      age[c(9, 130)] <- -99                         # code for missing
      d <- data.frame(id, dept, age, hours, items, stringsAsFactors = FALSE)
      names(d) <- E$sv_names
      dup <- d[c(12, 57, 101), ]                    # the same respondent sent the form twice
      twice <- d[88, ]; twice[[5]] <- 4L; twice[[6]] <- 2L   # same number, other answers
      d <- rbind(d, dup, twice)
      rownames(d) <- NULL
      list(data = d,
           levels = setNames(c("identifier", "nominal", "scale", "nominal", rep("ordinal", 5)), E$sv_names),
           orders = setNames(list(E$sv_depts), E$sv_names[2]),
           limits = setNames(c(list(c(16, 70), c(0, 60)), rep(list(c(1, 5)), 5)), E$sv_names[3:9]))
    },
    waiting = {
      n <- 400
      ch <- sample(E$wt_channel, n, replace = TRUE, prob = c(0.6, 0.4))
      phone <- ch == E$wt_channel[1]
      wait <- round(ifelse(phone, exp(rnorm(n, log(6), 0.8)), exp(rnorm(n, log(2.5), 0.75))), 1)
      wait <- pmax(wait, 0.1)
      sat <- as.integer(pmin(10, pmax(1, round(8.6 - 0.18 * wait + rnorm(n, 0, 1.2)))))
      d <- data.frame(ch, wait, sat, stringsAsFactors = FALSE)
      names(d) <- E$wt_names
      list(data = d, levels = setNames(c("nominal", "scale", "ordinal"), E$wt_names),
           orders = setNames(list(E$wt_channel), E$wt_names[1]),
           limits = setNames(list(c(0, 240), c(1, 10)), E$wt_names[2:3]))
    },
    depots = {
      k <- c(60, 60, 60)
      dep <- rep(E$dp_depots, k)
      time <- round(c(rnorm(60, 45, 6), rnorm(60, 50, 7), rnorm(60, 48, 17)))
      time <- pmax(time, 8)
      d <- data.frame(dep, time, stringsAsFactors = FALSE)
      names(d) <- E$dp_names
      list(data = d, levels = setNames(c("nominal", "scale"), E$dp_names),
           orders = setNames(list(E$dp_depots), E$dp_names[1]))
    },
    shops = {
      n <- 80
      shop <- sprintf("S%02d", seq_len(n))
      ad <- round(stats::runif(n, 1, 20), 1)
      rev <- round(30 + 5 * ad + rnorm(n, 0, 1.3 * ad), 1)
      vis <- round(130 * sqrt(ad) + rnorm(n, 0, 22))
      d <- data.frame(shop, ad, rev, vis, stringsAsFactors = FALSE)
      names(d) <- E$sh_names
      list(data = d, levels = setNames(c("identifier", "scale", "scale", "scale"), E$sh_names))
    },
    students = {
      n <- 150
      id <- sprintf("S%03d", seq_len(n))
      prog <- sample(E$st_prog, n, replace = TRUE, prob = c(0.55, 0.45))
      ex1 <- round(pmin(10, pmax(1, rnorm(n, 6.2, 1.4))), 1)
      ex2 <- round(pmin(10, pmax(1, 1.6 + 0.72 * ex1 + rnorm(n, 0, 0.9))), 1)
      att <- round(pmin(100, pmax(20, 45 + 6 * ex1 + rnorm(n, 0, 10))))
      ex2[stats::runif(n) < stats::plogis(-1.1 - 1.4 * (ex1 - 6.2))] <- NA   # exam 2 missing more often after a lower exam 1 (MAR)
      att[stats::runif(n) < 0.08] <- NA                                    # completely by chance (MCAR)
      d <- data.frame(id, prog, ex1, ex2, att, stringsAsFactors = FALSE)
      names(d) <- E$st_names
      list(data = d, levels = setNames(c("identifier", "nominal", "scale", "scale", "scale"), E$st_names),
           orders = setNames(list(E$st_prog), E$st_names[2]),
           limits = setNames(list(c(1, 10), c(1, 10), c(0, 100)), E$st_names[3:5]))
    }))
}

# ---- Helpers: checks -----------------------------------------------------------

# Text columns that are mostly numbers (60% or more): the rows with a value that is not a number
mixed_columns <- function(d) {
  out <- list()
  for (j in seq_along(d)) {
    v <- d[[j]]
    if (is.numeric(v)) next
    s <- trimws(as.character(v)); ok <- !is.na(s) & nzchar(s)
    if (sum(ok) < 3) next
    num <- as_number(s)
    bad <- ok & is.na(num)
    if (sum(ok & !is.na(num)) / sum(ok) >= 0.6 && any(bad))
      out[[length(out) + 1]] <- list(col = j, rows = which(bad), values = s[bad])
  }
  out
}

# Rows outside the limits c(lower, upper); a limit can be NA
outside_rows <- function(x, lim) {
  if (is.null(lim) || all(is.na(lim))) return(integer(0))
  which(!is.na(x) & ((!is.na(lim[1]) & x < lim[1]) | (!is.na(lim[2]) & x > lim[2])))
}

# A text key per row (to compare rows)
row_keys <- function(d) {
  do.call(paste, c(lapply(d, function(v) ifelse(is.na(v), "\001", as.character(v))), sep = "\002"))
}

# Rows that are an exact copy of an earlier row (rows without any value are left out)
dup_rows <- function(d) {
  if (nrow(d) == 0) return(data.frame(row = integer(0), copy_of = integer(0)))
  empty <- rowSums(!is.na(d)) == 0
  key <- row_keys(d)
  first <- match(key, key)
  rows <- which(duplicated(key) & !empty)
  data.frame(row = rows, copy_of = first[rows])
}

# Values of an ID variable that appear more than once; same = all those rows are identical
dup_ids <- function(id, d) {
  ids <- trimws(as.character(id)); ok <- !is.na(ids) & nzchar(ids)
  tab <- table(ids[ok]); dup <- names(tab)[tab > 1]
  if (length(dup) == 0) return(list())
  key <- row_keys(d)
  lapply(dup, function(v) {
    r <- which(ids == v)
    list(id = v, rows = r, same = length(unique(key[r])) == 1)
  })
}

# ---- Helpers: outliers ---------------------------------------------------------

# The four rules for one set of values (no NA). rows = row numbers of the values.
outlier_info <- function(x, rows, method = "type7") {
  n <- length(x); s <- sort(x)
  q1 <- quant(s, 0.25, method); q3 <- quant(s, 0.75, method); iqr <- q3 - q1
  m <- mean(x); sdv <- if (n > 1) stats::sd(x) else NA_real_
  med <- stats::median(x); madr <- 1.4826 * stats::median(abs(x - med))
  z <- if (!is.na(sdv) && sdv > 0) (x - m) / sdv else rep(NA_real_, n)
  rz <- if (madr > 0) (x - med) / madr else rep(NA_real_, n)
  tuk <- ifelse(x < q1 - 3 * iqr | x > q3 + 3 * iqr, 2L,
                ifelse(x < q1 - 1.5 * iqr | x > q3 + 1.5 * iqr, 1L, 0L))
  td <- if (iqr > 0) pmax(q1 - x, x - q3, 0) / iqr else ifelse(x < q1 | x > q3, Inf, 0)
  list(df = data.frame(row = rows, value = x, z = z, rz = rz, tukey = tuk, td = td),
       q1 = q1, q3 = q3, iqr = iqr, mean = m, sd = sdv, median = med, madr = madr, n = n)
}

flag_rule <- function(df, rule) {
  out <- switch(rule,
                tukey = df$tukey >= 1,
                tukey3 = df$tukey == 2,
                z = !is.na(df$z) & abs(df$z) > z_limit,
                robust = !is.na(df$rz) & abs(df$rz) > robust_limit)
  out & !is.na(out)
}

rule_fences <- function(info, rule) {
  switch(rule,
         tukey = c(info$q1 - 1.5 * info$iqr, info$q3 + 1.5 * info$iqr),
         tukey3 = c(info$q1 - 3 * info$iqr, info$q3 + 3 * info$iqr),
         z = info$mean + c(-1, 1) * z_limit * info$sd,
         robust = info$median + c(-1, 1) * robust_limit * info$madr)
}

# Winsorising: a value outside the fences becomes the most extreme value inside the fences
winsor_value <- function(value, x, fences) {
  inside <- x[x >= fences[1] & x <= fences[2]]
  if (length(inside) == 0) return(value)
  if (value > fences[2]) max(inside) else if (value < fences[1]) min(inside) else value
}

# Summary used in the "what if" table
what_if_stats <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  c(n = n, mean = if (n) mean(x) else NA, sd = if (n > 1) stats::sd(x) else NA,
    median = if (n) stats::median(x) else NA,
    iqr = if (n) unname(diff(stats::quantile(x, c(0.25, 0.75)))) else NA,
    min = if (n) min(x) else NA, max = if (n) max(x) else NA,
    skew = skew_G1(x))
}

# ---- Helpers: shape ------------------------------------------------------------

# Standardised sorted values against normal quantiles
qq_points <- function(x) {
  x <- sort(x[!is.na(x)])
  data.frame(theo = stats::qnorm(stats::ppoints(length(x))), z = (x - mean(x)) / stats::sd(x), value = x)
}

# Band of a normal sample of size n in a Q-Q plot: per point, the middle 95% of n_sim_band simulated
# normal samples (standardised in the same way as the data). Kept in a cache per n.
.band_cache <- new.env()
qq_band <- function(n) {
  key <- as.character(n)
  if (!is.null(.band_cache[[key]])) return(.band_cache[[key]])
  m <- min(n, 2000)                   # very large n: compute at 2000 points and interpolate
  sims <- with_seed(4000 + m, vapply(seq_len(n_sim_band), function(i) {
    z <- stats::rnorm(m); sort((z - mean(z)) / stats::sd(z))
  }, numeric(m)))
  sims <- matrix(sims, nrow = m)
  th <- stats::qnorm(stats::ppoints(m))
  lo <- apply(sims, 1, stats::quantile, 0.025, names = FALSE)
  hi <- apply(sims, 1, stats::quantile, 0.975, names = FALSE)
  out <- data.frame(theo = stats::qnorm(stats::ppoints(n)))
  if (m == n) { out$lo <- lo; out$hi <- hi } else {
    out$lo <- stats::approx(th, lo, out$theo, rule = 2)$y
    out$hi <- stats::approx(th, hi, out$theo, rule = 2)$y
  }
  .band_cache[[key]] <- out
  out
}

# Share of points outside the band (a description, not a test)
outside_band <- function(x) {
  q <- qq_points(x); b <- qq_band(nrow(q))
  sum(q$z < b$lo | q$z > b$hi)
}

# Words for skewness and kurtosis (rules of thumb)
shape_words <- function(s, k, L) {
  sw <- if (is.na(s)) "" else if (abs(s) < 0.5) L$sw_sym else {
    side <- if (s > 0) L$sw_right else L$sw_left
    paste(if (abs(s) < 1) L$sw_mod else L$sw_strong, side)
  }
  kw <- if (is.na(k)) "" else if (k > 1) L$kw_heavy else if (k < -1) L$kw_light else L$kw_normal
  c(sw, kw)
}

# Line-up: your Q-Q plot between eight Q-Q plots of normal samples of the same size
lineup_data <- function(x, seed) {
  x <- x[!is.na(x)]; n <- length(x)
  with_seed(seed, {
    pos <- sample(9, 1)
    parts <- lapply(1:9, function(k) {
      v <- if (k == pos) x else stats::rnorm(n)
      q <- qq_points(v); q$panel <- k; q
    })
    list(data = do.call(rbind, parts), pos = pos)
  })
}

# Gallery: typical shapes and their Q-Q plots (simulated, n = 150), and normal samples of three sizes
gallery_data <- function() {
  with_seed(5001, {
    n <- 150
    sh <- list(right = stats::rgamma(n, 2, 1), left = -stats::rgamma(n, 2, 1), heavy = stats::rt(n, 3),
               light = stats::runif(n), two = c(stats::rnorm(75, -1.6, 0.6), stats::rnorm(75, 1.6, 0.6)),
               outlier = c(stats::rnorm(n - 1), 5.5))
    norm <- list(n20 = stats::rnorm(20), n100 = stats::rnorm(100), n1000 = stats::rnorm(1000))
    list(shapes = sh, normal = norm)
  })
}

# ---- Helpers: missing values ---------------------------------------------------

# Patterns of missing values: one row per pattern, with the number of rows
miss_patterns <- function(m) {
  key <- apply(m, 1, function(r) paste(as.integer(r), collapse = ""))
  tab <- sort(table(key), decreasing = TRUE)
  pats <- do.call(rbind, lapply(names(tab), function(k) as.integer(strsplit(k, "")[[1]])))
  list(pats = matrix(pats, ncol = ncol(m)), count = as.integer(tab), key = key, order = names(tab))
}

# ---- Helpers: spread -----------------------------------------------------------

resid_info <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  if (length(x) < 5 || stats::sd(x) == 0) return(NULL)
  fit <- stats::lm(y ~ x)
  f <- stats::fitted(fit); r <- stats::resid(fit)
  third <- cut(rank(f, ties.method = "first"), breaks = 3, labels = FALSE)
  sds <- vapply(1:3, function(k) stats::sd(r[third == k]), numeric(1))
  list(x = x, y = y, fitted = f, resid = r, b = stats::coef(fit), third = third, sds = sds,
       ranges = lapply(1:3, function(k) range(f[third == k])), n = length(x))
}

# Regression equation: "y = 4.21 + 0.13 x" (ASCII, for plots) or "ŷ = 4,21 + 0,13 · x" (tables)
eq_text <- function(b0, b1, d, dec, ascii = FALSE) {
  if (is.na(b0) || is.na(b1)) return("\u2013")
  num <- function(v) { out <- fmt_fixed(v, d, dec); if (ascii) out else sub("^-", "\u2212", out) }
  paste0(if (ascii) "y = " else "\u0177 = ", num(b0),
         if (b1 < 0) (if (ascii) " - " else " \u2212 ") else " + ", num(abs(b1)),
         if (ascii) " x" else " \u00b7 x")
}


# ---- Helpers: transformations --------------------------------------------------

# Transformation with a shift when it is needed (log and 1/x need values above 0; the square root
# needs values of 0 or more): x + c with c = 1 - minimum, or c = -minimum
transform_values <- function(x, fun) {
  mn <- suppressWarnings(min(x, na.rm = TRUE))
  shift <- 0
  if (is.finite(mn)) {
    if (fun %in% c("ln", "log10", "inv") && mn <= 0) shift <- 1 - mn
    if (fun == "sqrt" && mn < 0) shift <- -mn
  }
  y <- x + shift
  out <- switch(fun, ln = log(y), log10 = log10(y), sqrt = sqrt(y), inv = 1 / y, sq = y^2, y)
  list(values = out, shift = shift)
}

# ---- Applying the log of decisions ----------------------------------------------

# Each decision refers to column numbers and row numbers of the data as read, so it survives a
# change of language. Rows are never really deleted: a removed row is marked, so that row numbers
# keep their meaning.
apply_log <- function(d, log) {
  keep <- rep(TRUE, nrow(d))
  for (a in log) {
    if (a$type == "value") {
      if (a$action != "keep" && a$col <= ncol(d) && is.numeric(d[[a$col]])) d[[a$col]][a$rows] <- a$new
    } else if (a$type == "convert") {
      if (a$col <= ncol(d)) d[[a$col]] <- as_number(d[[a$col]])
    } else if (a$type == "drop") {
      keep[a$rows] <- FALSE
    } else if (a$type == "transform") {
      if (a$col <= ncol(d) && is.numeric(d[[a$col]])) {
        x <- d[[a$col]]; x[!keep] <- NA
        d[[a$name]] <- transform_values(x, a$fun)$values
      }
    }
  }
  list(data = d, keep = keep)
}

# ---- Start page ----------------------------------------------------------------

# Scroll back to the top when another tab is opened
scroll_js <- "
  $(document).on('shown.bs.tab', '.navbar [data-bs-toggle=tab]', function () {
    window.scrollTo(0, 0);
    document.querySelectorAll('.bslib-sidebar-layout > .main, .bslib-page-main, main').forEach(function (el) {
      el.scrollTop = 0;
    });
  });
"

start_css <- "
  .start-intro { max-width: 62rem; }
  .start-intro p { margin-bottom: 0.4rem; }
  .step-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(230px, 1fr)); gap: 0.9rem;
    margin: 0.8rem 0 0.4rem; }
  .step-card { border: 1px solid #dde3ea; border-radius: 0.5rem; padding: 0.8rem 0.9rem; background: #fff;
    cursor: pointer; transition: box-shadow 0.15s, border-color 0.15s; }
  .step-card:hover, .step-card:focus { border-color: #257de0; box-shadow: 0 2px 8px rgba(37, 125, 224, 0.2);
    outline: none; }
  .step-top { display: flex; align-items: center; gap: 0.55rem; margin-bottom: 0.4rem; }
  .step-num { display: inline-flex; align-items: center; justify-content: center; width: 1.7rem; height: 1.7rem;
    border-radius: 50%; background: #257de0; color: #fff; font-weight: 700; font-size: 0.9rem; flex: none; }
  .step-title { font-weight: 700; color: #2c3e50; }
  .step-q { font-weight: 600; font-size: 0.95rem; margin-bottom: 0.3rem; }
  .step-tech { font-size: 0.86rem; color: #555; }
  .start-head { margin-top: 1.3rem; font-weight: 700; }
  .start-principles { max-width: 62rem; }
  .start-principles li { margin-bottom: 0.35rem; }
  .glossary { max-width: 62rem; margin-bottom: 0; }
  .glossary dt { font-weight: 700; margin-top: 0.55rem; }
  .glossary dd { margin-left: 0; color: #333; }
"

# The start page: the steps (each opens its tab), the principles and a short glossary
# (glossary: a list of c(term, explanation))
start_page <- function(l) {
  steps <- lapply(seq_along(l$start_steps), function(i) {
    s <- l$start_steps[[i]]
    go <- sprintf("Shiny.setInputValue('go_tab', '%s', {priority: 'event'})", s$tab)
    tags$div(class = "step-card", role = "button", tabindex = "0", onclick = go,
             onkeydown = sprintf("if (event.key === 'Enter') %s", go),
             tags$div(class = "step-top", tags$span(class = "step-num", i),
                      tags$span(class = "step-title", l[[paste0("tab_", s$tab)]])),
             tags$div(class = "step-q", s$q),
             tags$div(class = "step-tech", s$tech))
  })
  tagList(
    div(class = "start-intro", lapply(l$start_intro, p)),
    div(class = "step-grid", steps),
    div(class = "param-note", l$start_click),
    h5(class = "start-head", l$start_principles_head),
    tags$ol(class = "start-principles", lapply(l$start_principles, tags$li)),
    accordion(open = FALSE,
              accordion_panel(title = l$glossary_head, value = "glossary",
                              tags$dl(class = "glossary",
                                      lapply(l$glossary, function(g)
                                        tagList(tags$dt(g[1]), tags$dd(g[2]))))))
  )
}

# ---- Plots -------------------------------------------------------------------

# Several ggplots in a grid, with a title and a subtitle above them
arrange_plots <- function(plots, nrow, ncol, title = NULL, sub = NULL, heights = NULL, widths = NULL) {
  grobs <- lapply(plots, ggplotGrob)
  composite(function() {
    grid::grid.newpage()
    top <- if (!is.null(title)) grid::unit(if (!is.null(sub)) 3.2 else 2, "lines") else grid::unit(0, "lines")
    hs <- if (is.null(heights)) rep(1, nrow) else heights
    ws <- if (is.null(widths)) rep(1, ncol) else widths
    lay <- grid::grid.layout(nrow + 1, ncol, widths = grid::unit(ws, "null"),
                             heights = grid::unit.c(top, grid::unit(hs, "null")))
    grid::pushViewport(grid::viewport(layout = lay))
    if (!is.null(title)) {
      grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = seq_len(ncol)))
      grid::grid.text(title, x = grid::unit(10, "pt"), y = grid::unit(1, "npc") - grid::unit(1.1, "lines"),
                      just = "left", gp = grid::gpar(fontsize = 14, fontface = "bold"))
      if (!is.null(sub))
        grid::grid.text(sub, x = grid::unit(10, "pt"), y = grid::unit(1, "npc") - grid::unit(2.4, "lines"),
                        just = "left", gp = grid::gpar(fontsize = 11, col = "#555555"))
      grid::popViewport()
    }
    for (i in seq_along(grobs)) {
      r <- (i - 1) %/% ncol + 2; cl <- (i - 1) %% ncol + 1
      grid::pushViewport(grid::viewport(layout.pos.row = r, layout.pos.col = cl))
      grid::grid.draw(grobs[[i]])
      grid::popViewport()
    }
    grid::popViewport()
  })
}

# Horizontal strip of values: flagged values orange and labelled, plausible limits as dashed lines
plot_check <- function(x, rows, flagged, lim, var, L) {
  pd <- data.frame(value = x, row = rows, flag = rows %in% flagged)
  pd <- pd[!is.na(pd$value), ]
  validate(need(nrow(pd) > 0, L$msg_no_values))
  pd$y <- soft_jitter(pd$row) * 0.35
  g <- ggplot(pd, aes(value, y)) +
    geom_point(data = pd[!pd$flag, ], colour = col_main, alpha = 0.7, size = 2.2) +
    geom_point(data = pd[pd$flag, ], colour = col_flag, size = 3.2)
  nf <- sum(pd$flag)
  if (nf > 0 && nf <= 20)
    g <- g + geom_text(data = pd[pd$flag, ], aes(label = row), colour = "#333333", size = 3.4,
                       vjust = -1.1)
  rng <- range(pd$value)
  if (!is.null(lim)) {
    for (k in 1:2) if (!is.na(lim[k])) {
      g <- g + geom_vline(xintercept = lim[k], linetype = "dashed", colour = col_ref, linewidth = 0.6) +
        annotate("text", x = lim[k], y = 0.55, label = if (k == 1) L$p_lower else L$p_upper,
                 hjust = if (k == 1) -0.05 else 1.05, size = 3.3, colour = "#555555")
      rng <- range(c(rng, lim[k]))
    }
  }
  g + scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(limits = c(-0.6, 0.65), breaks = NULL) +
    labs(title = var, subtitle = sprintf(L$p_check_sub, nrow(pd), nf), x = var, y = NULL,
         caption = if (nf > 20) L$p_many_flags else NULL) +
    base_theme + theme(panel.grid.major.y = element_blank())
}

# Percentage missing per variable
plot_miss_bars <- function(ms, L) {
  ms <- ms[order(ms$pct), ]
  ms$var <- factor(ms$var, levels = ms$var)
  ms$lab <- paste0(ms$n, " (", fmt_fixed(ms$pct, 1, L$dec), "%)")
  top <- max(ms$pct, 1)
  ggplot(ms, aes(pct, var)) +
    geom_col(fill = col_main, width = 0.65) +
    geom_text(aes(label = lab), hjust = -0.1, size = 3.4, colour = "#333333") +
    scale_x_continuous(labels = pct_axis(L$dec), limits = c(0, top * 1.3),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(title = L$p_miss_title, subtitle = L$p_miss_sub, x = L$p_pct_missing, y = NULL) +
    base_theme + theme(panel.grid.major.y = element_blank())
}

# Map of missing values: rows (sorted by pattern) by variables
plot_miss_map <- function(m, L) {
  n <- nrow(m)
  sel <- if (n > max_map_rows) unique(round(seq(1, n, length.out = max_map_rows))) else seq_len(n)
  m2 <- m[sel, , drop = FALSE]
  key <- apply(m2, 1, function(r) paste(as.integer(r), collapse = ""))
  cnt <- table(key)
  ord <- order(-cnt[key], key, rowSums(m2))
  m2 <- m2[ord, , drop = FALSE]
  pd <- data.frame(x = factor(rep(colnames(m2), each = nrow(m2)), levels = colnames(m2)),
                   y = rep(seq_len(nrow(m2)), ncol(m2)),
                   state = factor(ifelse(as.vector(m2), L$p_missing, L$p_present),
                                  levels = c(L$p_present, L$p_missing)))
  ggplot(pd, aes(x, y, fill = state)) +
    geom_raster() +
    man_fill(setNames(c(col_pres, col_miss), c(L$p_present, L$p_missing))) +
    scale_y_reverse(breaks = NULL, expand = c(0, 0)) +
    scale_x_discrete(expand = c(0, 0)) +
    labs(title = L$p_map_title,
         subtitle = if (n > max_map_rows) sprintf(L$p_map_sub_sel, length(sel), n) else L$p_map_sub,
         x = NULL, y = sprintf(L$p_rows_n, length(sel))) +
    base_theme + theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
}

# Values per group as horizontal boxes with the points (spread tab, missing tab)
plot_groups <- function(pd, var, L, title, sub = NULL, method = "type7") {
  lev <- levels(pd$group); k <- length(lev)
  pd$pos <- as.integer(pd$group)
  pd$y <- pd$pos + soft_jitter(pd$row) * 0.22
  bs <- do.call(rbind, lapply(seq_len(k), function(i) {
    v <- sort(pd$value[pd$pos == i])
    if (length(v) == 0) return(NULL)
    data.frame(pos = i, q1 = quant(v, 0.25, method), med = stats::median(v), q3 = quant(v, 0.75, method),
               group = lev[i])
  }))
  cols <- group_cols(lev)
  ggplot() +
    geom_rect(data = bs, aes(xmin = q1, xmax = q3, ymin = pos - 0.33, ymax = pos + 0.33),
              fill = NA, colour = "#333333", linewidth = 0.5) +
    geom_segment(data = bs, aes(x = med, xend = med, y = pos - 0.33, yend = pos + 0.33),
                 colour = "#191919", linewidth = 1) +
    geom_point(data = pd, aes(value, y, colour = group), alpha = 0.6, size = 2) +
    man_colour(cols, guide = "none") +
    scale_y_reverse(breaks = seq_len(k), labels = lev) +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    labs(title = title, subtitle = sub, x = var, y = NULL) +
    base_theme + theme(panel.grid.major.y = element_blank())
}

# Filling in the mean: histogram of the values, with and without the filled-in values
plot_impute <- function(x, var, L) {
  obs <- x[!is.na(x)]; m <- mean(obs); k <- sum(is.na(x))
  pd <- rbind(data.frame(value = obs, kind = L$p_observed, panel = L$p_without),
              data.frame(value = c(obs, rep(m, k)), kind = c(rep(L$p_observed, length(obs)), rep(L$p_filled, k)),
                         panel = L$p_with))
  pd$panel <- factor(pd$panel, levels = c(L$p_without, L$p_with))
  pd$kind <- factor(pd$kind, levels = c(L$p_filled, L$p_observed))
  nb <- max(8, min(40, grDevices::nclass.FD(obs)))
  ggplot(pd, aes(value, fill = kind)) +
    geom_histogram(bins = nb, colour = "white", linewidth = 0.3, position = "stack") +
    facet_wrap(~panel, ncol = 1) +
    man_fill(setNames(c(col_flag, col_main), c(L$p_filled, L$p_observed))) +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(title = var, subtitle = sprintf(L$p_impute_sub, k), x = var, y = L$p_count) +
    base_theme
}

# Outliers: values per group, the box, the fences of the chosen rule, flagged values labelled
plot_outliers <- function(pd, infos, rule, flagged, var, L, method = "type7") {
  lev <- levels(pd$group); k <- length(lev)
  pd$pos <- as.integer(pd$group)
  pd$y <- pd$pos + soft_jitter(pd$row) * 0.22
  pd$flag <- pd$row %in% flagged
  bs <- do.call(rbind, lapply(seq_len(k), function(i) {
    inf <- infos[[lev[i]]]
    if (is.null(inf)) return(NULL)
    f <- rule_fences(inf, rule)
    data.frame(pos = i, q1 = inf$q1, med = inf$median, q3 = inf$q3, lo = f[1], hi = f[2])
  }))
  g <- ggplot() +
    geom_rect(data = bs, aes(xmin = q1, xmax = q3, ymin = pos - 0.33, ymax = pos + 0.33),
              fill = NA, colour = "#333333", linewidth = 0.5) +
    geom_segment(data = bs, aes(x = med, xend = med, y = pos - 0.33, yend = pos + 0.33),
                 colour = "#191919", linewidth = 1)
  fen <- bs[is.finite(bs$lo) & is.finite(bs$hi), ]
  if (nrow(fen))
    g <- g + geom_segment(data = fen, aes(x = lo, xend = lo, y = pos - 0.45, yend = pos + 0.45),
                          colour = col_flag, linetype = "dashed", linewidth = 0.7) +
      geom_segment(data = fen, aes(x = hi, xend = hi, y = pos - 0.45, yend = pos + 0.45),
                   colour = col_flag, linetype = "dashed", linewidth = 0.7)
  g <- g + geom_point(data = pd[!pd$flag, ], aes(value, y), colour = col_main, alpha = 0.6, size = 2) +
    geom_point(data = pd[pd$flag, ], aes(value, y), colour = col_flag, size = 3.2)
  nf <- sum(pd$flag)
  if (nf > 0 && nf <= 25)
    g <- g + geom_text(data = pd[pd$flag, ], aes(value, y, label = label), size = 3.3, vjust = -1,
                       colour = "#333333")
  g + scale_y_reverse(breaks = seq_len(k), labels = lev, expand = expansion(add = 0.6)) +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    labs(title = var, subtitle = sprintf(L$p_out_sub, L$rule_short[[rule]], nf), x = var, y = NULL,
         caption = if (nf > 25) L$p_many_flags else NULL) +
    base_theme + theme(panel.grid.major.y = element_blank())
}

# Histogram with the normal curve with the same mean and SD
hist_normal <- function(pd, xlab, L, title = NULL, colour = col_main, caption = NULL) {
  lev <- levels(pd$group)
  curves <- do.call(rbind, lapply(lev, function(gname) {
    v <- pd$value[pd$group == gname]
    if (length(v) < 3 || stats::sd(v) == 0) return(NULL)
    rng <- diff(range(v)); xs <- seq(min(v) - 0.1 * rng, max(v) + 0.1 * rng, length.out = 200)
    data.frame(x = xs, y = stats::dnorm(xs, mean(v), stats::sd(v)), group = gname)
  }))
  nb <- max(6, min(40, grDevices::nclass.FD(pd$value)))
  g <- ggplot(pd, aes(value)) +
    geom_histogram(aes(y = after_stat(density)), bins = nb, fill = colour, colour = "white",
                   linewidth = 0.3, alpha = 0.75)
  if (!is.null(curves)) {
    curves$group <- factor(curves$group, levels = lev)
    g <- g + geom_line(data = curves, aes(x, y), colour = "#191919", linetype = "dashed", linewidth = 0.8)
  }
  if (length(lev) > 1) g <- g + facet_wrap(~group, ncol = 1, scales = "free_y")
  g + scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(title = title, x = xlab, y = L$p_density, caption = caption) + base_theme
}

# Q-Q plot with the band of normal samples of the same size
qq_band_plot <- function(pd, L, title = NULL, colour = col_main) {
  lev <- levels(pd$group)
  parts <- lapply(lev, function(gname) {
    v <- pd$value[pd$group == gname]
    if (length(v) < 3 || stats::sd(v) == 0) return(NULL)
    q <- qq_points(v); b <- qq_band(nrow(q))
    q$lo <- b$lo; q$hi <- b$hi; q$group <- gname
    q$out <- factor(as.character(q$z < q$lo | q$z > q$hi), levels = c("FALSE", "TRUE"))
    q
  })
  qd <- do.call(rbind, parts)
  validate(need(!is.null(qd), L$msg_too_few))
  qd$group <- factor(qd$group, levels = lev)
  g <- ggplot(qd, aes(theo)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = col_band, alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, colour = col_ref, linewidth = 0.6) +
    geom_point(aes(y = z, colour = out), size = if (nrow(qd) > 500) 1.4 else 2.2, alpha = 0.85) +
    man_colour(setNames(c(colour, col_flag), c("FALSE", "TRUE")), guide = "none")
  if (length(lev) > 1) g <- g + facet_wrap(~group, ncol = 1)
  g + scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(labels = axis_labels(L$dec)) +
    labs(title = title, x = L$p_qq_x, y = L$p_qq_y) + base_theme
}

plot_shape <- function(pd, var, L) {
  n_out <- vapply(split(pd$value, pd$group), function(v) if (length(v) >= 3 && stats::sd(v) > 0) outside_band(v) else 0L,
                  integer(1))
  arrange_plots(list(hist_normal(pd, var, L, L$p_hist_title, caption = L$p_norm_caption), qq_band_plot(pd, L, L$p_qq_title)),
                nrow = 1, ncol = 2, title = var, sub = sprintf(L$p_shape_sub, nrow(pd), sum(n_out)))
}

plot_lineup <- function(ld, L) {
  qd <- ld$data
  b <- qq_band(sum(qd$panel == 1))
  bd <- do.call(rbind, lapply(1:9, function(k) data.frame(theo = b$theo, lo = b$lo, hi = b$hi, panel = k)))
  ggplot(qd, aes(theo, z)) +
    geom_ribbon(data = bd, aes(theo, ymin = lo, ymax = hi), inherit.aes = FALSE, fill = col_band, alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, colour = col_ref, linewidth = 0.5) +
    geom_point(colour = col_main, size = 1.4, alpha = 0.8) +
    facet_wrap(~panel, ncol = 3) +
    labs(title = L$p_lineup_title, subtitle = L$p_lineup_sub, x = L$p_qq_x, y = L$p_qq_y) +
    base_theme + theme(strip.text = element_text(size = 13, face = "bold"),
                       axis.text = element_blank())
}

plot_gallery <- function(L) {
  g <- gallery_data()
  ids <- names(g$shapes)
  lab <- setNames(L$gal_names[ids], ids)
  hd <- do.call(rbind, lapply(ids, function(k) data.frame(value = g$shapes[[k]], shape = lab[[k]])))
  hd$shape <- factor(hd$shape, levels = lab)
  qd <- do.call(rbind, lapply(ids, function(k) {
    q <- qq_points(g$shapes[[k]]); b <- qq_band(nrow(q)); q$lo <- b$lo; q$hi <- b$hi; q$shape <- lab[[k]]; q
  }))
  qd$shape <- factor(qd$shape, levels = lab)
  p1 <- ggplot(hd, aes(value)) +
    geom_histogram(bins = 20, fill = col_main, colour = "white", linewidth = 0.2, alpha = 0.8) +
    facet_wrap(~shape, nrow = 1, scales = "free") +
    labs(x = NULL, y = NULL) + base_theme + theme(axis.text = element_blank())
  p2 <- ggplot(qd, aes(theo)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = col_band, alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, colour = col_ref, linewidth = 0.5) +
    geom_point(aes(y = z), colour = col_main, size = 1.1, alpha = 0.8) +
    facet_wrap(~shape, nrow = 1) +
    labs(x = L$p_qq_x, y = L$p_qq_y) + base_theme + theme(axis.text = element_blank())
  nd <- do.call(rbind, lapply(names(g$normal), function(k) {
    q <- qq_points(g$normal[[k]]); b <- qq_band(nrow(q)); q$lo <- b$lo; q$hi <- b$hi
    q$size <- sprintf("n = %d", nrow(q)); q
  }))
  nd$size <- factor(nd$size, levels = unique(nd$size))
  p3 <- ggplot(nd, aes(theo)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = col_band, alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, colour = col_ref, linewidth = 0.5) +
    geom_point(aes(y = z), colour = col_main, size = 1.1, alpha = 0.7) +
    facet_wrap(~size, nrow = 1) +
    labs(title = L$p_gal_normal, x = L$p_qq_x, y = L$p_qq_y) + base_theme
  arrange_plots(list(p1, p2, p3), nrow = 3, ncol = 1, title = L$p_gal_title, sub = L$p_gal_sub,
                heights = c(0.8, 1, 1.15))
}

# Spread around a straight line: the data with the line, and the residuals against the predicted values
plot_resid <- function(ri, xv, yv, L) {
  sd <- data.frame(x = ri$x, y = ri$y)
  p1 <- ggplot(sd, aes(x, y)) +
    geom_point(colour = col_main, alpha = 0.7, size = 2.2) +
    geom_abline(intercept = ri$b[1], slope = ri$b[2], colour = "#191919", linewidth = 0.8) +
    scale_x_continuous(labels = axis_labels(L$dec)) + scale_y_continuous(labels = axis_labels(L$dec)) +
    labs(title = L$p_resid_left, x = xv, y = yv) + base_theme
  rd <- data.frame(f = ri$fitted, r = ri$resid, group = factor(L$p_all))
  names(rd) <- c("x", "y", "group")
  sm <- smooth_curves(rd)$data
  bounds <- c(mean(c(ri$ranges[[1]][2], ri$ranges[[2]][1])), mean(c(ri$ranges[[2]][2], ri$ranges[[3]][1])))
  p2 <- ggplot(rd, aes(x, y)) +
    geom_vline(xintercept = bounds, colour = "#bbbbbb", linetype = "dotted") +
    geom_hline(yintercept = 0, colour = col_ref, linewidth = 0.6) +
    geom_point(colour = col_main, alpha = 0.7, size = 2.2)
  if (!is.null(sm)) g_sm <- sm else g_sm <- NULL
  if (!is.null(g_sm)) p2 <- p2 + geom_line(data = g_sm, aes(x, y), colour = col_flag, linewidth = 1)
  p2 <- p2 + scale_x_continuous(labels = axis_labels(L$dec)) + scale_y_continuous(labels = axis_labels(L$dec)) +
    labs(title = L$p_resid_right, x = L$p_predicted, y = L$p_residual,
         caption = if (!is.null(g_sm)) L$p_resid_caption else NULL) + base_theme
  arrange_plots(list(p1, p2), nrow = 1, ncol = 2, title = sprintf(L$p_resid_title, yv, xv),
                sub = sprintf(L$p_n_pairs, ri$n))
}

# Before and after a transformation: histograms and Q-Q plots
plot_transform <- function(x, y, var, fun_label, L) {
  pa <- data.frame(value = x[!is.na(x)], group = factor(L$p_all), row = seq_len(sum(!is.na(x))))
  pb <- data.frame(value = y[!is.na(y)], group = factor(L$p_all), row = seq_len(sum(!is.na(y))))
  arrange_plots(list(hist_normal(pa, var, L, L$p_before),
                     hist_normal(pb, fun_label, L, L$p_after, colour = col_series[3]),
                     qq_band_plot(pa, L, NULL), qq_band_plot(pb, L, NULL, colour = col_series[3])),
                nrow = 2, ncol = 2, title = sprintf(L$p_tr_title, var, fun_label))
}

# ---- User interface ----------------------------------------------------------

L0 <- texts[[default_lang]]

# A text in the page that the server can replace (renderUI), e.g. after a change of language.
# It starts with the text in the opening language, so that it is visible at once (also the tab
# names in the navigation bar, which Shiny would otherwise only fill in after the first action).
html_out <- function(id, content) tags$span(id = id, class = "shiny-html-output", content)
tx <- function(key, id = paste0("t_", key)) html_out(id, L0[[key]])
# Label of a select input that the server can translate (updating the label of a select input
# from the server does not work in every version of Shiny)
lab <- function(input_id, key) html_out(paste0("lab_", input_id), L0[[key]])

title_js <- "
  Shiny.addCustomMessageHandler('set-title', function (txt) { document.title = txt; });
"

# Choices of radio buttons, as names and values
rb <- function(id, key, choices, selected, inline = FALSE) {
  radioButtons(id, L0[[key]], choiceNames = unname(L0[[choices]]), choiceValues = names(L0[[choices]]),
               selected = selected, inline = inline)
}

# A form to record a decision about values (Check values, Outliers)
decision_form <- function(p, actions, selected) {
  tagList(
    h6(class = "form-head", html_out(paste0("t_", p, "_dec_head"), L0$dec_head)),
    selectizeInput(paste0(p, "_rows"), html_out(paste0("lab_", p, "_rows"), L0$dec_rows), choices = NULL, multiple = TRUE,
                   options = list(placeholder = L0$dec_rows_ph)),
    radioButtons(paste0(p, "_action"), L0$dec_action, choiceNames = unname(L0$action_ch[actions]),
                 choiceValues = actions, selected = selected),
    conditionalPanel(sprintf("input.%s_action == 'correct'", p),
                     textInput(paste0(p, "_value"), L0$dec_value, value = "")),
    textInput(paste0(p, "_reason"), L0$dec_reason, value = ""),
    div(actionButton(paste0(p, "_add"), L0$dec_add, class = "btn-primary btn-sm")),
    uiOutput(paste0(p, "_msg"))
  )
}

ui <- page_navbar(
  title = tx("title"),
  window_title = L0$window_title,
  id = "nav",
  selected = "start",
  fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  header = tags$head(
    tags$script(HTML(title_js)),
    tags$script(HTML(scroll_js)),
    tags$style(HTML(start_css)),
    tags$style(HTML("
      .param-note { font-size: 0.88rem; color: #555; }
      .param-note p { margin-bottom: 0.3rem; }
      .input-error { font-size: 0.9rem; color: #B35806; font-weight: 600; margin: 0.3rem 0; }
      .input-ok { font-size: 0.9rem; color: #1b6e3a; font-weight: 600; margin: 0.3rem 0; }
      .sidebar .shiny-input-container { margin-bottom: 0.5rem; }
      .sidebar label, .opt-card label { font-size: 0.92rem; }
      .opt-card .shiny-input-container, .form-col .shiny-input-container { margin-bottom: 0.55rem; }
      .opt-card .control-label, .form-col .control-label { font-weight: 600; }
      .card-header { font-weight: 700; }
      .form-head { font-weight: 700; margin-top: 0.6rem; color: #2c3e50; }
      .data-status { font-size: 0.9rem; font-weight: 600; color: #2c3e50; margin-top: 0.3rem; }
      .stat-table { font-size: 0.92rem; width: auto; min-width: 50%; }
      .stat-table th { font-weight: 700; border-bottom: 2px solid #2c3e50 !important; white-space: nowrap; }
      .stat-table td:first-child { white-space: nowrap; padding-right: 1.2rem; }
      .stat-table td { padding-left: 0.7rem; }
      .table-wrap { overflow-x: auto; }
      .table-notes { font-size: 0.85rem; color: #555; margin-top: 0.4rem; }
      .table-notes p { margin-bottom: 0.25rem; }
      .var-table td { vertical-align: middle; font-size: 0.92rem; }
      .var-table .shiny-input-container { margin-bottom: 0; }
      .var-table .first-vals { color: #555; font-size: 0.85rem; }
      .lim-table td { vertical-align: middle; font-size: 0.9rem; }
      .lim-table .shiny-input-container { margin-bottom: 0; }
      .lim-table .shiny-input-container { width: 6.5rem !important; }
      .lim-table input { width: 6.5rem; padding: 0.15rem 0.4rem; height: auto; }
      .check-list { list-style: none; padding-left: 0; margin-bottom: 0.3rem; }
      .check-list li { padding: 0.25rem 0; border-bottom: 1px solid #eef0f2; font-size: 0.93rem; }
      .check-list .mark { display: inline-block; width: 1.6rem; font-weight: 700; }
      .check-list .mark-ok { color: #1b6e3a; }
      .check-list .mark-warn { color: #b35806; }
      .check-list .detail { color: #555; font-size: 0.86rem; margin-left: 1.6rem; }
      .explain p { margin-bottom: 0.4rem; }
      .explain .ex-formula { font-family: 'SFMono-Regular', Menlo, Consolas, monospace; font-size: 0.9rem;
        background: #f4f6f8; border-left: 3px solid #257de0; padding: 0.3rem 0.6rem; margin: 0.35rem 0; }
      .download-btn { margin-top: 0.4rem; margin-right: 0.4rem; }
      .lang-choice .shiny-input-container { margin: 0; width: auto; }
      .lang-choice .shiny-options-group { display: inline-flex; border: 1px solid rgba(255, 255, 255, 0.9);
        border-radius: 0.4rem; overflow: hidden; }
      .lang-choice .radio-inline, .lang-choice .form-check { margin: 0 !important; padding: 0;
        cursor: pointer; }
      .lang-choice input[type=radio] { position: absolute; opacity: 0; width: 0; height: 0; margin: 0; }
      .lang-choice input[type=radio] + span, .lang-choice input[type=radio] + label {
        display: inline-block; padding: 0.2rem 0.7rem; margin: 0; color: #fff !important;
        font-weight: 600; font-size: 0.9rem; cursor: pointer; }
      .lang-choice input[type=radio]:checked + span, .lang-choice input[type=radio]:checked + label {
        background-color: #fff; color: #2C3E50 !important; }
      .lang-choice input[type=radio]:focus-visible + span,
      .lang-choice input[type=radio]:focus-visible + label { outline: 2px solid #fff; outline-offset: -4px; }
      .plot-notes { font-size: 0.9rem; color: #444; margin-top: 0.6rem; }
      .plot-notes p { margin-bottom: 0.3rem; }
      .table-warn { font-size: 0.88rem; color: #8a4b00; background: #fff4e5; border-left: 3px solid #f2a600;
        padding: 0.35rem 0.6rem; margin-top: 0.5rem; }
      .table-warn p { margin-bottom: 0.25rem; }
      .table-info { font-size: 0.9rem; color: #0e3d7e; background: #eef5fd; border-left: 3px solid #257de0;
        padding: 0.4rem 0.7rem; margin-top: 0.5rem; }
      .table-info p { margin-bottom: 0.3rem; }
      .example-info { font-size: 0.88rem; color: #444; margin-bottom: 0.4rem; }
      .example-info p { margin-bottom: 0.3rem; }
      .methods-text { background: #f8f9fa; border: 1px solid #e3e6ea; padding: 0.7rem 0.9rem; font-size: 0.93rem; }
      .accordion-button { font-weight: 600; }
      .lineup-guess .shiny-options-group { display: flex; gap: 0.2rem 0.9rem; flex-wrap: wrap; }
      .acc-gap { margin-top: 1rem; }
      .ol-table td.flag { color: #b84a0a; font-weight: 700; }
      .ol-table td.flag-mild { color: #b84a0a; font-weight: 400; }
      .ol-table .sel { background-color: #eef5fd; }
      .ol-table th { white-space: normal !important; vertical-align: bottom; max-width: 11rem; }
    "))
  ),

  sidebar = sidebar(
    width = 300,
    h5(tx("h_data")),
    radioButtons("source", L0$source, choiceNames = c(L0$src_upload, L0$src_example),
                 choiceValues = c("upload", "example"), selected = "example"),
    conditionalPanel(
      "input.source == 'upload'",
      fileInput("file", label = tx("file"), accept = c(".csv", ".txt", ".tsv"),
                buttonLabel = tx("browse"), placeholder = "..."),
      uiOutput("note_upload")
    ),
    conditionalPanel(
      "input.source == 'example'",
      selectInput("example", tx("example"), choices = setNames(example_ids, L0$ex_title[example_ids]),
                  selected = "groups"),
      uiOutput("example_info")
    ),
    textInput("missing_code", L0$missing_code, value = ""),
    div(class = "param-note", tx("note_missing")),
    uiOutput("data_status"),
    hr(),
    h5(tx("h_settings")),
    numericInput("decimals", L0$decimals, value = 2, min = 0, max = 6, step = 1),
    input_switch("apply_log", L0$apply_log, value = TRUE),
    div(class = "param-note", tx("note_apply"))
  ),

  # ---- Start ----
  nav_panel(
    title = tx("tab_start"), value = "start",
    card(uiOutput("start_page"))
  ),

  # ---- Data ----
  nav_panel(
    title = tx("tab_data"), value = "data",
    card(card_header(tx("card_vars")), uiOutput("var_table")),
    card(card_header(tx("card_preview")), uiOutput("preview"))
  ),

  # ---- Check values ----
  nav_panel(
    title = tx("tab_check"), value = "check",
    card(card_header(tx("card_ck_summary")), uiOutput("ck_summary")),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header(tx("card_limits")), uiOutput("ck_limits"), div(class = "param-note", tx("note_limits"))),
      card(card_header(tx("card_dups")),
           selectInput("ck_id", lab("ck_id", "ck_id"), choices = NULL),
           div(class = "param-note", tx("note_id")),
           uiOutput("ck_dups"),
           conditionalPanel("output.has_dups",
                            div(class = "form-col",
                                textInput("ck_dup_reason", L0$dec_reason, value = ""),
                                div(actionButton("ck_dup_btn", L0$ck_dup_btn, class = "btn-primary btn-sm")),
                                uiOutput("ck_dup_msg"))))
    ),
    conditionalPanel(
      "output.has_mixed",
      card(card_header(tx("card_mixed")),
           uiOutput("ck_mixed"),
           div(class = "form-col",
               layout_columns(col_widths = c(4, 5, 3),
                              selectInput("ck_mix_var", lab("ck_mix_var", "ck_mix_var"), choices = NULL),
                              textInput("ck_mix_reason", L0$dec_reason, value = ""),
                              div(style = "padding-top: 1.9rem;",
                                  actionButton("ck_mix_btn", L0$ck_mix_btn, class = "btn-primary btn-sm"))),
               uiOutput("ck_mix_msg")))
    ),
    card(card_header(tx("card_flags")), uiOutput("ck_flags"), uiOutput("ck_download_ui")),
    card(card_header(tx("card_ck_one")),
         layout_columns(
           col_widths = c(4, 8),
           div(class = "form-col",
               selectInput("ck_var", lab("ck_var", "ck_var"), choices = NULL),
               decision_form("ck", c("correct", "exclude", "keep"), "correct")),
           div(plotOutput("ck_plot", height = "300px"), uiOutput("ck_plot_note"))
         ))
  ),

  # ---- Missing values ----
  nav_panel(
    title = tx("tab_missing"), value = "missing",
    layout_columns(
      col_widths = c(5, 7),
      card(card_header(tx("card_mi_vars")), plotOutput("mi_bars", height = "auto"), uiOutput("mi_table")),
      card(card_header(tx("card_mi_map")), plotOutput("mi_map", height = "380px"), uiOutput("mi_patterns"))
    ),
    card(card_header(tx("card_mi_cc")), uiOutput("mi_cc")),
    card(card_header(tx("card_mi_rel")),
         layout_columns(
           col_widths = c(3, 9),
           div(class = "form-col",
               selectInput("mi_y", lab("mi_y", "mi_y"), choices = NULL),
               selectInput("mi_x", lab("mi_x", "mi_x"), choices = NULL),
               div(class = "param-note", tx("note_mi_rel"))),
           div(plotOutput("mi_cmp", height = "auto"), uiOutput("mi_cmp_table"))
         )),
    card(card_header(tx("card_mi_imp")),
         layout_columns(
           col_widths = c(7, 5),
           plotOutput("mi_imp_plot", height = "420px"),
           div(uiOutput("mi_imp_table"))
         )),
    accordion(id = "mi_acc", open = FALSE,
              accordion_panel(title = tx("mi_explain_head"), value = "mi_explain",
                              div(class = "explain", uiOutput("mi_explain"))))
  ),

  # ---- Outliers ----
  nav_panel(
    title = tx("tab_outliers"), value = "outliers",
    layout_columns(
      col_widths = c(3, 9),
      card(class = "opt-card", card_header(tx("card_options", "t_opts_ol")),
           selectInput("ol_var", lab("ol_var", "var"), choices = NULL),
           selectInput("ol_split", lab("ol_split", "split"), choices = NULL),
           rb("ol_rule", "ol_rule", "rule_ch", "tukey"),
           uiOutput("ol_rule_note"),
           decision_form("ol", c("correct", "exclude", "winsor", "keep"), "exclude")),
      div(
        card(card_header(tx("card_ol_plot")), plotOutput("ol_plot", height = "auto"), uiOutput("ol_plot_note")),
        card(card_header(tx("card_ol_table")), uiOutput("ol_table")),
        card(card_header(tx("card_whatif")), uiOutput("ol_whatif")),
        accordion(id = "ol_acc", open = FALSE,
                  accordion_panel(title = tx("ol_explain_head"), value = "ol_explain",
                                  div(class = "explain", uiOutput("ol_explain"))),
                  accordion_panel(title = tx("ol_handle_head"), value = "ol_handle",
                                  div(class = "explain", uiOutput("ol_handle"))))
      )
    )
  ),

  # ---- Shape ----
  nav_panel(
    title = tx("tab_shape"), value = "shape",
    layout_columns(
      col_widths = c(3, 9),
      card(class = "opt-card", card_header(tx("card_options", "t_opts_sh")),
           selectInput("sh_var", lab("sh_var", "var"), choices = NULL),
           selectInput("sh_split", lab("sh_split", "split"), choices = NULL),
           div(class = "param-note", tx("note_shape"))),
      div(
        card(card_header(tx("card_sh_plot")), plotOutput("sh_plot", height = "auto"), uiOutput("sh_numbers"),
             uiOutput("sh_norm")),
        accordion(id = "sh_acc", open = FALSE,
                  accordion_panel(title = tx("sh_normal_head"), value = "sh_normal",
                                  div(class = "explain", uiOutput("sh_normal"))),
                  accordion_panel(title = tx("sh_read_head"), value = "sh_read",
                                  div(class = "explain", uiOutput("sh_read")),
                                  plotOutput("sh_gallery", height = "620px")),
                  accordion_panel(title = tx("sh_why_head"), value = "sh_why",
                                  div(class = "explain", uiOutput("sh_why"))),
                  accordion_panel(title = tx("sh_assume_head"), value = "sh_assume",
                                  div(class = "explain", uiOutput("sh_assume")))),
        div(class = "acc-gap"),
        card(card_header(tx("card_lineup")),
             div(class = "param-note", tx("note_lineup")),
             div(actionButton("sh_new", L0$sh_new, class = "btn-outline-primary btn-sm")),
             plotOutput("sh_lineup", height = "560px"),
             div(class = "lineup-guess",
                 radioButtons("sh_guess", L0$sh_guess, choices = as.character(1:9), selected = character(0),
                              inline = TRUE)),
             div(actionButton("sh_show", L0$sh_show, class = "btn-primary btn-sm")),
             uiOutput("sh_answer"))
      )
    )
  ),

  # ---- Spread ----
  nav_panel(
    title = tx("tab_spread"), value = "spread",
    card(card_header(tx("card_sp_groups")),
         layout_columns(
           col_widths = c(3, 9),
           div(class = "form-col",
               selectInput("sp_var", lab("sp_var", "var"), choices = NULL),
               selectInput("sp_group", lab("sp_group", "group"), choices = NULL),
               div(class = "param-note", tx("note_sp_groups"))),
           div(plotOutput("sp_plot", height = "auto"), uiOutput("sp_table"))
         )),
    card(card_header(tx("card_sp_line")),
         layout_columns(
           col_widths = c(3, 9),
           div(class = "form-col",
               selectInput("sp_x", lab("sp_x", "sp_x"), choices = NULL),
               selectInput("sp_y", lab("sp_y", "sp_y"), choices = NULL),
               div(class = "param-note", tx("note_sp_line"))),
           div(plotOutput("sp_resid", height = "400px"), uiOutput("sp_resid_table"))
         ))
  ),

  # ---- Transform ----
  nav_panel(
    title = tx("tab_transform"), value = "transform",
    layout_columns(
      col_widths = c(3, 9),
      card(class = "opt-card", card_header(tx("card_options", "t_opts_tr")),
           selectInput("tr_var", lab("tr_var", "var"), choices = NULL),
           rb("tr_fun", "tr_fun", "fun_ch", "ln"),
           uiOutput("tr_shift_note"),
           h6(class = "form-head", tx("tr_add_head")),
           textInput("tr_reason", L0$dec_reason, value = ""),
           div(actionButton("tr_add", L0$tr_add, class = "btn-primary btn-sm")),
           uiOutput("tr_msg")),
      card(card_header(tx("card_tr_plot")), plotOutput("tr_plot", height = "560px"),
           uiOutput("tr_table"), uiOutput("tr_notes"))
    )
  ),

  # ---- Report ----
  nav_panel(
    title = tx("tab_report"), value = "report",
    card(card_header(tx("card_log")), uiOutput("rp_log"),
         div(actionButton("rp_undo", L0$rp_undo, class = "btn-outline-secondary btn-sm"),
             actionButton("rp_clear", L0$rp_clear, class = "btn-outline-danger btn-sm"))),
    card(card_header(tx("card_before_after")), uiOutput("rp_compare")),
    card(card_header(tx("card_methods")), uiOutput("rp_methods")),
    card(card_header(tx("card_downloads")),
         div(uiOutput("rp_download_ui")),
         div(class = "param-note", tx("note_downloads")))
  ),

  nav_spacer(),
  nav_item(
    div(class = "lang-choice",
        radioButtons("lang", NULL, choices = c("EN" = "en", "NL" = "nl"),
                     selected = default_lang, inline = TRUE))
  )
)

# ---- Server ------------------------------------------------------------------

server <- function(input, output, session) {

  # ---- Language ----

  L <- reactive({
    lang <- input$lang
    if (is.null(lang) || !lang %in% names(texts)) lang <- default_lang
    texts[[lang]]
  })

  static_texts <- c("title", "tab_start", "tab_data", "tab_check", "tab_missing", "tab_outliers", "tab_shape",
                    "tab_spread", "tab_transform", "tab_report", "h_data", "file", "browse", "example",
                    "note_missing", "h_settings", "note_apply", "card_vars", "card_preview",
                    "card_ck_summary", "card_limits", "note_limits", "card_dups", "note_id", "card_mixed",
                    "card_flags", "card_ck_one", "card_mi_vars", "card_mi_map", "card_mi_cc", "card_mi_rel",
                    "note_mi_rel", "card_mi_imp", "mi_explain_head", "card_ol_plot", "card_ol_table",
                    "card_whatif", "ol_explain_head", "ol_handle_head", "note_shape", "card_sh_plot",
                    "sh_normal_head", "sh_read_head", "sh_why_head", "sh_assume_head", "card_lineup", "note_lineup",
                    "card_sp_groups", "note_sp_groups", "card_sp_line", "note_sp_line", "tr_add_head",
                    "card_tr_plot", "card_log", "card_before_after", "card_methods", "card_downloads",
                    "note_downloads")
  lapply(static_texts, function(k) {
    output[[paste0("t_", k)]] <- renderUI(L()[[k]])
  })
  for (id in c("t_opts_ol", "t_opts_sh", "t_opts_tr")) local({
    id <- id
    output[[id]] <- renderUI(L()$card_options)
  })
  for (id in c("t_ck_dec_head", "t_ol_dec_head")) local({
    id <- id
    output[[id]] <- renderUI(L()$dec_head)
  })
  sel_labels <- c(ck_id = "ck_id", ck_mix_var = "ck_mix_var", ck_var = "ck_var", mi_y = "mi_y", mi_x = "mi_x",
                  ol_var = "var", ol_split = "split", sh_var = "var", sh_split = "split", sp_var = "var",
                  sp_group = "group", sp_x = "sp_x", sp_y = "sp_y", tr_var = "var", ck_rows = "dec_rows",
                  ol_rows = "dec_rows")
  for (id in names(sel_labels)) local({
    id <- id
    output[[paste0("lab_", id)]] <- renderUI(L()[[sel_labels[[id]]]])
  })
  output$start_page <- renderUI(start_page(L()))
  observeEvent(input$go_tab, nav_select("nav", input$go_tab))
  output$note_upload <- renderUI(div(class = "param-note", lapply(L()$note_upload, p)))

  observeEvent(L(), {
    l <- L()
    session$sendCustomMessage("set-title", l$window_title)
    updateRadioButtons(session, "source", label = l$source,
                       choiceNames = c(l$src_upload, l$src_example),
                       choiceValues = c("upload", "example"), selected = input$source)
    updateSelectInput(session, "example",
                      choices = setNames(example_ids, l$ex_title[example_ids]), selected = input$example)
    updateTextInput(session, "missing_code", label = l$missing_code)
    updateNumericInput(session, "decimals", label = l$decimals)
    update_switch("apply_log", label = l$apply_log, session = session)
    updateRadioButtons(session, "ol_rule", label = l$ol_rule, choiceNames = unname(l$rule_ch),
                       choiceValues = names(l$rule_ch), selected = input$ol_rule)
    updateRadioButtons(session, "tr_fun", label = l$tr_fun, choiceNames = unname(l$fun_ch),
                       choiceValues = names(l$fun_ch), selected = input$tr_fun)
    updateRadioButtons(session, "ck_action", label = l$dec_action,
                       choiceNames = unname(l$action_ch[c("correct", "exclude", "keep")]),
                       choiceValues = c("correct", "exclude", "keep"), selected = input$ck_action)
    updateRadioButtons(session, "ol_action", label = l$dec_action,
                       choiceNames = unname(l$action_ch[c("correct", "exclude", "winsor", "keep")]),
                       choiceValues = c("correct", "exclude", "winsor", "keep"), selected = input$ol_action)
    for (px in c("ck", "ol")) {
      updateTextInput(session, paste0(px, "_value"), label = l$dec_value)
      updateTextInput(session, paste0(px, "_reason"), label = l$dec_reason)
      updateActionButton(session, paste0(px, "_add"), label = l$dec_add)
    }
    for (id in c("ck_dup_reason", "ck_mix_reason", "tr_reason")) updateTextInput(session, id, label = l$dec_reason)
    updateActionButton(session, "ck_dup_btn", label = l$ck_dup_btn)
    updateActionButton(session, "ck_mix_btn", label = l$ck_mix_btn)
    updateActionButton(session, "tr_add", label = l$tr_add)
    updateActionButton(session, "sh_new", label = l$sh_new)
    updateActionButton(session, "sh_show", label = l$sh_show)
    updateRadioButtons(session, "sh_guess", label = l$sh_guess)
    updateActionButton(session, "rp_undo", label = l$rp_undo)
    updateActionButton(session, "rp_clear", label = l$rp_clear)
  }, ignoreInit = TRUE)

  dec_n <- reactive({
    d <- input$decimals
    if (is.null(d) || is.na(d)) 2 else max(0, min(6, round(d)))
  })
  qmethod <- reactive("type7")   # quartiles: interpolation (as in most statistics software)
  applied <- reactive(isTRUE(input$apply_log))
  f_n <- function(x) fmt_fixed(x, dec_n(), L()$dec)

  # ---- Data ----

  upload <- reactiveVal(NULL)
  observe({
    f <- input$file
    req(f)
    upload(read_data_file(f$datapath))
  })
  missing_codes <- debounce(reactive(parse_codes(input$missing_code)), 700)

  example_id <- reactive({
    e <- input$example
    if (is.null(e) || !e %in% example_ids) "groups" else e
  })

  raw <- reactive({
    src <- input$source %||% "example"
    if (src == "example") return(c(list(ok = TRUE), make_example(example_id(), L())))
    u <- upload()
    if (is.null(u)) list(ok = FALSE, code = "msg_no_data") else u
  })

  data_msg <- function(r, l) if (isTRUE(r$ok)) NULL else l[[r$code]]

  # New data: the log and the choices start again. The same example in another language is not new
  # data: then everything is kept (decisions refer to column and row numbers).
  ver <- reactiveVal(0)
  prev_raw <- reactiveVal(NULL)
  observeEvent(raw(), {
    r <- raw()
    old <- isolate(prev_raw())
    key <- if (identical(isolate(input$source), "example")) isolate(example_id()) else NA
    prev_raw(c(r, list(key = key)))
    same <- isTRUE(r$ok) && !is.null(old) && isTRUE(old$ok) && !is.na(key) && identical(old$key, key)
    if (!same) ver(isolate(ver()) + 1)
  }, priority = 100)

  dlog <- reactiveVal(list())        # the log of decisions
  struct_ctr <- reactiveVal(0)       # changes when columns are converted or added
  observeEvent(ver(), {
    dlog(list())
    struct_ctr(isolate(struct_ctr()) + 1)
  }, priority = 90)

  data0 <- reactive({
    r <- raw()
    req(isTRUE(r$ok))
    apply_missing(r$data, missing_codes())
  })

  work <- reactive({
    d0 <- data0()
    if (applied() && length(dlog())) apply_log(d0, dlog()) else list(data = d0, keep = rep(TRUE, nrow(d0)))
  })

  converted_cols <- reactive({
    if (!applied()) return(integer(0))
    unique(unlist(lapply(dlog(), function(a) if (a$type == "convert") a$col)))
  })

  skey <- reactive(paste0(ver(), "_", if (applied()) struct_ctr() else "off"))

  detected <- reactive({
    r <- raw(); d0 <- data0(); w <- work()$data; n0 <- ncol(d0); conv <- converted_cols()
    lv <- vapply(seq_along(w), function(j) {
      if (j > n0) return("scale")
      if (j %in% conv) return(detect_level(w[[j]]))
      nm <- names(w)[j]
      if (!is.null(r$levels) && nm %in% names(r$levels)) return(r$levels[[nm]])
      detect_level(d0[[j]])
    }, character(1))
    setNames(lv, names(w))
  })

  cur_levels <- reactive({
    lv <- detected(); w <- work()$data; k <- skey()
    for (i in seq_along(lv)) {
      x <- input[[paste0("lvl_", k, "_", i)]]
      if (!is.null(x) && x %in% names(L0$lev)) lv[i] <- x
    }
    txt <- !vapply(w, is.numeric, logical(1))
    lv[txt & lv == "scale"] <- "nominal"
    lv
  })

  # The data for the analyses: removed rows left out (with their original row numbers), categories
  # as factors
  dat <- reactive({
    r <- raw()
    validate(need(isTRUE(r$ok), data_msg(r, L())))
    w <- work(); lv <- cur_levels(); ord <- r$orders %||% list()
    d <- w$data[w$keep, , drop = FALSE]
    cats <- list()
    for (nm in names(d)) {
      if (!lv[[nm]] %in% c("nominal", "ordinal")) next
      x <- d[[nm]]
      nat <- natural_levels(x)
      o <- ord[[nm]]
      o <- if (!is.null(o) && all(nat %in% o)) o[o %in% nat] else nat
      cats[[nm]] <- factor(as.character(x), levels = o)
    }
    list(data = d, rows = which(w$keep), levels = lv, cats = cats)
  })

  num_vars <- function(dd) names(dd$data)[dd$levels %in% c("scale", "ordinal") &
                                            vapply(dd$data, is.numeric, logical(1))]
  group_vars <- function(dd) {
    if (length(dd$cats) == 0) return(character(0))
    k <- vapply(dd$cats, nlevels, integer(1))
    names(dd$cats)[k >= 2 & k <= max_groups]
  }
  valid_split <- function(dd, s) if (!is.null(s) && s %in% group_vars(dd)) s else NULL

  output$data_status <- renderUI({
    r <- raw()
    if (!isTRUE(r$ok)) {
      if (identical(r$code, "msg_no_data")) return(NULL)
      return(div(class = "input-error", data_msg(r, L())))
    }
    w <- work()
    div(class = "data-status",
        sprintf(L()$status, nrow(r$data), ncol(r$data)),
        if (sum(!w$keep) > 0) div(sprintf(L()$status_removed, sum(!w$keep))))
  })

  # ---- Example data: description and download ----

  output$example_info <- renderUI({
    l <- L(); id <- example_id()
    tagList(
      div(class = "example-info", p(l$ex_info[[id]]), p(tags$em(l$note_example))),
      downloadButton("download_example", l$download_example, class = "btn-outline-primary btn-sm")
    )
  })
  write_csv_lang <- function(d, file) {
    if (L()$dec == ",") utils::write.csv2(d, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    else utils::write.csv(d, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  output$download_example <- downloadHandler(
    filename = function() sprintf(L()$file_example, L()$ex_slug[[example_id()]]),
    content = function(file) write_csv_lang(make_example(example_id(), L())$data, file),
    contentType = "text/csv"
  )

  # ---- Central update of the choices of variables ----
  # New data: standard choices. The same data in another language: the chosen variables are
  # translated by position. Otherwise the choices are kept.

  sel_prev <- reactiveVal(NULL)
  observe({
    l <- L()
    dd <- tryCatch(dat(), error = function(e) NULL)
    ids <- c(ck_var = "ck_var", ck_id = "ck_id", ol_var = "var", ol_split = "split", sh_var = "var",
             sh_split = "split", sp_var = "var", sp_group = "group", sp_x = "sp_x", sp_y = "sp_y",
             tr_var = "var", mi_y = "mi_y", mi_x = "mi_x")
    if (is.null(dd)) return()
    v <- ver(); nm <- names(dd$data); nv <- num_vars(dd); gv <- group_vars(dd)
    prev <- isolate(sel_prev())
    fresh <- is.null(prev) || prev$ver != v
    nmap <- if (!fresh && length(prev$names) == length(nm) && !identical(prev$names, nm))
      setNames(nm, prev$names) else NULL
    sel_prev(list(ver = v, names = nm))
    pick <- function(id, vals, default) {
      cur <- isolate(input[[id]])
      if (fresh || is.null(cur) || !length(cur) || !nzchar(cur)) return(default)
      if (!is.null(nmap) && cur %in% names(nmap)) cur <- nmap[[cur]]
      if (cur %in% vals) cur else default
    }
    upd <- function(id, choices, default) {
      updateSelectInput(session, id, choices = choices,
                        selected = pick(id, unname(choices), default))
    }
    none <- setNames(".none", l$none)
    numc <- setNames(nv, nv)
    d1 <- if (length(nv)) nv[1] else ""
    d2 <- if (length(nv) > 1) nv[2] else d1
    idv <- nm[dd$levels == "identifier"]
    upd("ck_var", numc, d1)
    upd("ck_id", c(none, setNames(nm, nm)), if (length(idv)) idv[1] else ".none")
    upd("ol_var", numc, d1)
    upd("ol_split", c(none, setNames(gv, gv)), ".none")
    upd("sh_var", numc, d1)
    upd("sh_split", c(none, setNames(gv, gv)), ".none")
    upd("sp_var", numc, d1)
    upd("sp_group", setNames(gv, gv), if (length(gv)) gv[1] else "")
    upd("sp_x", numc, d1)
    upd("sp_y", numc, d2)
    upd("tr_var", numc, d1)
    nonid <- nm[dd$levels != "identifier"]
    mv <- nonid[vapply(dd$data[nonid], function(x) any(is.na(x)), logical(1))]
    ych <- if (length(mv)) mv else nonid
    y0 <- pick("mi_y", ych, ych[1])
    upd("mi_y", setNames(ych, ych), ych[1])
    xch <- setdiff(nonid, character(0))
    xdef <- setdiff(intersect(nv, nonid), y0)
    upd("mi_x", setNames(xch, xch), if (length(xdef)) xdef[1] else setdiff(xch, y0)[1] %||% "")
  })

  # ---- Data tab ----

  output$var_table <- renderUI({
    l <- L(); r <- raw()
    validate(need(isTRUE(r$ok), data_msg(r, l)))
    w <- work()$data; k <- skey(); lv <- isolate(cur_levels())
    n0 <- ncol(data0())
    rows <- lapply(seq_along(w), function(i) {
      x <- w[[i]]
      ch <- names(l$lev)
      if (!is.numeric(x)) ch <- setdiff(ch, "scale")
      first <- utils::head(x[!is.na(x)], 4)
      first <- if (is.numeric(first)) fmt_short(first, l$dec) else as.character(first)
      tags$tr(
        tags$td(tags$b(names(w)[i]), if (i > n0) tags$span(class = "first-vals", paste0(" (", l$new_var, ")"))),
        tags$td(selectInput(paste0("lvl_", k, "_", i), NULL, choices = setNames(ch, l$lev[ch]),
                            selected = lv[[i]], width = "230px")),
        tags$td(class = "text-end", length(unique(x[!is.na(x)]))),
        tags$td(class = "text-end", sum(is.na(x))),
        tags$td(class = "first-vals", paste(first, collapse = "; "))
      )
    })
    tagList(
      div(class = "table-wrap",
          tags$table(class = "table table-sm var-table",
                     tags$thead(tags$tr(tags$th(l$col_var), tags$th(l$col_level),
                                        tags$th(class = "text-end", l$col_distinct),
                                        tags$th(class = "text-end", l$col_missing), tags$th(l$col_first))),
                     tags$tbody(rows))),
      div(class = "param-note", lapply(l$notes_levels, p))
    )
  })

  output$preview <- renderUI({
    l <- L(); dd <- dat()
    d <- utils::head(dd$data, max_preview)
    show <- data.frame(dd$rows[seq_len(nrow(d))], check.names = FALSE)
    names(show) <- l$col_row
    for (nm in names(d)) {
      x <- d[[nm]]
      show[[nm]] <- if (is.numeric(x)) fmt_short(x, l$dec) else ifelse(is.na(x), "–", as.character(x))
    }
    tagList(
      div(class = "table-wrap", html_table(show, right = which(c(TRUE, vapply(d, is.numeric, logical(1)))),
                                           class = "table table-sm table-striped stat-table")),
      div(class = "param-note", sprintf(l$preview_note, nrow(d), nrow(dd$data)))
    )
  })

  # ---- Check values ----

  limit_default <- function(j, w) {
    r <- raw()
    lim <- r$limits[[names(w)[j]]]
    if (is.null(lim)) c(NA_real_, NA_real_) else lim
  }
  lim_cols <- reactive({
    dd <- dat(); w <- work()$data
    which(vapply(w, is.numeric, logical(1)) & names(w) %in% num_vars(dd))
  })
  limits <- reactive({
    w <- work()$data; v <- ver(); out <- list()
    for (j in lim_cols()) {
      lo <- input[[paste0("lim_lo_", v, "_", j)]]; hi <- input[[paste0("lim_hi_", v, "_", j)]]
      def <- limit_default(j, w)
      out[[as.character(j)]] <- c(if (is.null(lo)) def[1] else parse_num(lo),
                                  if (is.null(hi)) def[2] else parse_num(hi))
    }
    out
  })

  output$ck_limits <- renderUI({
    l <- L(); w <- work()$data; v <- ver(); cols <- lim_cols(); dd <- dat()
    if (length(cols) == 0) return(p(class = "param-note", l$msg_no_numeric))
    rows <- lapply(cols, function(j) {
      x <- dd$data[[j]]
      def <- limit_default(j, w)
      val <- function(side, k) {
        cur <- isolate(input[[paste0("lim_", side, "_", v, "_", j)]])
        if (!is.null(cur)) cur else if (is.na(def[k])) "" else fmt_short(def[k], l$dec)
      }
      tags$tr(
        tags$td(tags$b(names(w)[j])),
        tags$td(class = "text-end", fmt_short(suppressWarnings(min(x, na.rm = TRUE)), l$dec)),
        tags$td(class = "text-end", fmt_short(suppressWarnings(max(x, na.rm = TRUE)), l$dec)),
        tags$td(textInput(paste0("lim_lo_", v, "_", j), NULL, value = val("lo", 1))),
        tags$td(textInput(paste0("lim_hi_", v, "_", j), NULL, value = val("hi", 2)))
      )
    })
    div(class = "table-wrap",
        tags$table(class = "table table-sm lim-table",
                   tags$thead(tags$tr(tags$th(l$col_var), tags$th(class = "text-end", l$col_min),
                                      tags$th(class = "text-end", l$col_max), tags$th(l$col_lower),
                                      tags$th(l$col_upper))),
                   tags$tbody(rows)))
  })

  id_var <- reactive({
    dd <- dat(); v <- input$ck_id
    if (!is.null(v) && v %in% names(dd$data)) v else NULL
  })

  # All checks on the data as they are now
  checks <- reactive({
    dd <- dat(); l <- L(); d <- dd$data; rows <- dd$rows
    w <- work()$data
    idv <- id_var()
    idval <- function(r) if (is.null(idv)) rep("", length(r)) else as.character(d[[idv]][match(r, rows)])
    fl <- list()
    add <- function(r, var, value, problem) {
      if (length(r) == 0) return()
      fl[[length(fl) + 1]] <<- data.frame(row = r, id = idval(r), var = var, value = value,
                                          problem = problem, stringsAsFactors = FALSE)
    }
    # text in a number column
    mixed <- mixed_columns(d)
    for (m in mixed) add(rows[m$rows], names(d)[m$col], m$values, l$prob_mixed)
    # possible codes for missing values
    sv <- suspect_values(d[, names(d) %in% num_vars(dd), drop = FALSE])
    codes <- list()
    if (!is.null(sv)) for (i in seq_len(nrow(sv))) {
      r <- which(d[[sv$var[i]]] == sv$value[i])
      add(rows[r], sv$var[i], fmt_short(sv$value[i], l$dec), l$prob_code)
      codes[[length(codes) + 1]] <- sv[i, ]
    }
    # outside the plausible limits
    lims <- limits(); n_lim <- 0; lim_vars <- character(0)
    for (key in names(lims)) {
      j <- as.integer(key); lim <- lims[[key]]
      r <- outside_rows(d[[j]], lim)
      if (!is.null(sv)) r <- r[!d[[j]][r] %in% sv$value[sv$var == names(d)[j]]]   # codes are reported above
      if (length(r)) {
        txt <- sprintf(l$prob_limit, if (is.na(lim[1])) "–" else fmt_short(lim[1], l$dec),
                       if (is.na(lim[2])) "–" else fmt_short(lim[2], l$dec))
        add(rows[r], names(d)[j], fmt_short(d[[j]][r], l$dec), txt)
        n_lim <- n_lim + length(r); lim_vars <- c(lim_vars, names(d)[j])
      }
    }
    n_lim_set <- sum(vapply(lims, function(x) any(!is.na(x)), logical(1)))
    # duplicates
    dr <- dup_rows(d)
    if (nrow(dr)) add(rows[dr$row], "", "", sprintf(l$prob_dup_row, rows[dr$copy_of]))
    di <- if (!is.null(idv)) dup_ids(d[[idv]], d) else list()
    di_diff <- Filter(function(z) !z$same, di)
    for (z in di_diff) add(rows[z$rows], idv, z$id, sprintf(l$prob_dup_id, paste(rows[z$rows], collapse = ", ")))
    # variables with one value; rows without any value
    nonid <- names(d)[dd$levels != "identifier"]
    const <- nonid[vapply(d[nonid], function(x) length(unique(x[!is.na(x)])) <= 1, logical(1))]
    empty <- rows[rowSums(!is.na(d)) == 0]
    if (length(empty)) add(empty, "", "", l$prob_empty)
    flags <- if (length(fl)) do.call(rbind, fl) else
      data.frame(row = integer(0), id = character(0), var = character(0), value = character(0), problem = character(0))
    flags <- flags[order(flags$row), , drop = FALSE]
    list(flags = flags, mixed = mixed, codes = codes, n_lim = n_lim, lim_vars = unique(lim_vars),
         n_lim_set = n_lim_set, dups = dr, dup_ids = di, dup_ids_diff = di_diff, const = const,
         empty = empty, idv = idv, rows = rows, d = d)
  })

  output$ck_summary <- renderUI({
    l <- L(); ck <- checks(); dd <- dat()
    item <- function(ok, text, detail = NULL) {
      tags$li(tags$span(class = paste("mark", if (ok) "mark-ok" else "mark-warn"), if (ok) "✓" else "!"),
              text, if (!is.null(detail)) div(class = "detail", detail))
    }
    mixed_detail <- if (length(ck$mixed)) paste(vapply(ck$mixed, function(m)
      sprintf("%s: %s", names(ck$d)[m$col], paste(utils::head(unique(m$values), 4), collapse = "; ")), character(1)),
      collapse = " | ")
    code_detail <- if (length(ck$codes)) paste(vapply(ck$codes, function(z)
      sprintf(l$ck_code_detail, z$var, fmt_short(z$value, l$dec), z$n), character(1)), collapse = " | ")
    tagList(
      tags$ul(class = "check-list",
        item(length(ck$mixed) == 0, sprintf(l$ck_i_mixed, length(ck$mixed)), mixed_detail),
        item(length(ck$codes) == 0, sprintf(l$ck_i_codes, length(ck$codes)), code_detail),
        item(ck$n_lim == 0, if (ck$n_lim_set == 0) l$ck_i_nolim else sprintf(l$ck_i_limits, ck$n_lim, ck$n_lim_set),
             if (length(ck$lim_vars)) paste(ck$lim_vars, collapse = ", ")),
        item(nrow(ck$dups) == 0, sprintf(l$ck_i_dups, nrow(ck$dups))),
        item(length(ck$dup_ids_diff) == 0,
             if (is.null(ck$idv)) l$ck_i_noid else sprintf(l$ck_i_ids, length(ck$dup_ids), length(ck$dup_ids_diff), ck$idv)),
        item(length(ck$const) == 0, sprintf(l$ck_i_const, length(ck$const)),
             if (length(ck$const)) paste(ck$const, collapse = ", ")),
        item(length(ck$empty) == 0, sprintf(l$ck_i_empty, length(ck$empty)))
      ),
      div(class = "param-note", l$ck_summary_note)
    )
  })

  output$has_dups <- reactive({
    ck <- tryCatch(checks(), error = function(e) NULL)
    !is.null(ck) && (nrow(ck$dups) > 0 || length(ck$dup_ids_diff) > 0)
  })
  output$has_mixed <- reactive({
    ck <- tryCatch(checks(), error = function(e) NULL)
    !is.null(ck) && length(ck$mixed) > 0
  })
  outputOptions(output, "has_dups", suspendWhenHidden = FALSE)
  outputOptions(output, "has_mixed", suspendWhenHidden = FALSE)

  output$ck_dups <- renderUI({
    l <- L(); ck <- checks()
    out <- list()
    if (nrow(ck$dups)) out <- c(out, list(p(tags$b(l$ck_copies)),
      tags$ul(lapply(seq_len(nrow(ck$dups)), function(i)
        tags$li(sprintf(l$ck_copy_line, ck$rows[ck$dups$row[i]], ck$rows[ck$dups$copy_of[i]]))))))
    if (length(ck$dup_ids_diff)) out <- c(out, list(p(tags$b(sprintf(l$ck_ids_diff, ck$idv))),
      tags$ul(lapply(ck$dup_ids_diff, function(z)
        tags$li(sprintf(l$ck_id_line, z$id, paste(ck$rows[z$rows], collapse = ", ")))))))
    if (length(out) == 0) out <- list(p(class = "param-note", l$ck_no_dups))
    else {
      rows_copy <- ck$rows[ck$dups$row]
      rows_id <- unlist(lapply(ck$dup_ids_diff, function(z) ck$rows[z$rows]))
      ch <- as.character(sort(unique(c(rows_copy, rows_id))))
      sel <- intersect(isolate(input$ck_dup_rows), ch)
      if (!length(sel)) sel <- as.character(rows_copy)
      out <- c(out, list(div(class = "param-note", l$ck_dup_note),
                         selectizeInput("ck_dup_rows", l$ck_dup_rows, choices = ch, selected = sel, multiple = TRUE)))
    }
    tagList(out)
  })

  output$ck_mixed <- renderUI({
    l <- L(); ck <- checks()
    if (length(ck$mixed) == 0) return(NULL)
    tagList(
      tags$ul(lapply(ck$mixed, function(m)
        tags$li(tags$b(names(ck$d)[m$col]), ": ",
                paste(sprintf(l$row_value, ck$rows[m$rows], m$values), collapse = "; ")))),
      div(class = "param-note", l$ck_mixed_note)
    )
  })
  observe({
    ck <- checks()
    nm <- vapply(ck$mixed, function(m) names(ck$d)[m$col], character(1))
    updateSelectInput(session, "ck_mix_var", choices = nm,
                      selected = intersect(isolate(input$ck_mix_var), nm)[1] %||% nm[1])
  })

  output$ck_flags <- renderUI({
    l <- L(); ck <- checks(); fl <- ck$flags
    if (nrow(fl) == 0) return(p(class = "input-ok", l$ck_no_flags))
    show <- utils::head(fl, 200)
    df <- data.frame(show$row, show$var, show$value, show$problem, check.names = FALSE)
    names(df) <- c(l$col_row, l$col_var, l$col_value, l$col_problem)
    if (!is.null(ck$idv)) { df <- cbind(df[1], show$id, df[-1]); names(df)[2] <- ck$idv }
    tagList(
      div(class = "table-wrap", html_table(df, right = 1, class = "table table-sm table-striped stat-table")),
      if (nrow(fl) > 200) div(class = "param-note", sprintf(l$ck_more, nrow(fl)))
    )
  })
  output$ck_download_ui <- renderUI({
    if (nrow(checks()$flags) == 0) return(NULL)
    downloadButton("ck_download", L()$ck_download, class = "btn-outline-primary btn-sm download-btn")
  })
  output$ck_download <- downloadHandler(
    filename = function() L()$file_flags,
    content = function(file) {
      l <- L(); fl <- checks()$flags
      names(fl) <- c(l$col_row, l$col_id, l$col_var, l$col_value, l$col_problem)
      write_csv_lang(fl, file)
    },
    contentType = "text/csv"
  )

  # One variable: flagged values (codes and limits) and a decision
  ck_var_flags <- reactive({
    ck <- checks(); v <- input$ck_var; dd <- dat()
    req(v, v %in% names(dd$data), is.numeric(dd$data[[v]]))
    fl <- ck$flags[ck$flags$var == v, , drop = FALSE]
    fl <- fl[!duplicated(fl$row), , drop = FALSE]
    list(var = v, flags = fl)
  })
  output$ck_plot <- renderPlot({
    l <- L(); cv <- ck_var_flags(); dd <- dat(); v <- cv$var
    j <- match(v, names(dd$data))
    plot_check(dd$data[[v]], dd$rows, cv$flags$row, limits()[[as.character(j)]], v, l)
  })
  output$ck_plot_note <- renderUI({
    l <- L(); cv <- ck_var_flags()
    div(class = "plot-notes", p(if (nrow(cv$flags)) sprintf(l$ck_plot_note, nrow(cv$flags)) else l$ck_plot_none))
  })
  observe({
    cv <- ck_var_flags(); l <- L()
    fl <- cv$flags
    ch <- setNames(as.character(fl$row), sprintf(l$row_value, fl$row, fl$value))
    sel <- intersect(isolate(input$ck_rows), unname(ch))
    updateSelectizeInput(session, "ck_rows", choices = ch, selected = sel, options = list(placeholder = l$dec_rows_ph))
  })

  # ---- Decisions ----

  dec_msg <- reactiveValues(ck = NULL, ol = NULL, dup = NULL, mix = NULL, tr = NULL)
  ok_msg <- function(txt) div(class = "input-ok", txt)
  err_msg <- function(txt) div(class = "input-error", txt)
  for (px in c("ck", "ol", "dup", "mix", "tr")) local({
    px <- px
    out_id <- c(ck = "ck_msg", ol = "ol_msg", dup = "ck_dup_msg", mix = "ck_mix_msg", tr = "tr_msg")[[px]]
    output[[out_id]] <- renderUI(dec_msg[[px]])
  })
  # The message disappears when the user starts on a new decision
  observeEvent(input$ck_rows, if (length(input$ck_rows)) dec_msg$ck <- NULL, ignoreInit = TRUE)
  observeEvent(input$ol_rows, if (length(input$ol_rows)) dec_msg$ol <- NULL, ignoreInit = TRUE)
  observeEvent(input$tr_var, dec_msg$tr <- NULL, ignoreInit = TRUE)

  reason_ok <- function(txt) nchar(trimws(txt %||% "")) >= 3
  add_entry <- function(entry, p, structural = FALSE) {
    l <- L()
    dlog(c(isolate(dlog()), list(entry)))
    if (structural) struct_ctr(isolate(struct_ctr()) + 1)
    n <- length(isolate(dlog()))
    dec_msg[[p]] <- ok_msg(paste(sprintf(l$dec_added, n), if (!applied()) l$dec_not_applied))
  }

  value_decision <- function(p, var, rows_sel, action, value_txt, reason, winsor = NULL, rule = NULL) {
    l <- L()
    if (length(rows_sel) == 0) { dec_msg[[p]] <- err_msg(l$dec_err_rows); return(FALSE) }
    if (!reason_ok(reason)) { dec_msg[[p]] <- err_msg(l$dec_err_reason); return(FALSE) }
    rows <- as.integer(rows_sel)
    w <- work()$data; j <- match(var, names(w))
    old <- w[[j]][rows]
    new <- switch(action,
                  correct = {
                    if (length(rows) != 1) { dec_msg[[p]] <- err_msg(l$dec_err_one); return(FALSE) }
                    val <- parse_num(value_txt)
                    if (is.na(val)) { dec_msg[[p]] <- err_msg(l$dec_err_value); return(FALSE) }
                    val
                  },
                  exclude = rep(NA_real_, length(rows)),
                  winsor = winsor,
                  keep = old)
    add_entry(list(type = "value", col = j, rows = rows, action = action, old = old, new = new,
                   reason = trimws(reason), rule = rule, origin = p), p)
    updateTextInput(session, paste0(p, "_reason"), value = "")
    updateTextInput(session, paste0(p, "_value"), value = "")
    TRUE
  }

  observeEvent(input$ck_add, {
    cv <- ck_var_flags()
    value_decision("ck", cv$var, input$ck_rows, input$ck_action, input$ck_value, input$ck_reason)
  })

  observeEvent(input$ck_dup_btn, {
    l <- L(); rows <- as.integer(input$ck_dup_rows)
    if (length(rows) == 0) { dec_msg$dup <- err_msg(l$dec_err_rows); return() }
    if (!reason_ok(input$ck_dup_reason)) { dec_msg$dup <- err_msg(l$dec_err_reason); return() }
    add_entry(list(type = "drop", rows = rows, reason = trimws(input$ck_dup_reason), origin = "dup"), "dup")
    updateTextInput(session, "ck_dup_reason", value = "")
  })

  observeEvent(input$ck_mix_btn, {
    l <- L(); v <- input$ck_mix_var; w <- work()$data
    if (is.null(v) || !v %in% names(w)) return()
    if (!reason_ok(input$ck_mix_reason)) { dec_msg$mix <- err_msg(l$dec_err_reason); return() }
    j <- match(v, names(w))
    bad <- which(!is.na(w[[j]]) & nzchar(trimws(w[[j]])) & is.na(as_number(w[[j]])))
    add_entry(list(type = "convert", col = j, rows = bad, old = as.character(w[[j]][bad]),
                   reason = trimws(input$ck_mix_reason), origin = "mix"), "mix", structural = TRUE)
    updateTextInput(session, "ck_mix_reason", value = "")
  })

  # ---- Missing values ----

  mi_info <- reactive({
    dd <- dat(); d <- dd$data
    vars <- names(d)[dd$levels != "identifier"]
    validate(need(length(vars) > 0, L()$msg_no_vars))
    m <- is.na(d[vars])
    m <- matrix(m, ncol = length(vars), dimnames = list(NULL, vars))
    ms <- data.frame(var = vars, n = colSums(m), pct = 100 * colMeans(m))
    list(m = m, ms = ms, vars = vars, n = nrow(d))
  })

  output$mi_bars <- renderPlot({
    mi <- mi_info()
    plot_miss_bars(mi$ms, L())
  }, height = function() max(220, 110 + 30 * length(tryCatch(mi_info()$vars, error = function(e) 1))))

  output$mi_table <- renderUI({
    l <- L(); mi <- mi_info()
    tot <- sum(mi$m); cells <- length(mi$m)
    rows_any <- sum(rowSums(mi$m) > 0)
    div(class = "table-notes",
        p(sprintf(l$mi_total, tot, cells, fmt_fixed(100 * tot / max(cells, 1), 1, l$dec),
                  rows_any, mi$n, fmt_fixed(100 * rows_any / max(mi$n, 1), 1, l$dec))),
        if (length(missing_codes())) p(sprintf(l$mi_codes_used, paste(missing_codes(), collapse = "; "))))
  })

  output$mi_map <- renderPlot(plot_miss_map(mi_info()$m, L()))

  output$mi_patterns <- renderUI({
    l <- L(); mi <- mi_info()
    pt <- miss_patterns(mi$m)
    k <- min(8, length(pt$count))
    desc <- vapply(seq_len(k), function(i) {
      miss <- mi$vars[pt$pats[i, ] == 1]
      if (length(miss) == 0) l$mi_complete else paste(miss, collapse = ", ")
    }, character(1))
    df <- data.frame(pt$count[seq_len(k)], fmt_fixed(100 * pt$count[seq_len(k)] / mi$n, 1, l$dec), desc)
    names(df) <- c(l$col_rows, l$col_pct, l$col_missing_in)
    tagList(
      div(class = "freq-head", tags$b(sprintf(l$mi_patterns_head, length(pt$count)))),
      div(class = "table-wrap", html_table(df, right = 1:2)),
      if (length(pt$count) > k) div(class = "param-note", sprintf(l$mi_more_patterns, length(pt$count) - k))
    )
  })

  output$mi_cc <- renderUI({
    l <- L(); mi <- mi_info(); dd <- dat()
    cc <- sum(rowSums(mi$m) == 0)
    nv <- intersect(num_vars(dd), mi$vars)
    nv <- utils::head(nv, 10)
    mat <- NULL
    if (length(nv) >= 2) {
      ok <- !mi$m[, nv, drop = FALSE]
      pw <- crossprod(ok)
      df <- data.frame(nv, check.names = FALSE)
      names(df) <- ""
      for (j in seq_along(nv)) df[[nv[j]]] <- as.character(pw[, j])
      mat <- tagList(p(tags$b(l$mi_pairs_head)),
                     div(class = "table-wrap", html_table(df, right = seq_along(nv) + 1)))
    }
    tagList(
      p(sprintf(l$mi_cc_line, cc, mi$n, fmt_fixed(100 * cc / max(mi$n, 1), 1, l$dec), length(mi$vars))),
      mat,
      div(class = "table-notes", lapply(l$mi_cc_notes, p))
    )
  })

  mi_cmp_data <- reactive({
    l <- L(); dd <- dat(); y <- input$mi_y; x <- input$mi_x
    req(y, x, y %in% names(dd$data), x %in% names(dd$data))
    validate(need(any(is.na(dd$data[dd$levels != "identifier"])), l$mi_nothing))
    validate(need(x != y, l$mi_same))
    yv <- dd$data[[y]]
    validate(need(any(is.na(yv)), sprintf(l$mi_none, y)))
    validate(need(any(!is.na(yv)), sprintf(l$mi_all, y)))
    miss <- is.na(yv)
    labs <- c(sprintf(l$p_y_missing, y), sprintf(l$p_y_present, y))
    is_num <- x %in% num_vars(dd)
    list(y = y, x = x, miss = miss, labs = labs, is_num = is_num, xv = if (is_num) dd$data[[x]] else dd$cats[[x]],
         rows = dd$rows)
  })

  output$mi_cmp <- renderPlot({
    l <- L(); cd <- mi_cmp_data()
    if (cd$is_num) {
      keep <- !is.na(cd$xv)
      grp <- factor(ifelse(cd$miss, cd$labs[1], cd$labs[2]), levels = cd$labs)
      pd <- data.frame(value = cd$xv[keep], group = grp[keep], row = cd$rows[keep])
      cnt <- table(pd$group)
      levels(pd$group) <- paste0(names(cnt), " (n = ", as.integer(cnt), ")")
      plot_groups(pd, cd$x, l, sprintf(l$p_cmp_title, cd$x), l$p_cmp_sub, qmethod())
    } else {
      xv <- cd$xv; keep <- !is.na(xv)
      tb <- tapply(cd$miss[keep], droplevels(xv[keep]), function(z) c(mean(z), length(z)))
      pd <- data.frame(cat = names(tb), pct = 100 * vapply(tb, `[`, numeric(1), 1),
                       n = vapply(tb, `[`, numeric(1), 2))
      pd$cat <- factor(pd$cat, levels = rev(pd$cat))
      pd$lab <- paste0(fmt_fixed(pd$pct, 1, l$dec), "% (n = ", pd$n, ")")
      ggplot(pd, aes(pct, cat)) + geom_col(fill = col_main, width = 0.6) +
        geom_text(aes(label = lab), hjust = -0.1, size = 3.5) +
        scale_x_continuous(labels = pct_axis(l$dec), limits = c(0, max(pd$pct, 1) * 1.35),
                           expand = expansion(mult = c(0, 0.02))) +
        labs(title = sprintf(l$p_cmp_cat_title, cd$y, cd$x), x = sprintf(l$p_pct_y_missing, cd$y), y = NULL) +
        base_theme + theme(panel.grid.major.y = element_blank())
    }
  }, height = function() 300)

  output$mi_cmp_table <- renderUI({
    l <- L(); cd <- mi_cmp_data()
    if (!cd$is_num) return(div(class = "table-notes", p(l$mi_cmp_cat_note)))
    st <- function(v) { v <- v[!is.na(v)]; c(length(v), if (length(v)) mean(v) else NA, if (length(v)) stats::median(v) else NA,
                                             if (length(v) > 1) stats::sd(v) else NA) }
    a <- st(cd$xv[cd$miss]); b <- st(cd$xv[!cd$miss])
    df <- data.frame(c(l$st_n, l$st_mean, l$st_median, l$st_sd),
                     c(a[1], f_n(a[2:4])), c(b[1], f_n(b[2:4])), check.names = FALSE)
    names(df) <- c("", cd$labs)
    diff_sd <- if (!is.na(b[4]) && b[4] > 0 && !is.na(a[2])) (a[2] - b[2]) / b[4] else NA
    tagList(
      div(class = "table-wrap", html_table(df, right = 2:3)),
      div(class = "table-notes",
          if (!is.na(diff_sd)) p(sprintf(l$mi_diff_line, cd$x, fmt_fixed(diff_sd, 2, l$dec))),
          if (a[1] < 20) p(l$mi_small_group),
          p(l$mi_cmp_note))
    )
  })

  output$mi_imp_plot <- renderPlot({
    l <- L(); cd <- mi_cmp_data(); dd <- dat()
    validate(need(cd$y %in% num_vars(dd), l$mi_imp_num))
    plot_impute(dd$data[[cd$y]], cd$y, l)
  })
  output$mi_imp_table <- renderUI({
    l <- L(); cd <- mi_cmp_data(); dd <- dat()
    validate(need(cd$y %in% num_vars(dd), l$mi_imp_num))
    y <- dd$data[[cd$y]]; obs <- y[!is.na(y)]
    filled <- y; filled[is.na(y)] <- mean(obs)
    r_before <- r_after <- NA
    if (cd$is_num) {
      ok <- !is.na(cd$xv) & !is.na(y)
      if (sum(ok) > 2) r_before <- stats::cor(cd$xv[ok], y[ok])
      ok2 <- !is.na(cd$xv)
      if (sum(ok2) > 2) r_after <- stats::cor(cd$xv[ok2], filled[ok2])
    }
    df <- data.frame(c(l$st_n, l$st_mean, l$st_sd, if (cd$is_num) sprintf(l$st_r_with, cd$x)),
                     c(length(obs), f_n(mean(obs)), f_n(stats::sd(obs)), if (cd$is_num) f_n(r_before)),
                     c(length(filled), f_n(mean(filled)), f_n(stats::sd(filled)), if (cd$is_num) f_n(r_after)),
                     check.names = FALSE)
    names(df) <- c("", l$p_without, l$p_with)
    tagList(
      div(class = "table-wrap", html_table(df, right = 2:3)),
      div(class = "table-notes", lapply(l$mi_imp_notes, p))
    )
  })

  output$mi_explain <- renderUI(lapply(L()$mi_explain, p))

  # ---- Outliers ----

  ol_data <- reactive({
    l <- L(); dd <- dat(); v <- input$ol_var
    req(v, v %in% num_vars(dd))
    split <- valid_split(dd, input$ol_split)
    x <- dd$data[[v]]
    grp <- if (!is.null(split)) dd$cats[[split]] else factor(rep(l$p_all, length(x)), levels = l$p_all)
    keep <- !is.na(x) & !is.na(grp)
    validate(need(sum(keep) >= 3, l$msg_too_few))
    pd <- data.frame(value = x[keep], group = droplevels(grp[keep]), row = dd$rows[keep],
                     label = as.character(dd$rows[keep]), stringsAsFactors = FALSE)
    infos <- lapply(split(pd, pd$group), function(g) if (nrow(g) >= 3) outlier_info(g$value, g$row, qmethod()) else NULL)
    tab <- do.call(rbind, lapply(names(infos), function(gn)
      if (!is.null(infos[[gn]])) cbind(infos[[gn]]$df, group = gn, stringsAsFactors = FALSE)))
    list(pd = pd, infos = infos, tab = tab, var = v, split = split, n_missing = sum(is.na(x)))
  })
  ol_rule <- reactive(if (!is.null(input$ol_rule) && input$ol_rule %in% c("tukey", "tukey3", "z", "robust")) input$ol_rule else "tukey")
  ol_flagged <- reactive({
    od <- ol_data()
    od$tab$row[flag_rule(od$tab, ol_rule())]
  })

  output$ol_plot <- renderPlot({
    l <- L(); od <- ol_data(); pd <- od$pd
    cnt <- table(pd$group)
    infos <- od$infos
    new_lev <- paste0(names(cnt), " (n = ", as.integer(cnt), ")")
    names(infos) <- new_lev[match(names(infos), names(cnt))]
    levels(pd$group) <- new_lev
    plot_outliers(pd, infos, ol_rule(), ol_flagged(), od$var, l, qmethod())
  }, height = function() {
    k <- tryCatch(nlevels(ol_data()$pd$group), error = function(e) 1)
    max(260, 130 + 90 * k)
  })

  output$ol_rule_note <- renderUI(div(class = "param-note", L()$rule_note[[ol_rule()]]))

  output$ol_plot_note <- renderUI({
    l <- L(); od <- ol_data(); tab <- od$tab
    notes <- list()
    zf <- flag_rule(tab, "z"); rf <- flag_rule(tab, "robust")
    if (sum(rf & !zf) > 0) notes <- c(notes, list(p(sprintf(l$ol_masking, sum(rf & !zf)))))
    tf <- flag_rule(tab, "tukey")
    sk <- skew_G1(tab$value)
    if (sum(tf) >= max(3, 0.03 * nrow(tab)) && !is.na(sk) && abs(sk) > 1)
      notes <- c(notes, list(p(l$ol_skewed)))
    if (od$n_missing > 0) notes <- c(notes, list(p(sprintf(l$p_missing_left, od$n_missing))))
    if (length(notes)) div(class = "table-info", notes)
  })

  output$ol_table <- renderUI({
    l <- L(); od <- ol_data(); tab <- od$tab; rule <- ol_rule()
    any_flag <- flag_rule(tab, "tukey") | flag_rule(tab, "z") | flag_rule(tab, "robust")
    t2 <- tab[any_flag, , drop = FALSE]
    if (nrow(t2) == 0) return(p(class = "input-ok", l$ol_none))
    sel <- switch(rule, tukey = , tukey3 = "td", z = "z", robust = "rz")
    key <- switch(sel, td = t2$td, z = abs(t2$z), rz = abs(t2$rz))
    t2 <- t2[order(-key), , drop = FALSE]
    show <- utils::head(t2, 60)
    cls <- function(col, ...) paste(c("text-end", if (sel == col) "sel", ...), collapse = " ")
    head <- tags$tr(tags$th(l$col_row), if (!is.null(od$split)) tags$th(od$split),
                    tags$th(class = "text-end", l$col_value), tags$th(class = cls("td"), l$ol_col_tukey),
                    tags$th(class = cls("z"), l$ol_col_z), tags$th(class = cls("rz"), l$ol_col_rz))
    rows <- lapply(seq_len(nrow(show)), function(i) {
      r <- show[i, ]
      td_txt <- if (!is.finite(r$td)) "\u221e" else if (r$td > 0) f_n(r$td) else "\u2013"
      tags$tr(tags$td(r$row), if (!is.null(od$split)) tags$td(r$group),
              tags$td(class = "text-end", f_n(r$value)),
              tags$td(class = cls("td", if (r$tukey == 1) "flag-mild", if (r$tukey == 2) "flag"), td_txt),
              tags$td(class = cls("z", if (flag_rule(r, "z")) "flag"), f_n(r$z)),
              tags$td(class = cls("rz", if (flag_rule(r, "robust")) "flag"), f_n(r$rz)))
    })
    tagList(
      div(class = "table-wrap", tags$table(class = "table table-sm stat-table ol-table",
                                           tags$thead(head), tags$tbody(rows))),
      div(class = "table-notes", p(l$ol_table_note), if (nrow(t2) > 60) p(sprintf(l$ck_more, nrow(t2))))
    )
  })

  # Winsorised values for rows, within their group, with the fences of the chosen rule
  winsor_for <- function(rows) {
    od <- ol_data(); rule <- ol_rule()
    vapply(rows, function(r) {
      i <- match(r, od$pd$row); g <- as.character(od$pd$group[i]); inf <- od$infos[[g]]
      if (is.null(inf)) return(od$pd$value[i])
      winsor_value(od$pd$value[i], od$pd$value[od$pd$group == g], rule_fences(inf, rule))
    }, numeric(1))
  }

  output$ol_whatif <- renderUI({
    l <- L(); od <- ol_data(); fl <- ol_flagged(); dd <- dat()
    x_now <- dd$data[[od$var]]
    j <- match(od$var, names(work()$data))
    x_excl <- x_now; x_excl[dd$rows %in% fl] <- NA
    x_win <- x_now
    if (length(fl)) x_win[match(fl, dd$rows)] <- winsor_for(fl)
    cols <- list(what_if_stats(x_now), what_if_stats(x_excl), what_if_stats(x_win))
    heads <- c(l$wi_now, l$wi_excl, l$wi_win)
    changed <- any(vapply(dlog(), function(a) a$type == "value" && a$col == j && a$action != "keep", logical(1)))
    if (changed && applied() && j <= ncol(data0())) {
      cols <- c(cols, list(what_if_stats(data0()[[j]][work()$keep])))
      heads <- c(heads, l$wi_read)
    }
    keys <- c("n", "mean", "sd", "median", "iqr", "min", "max", "skew")
    df <- data.frame(l$wi_rows[keys], check.names = FALSE)
    names(df) <- ""
    for (k in seq_along(cols)) df[[heads[k]]] <- c(as.character(cols[[k]][["n"]]), f_n(cols[[k]][keys[-1]]))
    tagList(
      div(class = "table-wrap", html_table(df, right = seq_len(ncol(df))[-1])),
      div(class = "table-notes", p(sprintf(l$wi_note, length(fl), l$rule_short[[ol_rule()]])),
          if (!is.null(od$split)) p(l$wi_split_note))
    )
  })

  observe({
    l <- L(); od <- ol_data(); fl <- ol_flagged()
    vals <- od$pd$value[match(fl, od$pd$row)]
    ch <- setNames(as.character(fl), sprintf(l$row_value, fl, f_n(vals)))
    sel <- intersect(isolate(input$ol_rows), unname(ch))
    updateSelectizeInput(session, "ol_rows", choices = ch, selected = sel, options = list(placeholder = l$dec_rows_ph))
  })

  observeEvent(input$ol_add, {
    od <- ol_data(); rows <- as.integer(input$ol_rows)
    win <- if (identical(input$ol_action, "winsor") && length(rows)) winsor_for(rows) else NULL
    value_decision("ol", od$var, input$ol_rows, input$ol_action, input$ol_value, input$ol_reason,
                   winsor = win, rule = ol_rule())
  })

  output$ol_explain <- renderUI({
    l <- L(); od <- ol_data(); tab <- od$tab
    g <- names(od$infos)[!vapply(od$infos, is.null, logical(1))][1]
    inf <- od$infos[[g]]
    sub <- tab[tab$group == g, , drop = FALSE]
    i <- which.max(abs(sub$rz)); if (length(i) == 0 || is.na(sub$rz[i])) i <- which.max(abs(sub$z))
    x <- sub$value[i]; r <- sub$row[i]
    f <- function(v) fmt_fixed(v, dec_n(), l$dec)
    fm <- function(txt) div(class = "ex-formula", txt)
    tagList(
      p(sprintf(l$ex_ol_intro, r, f(x), if (!is.null(od$split)) paste0(" (", g, ")") else "")),
      p(tags$b(l$rule_ch[["tukey"]])), p(l$ex_tukey),
      fm(sprintf(l$ex_tukey_f, f(inf$q1), f(inf$q3), f(inf$iqr), f(inf$q1 - 1.5 * inf$iqr), f(inf$q3 + 1.5 * inf$iqr),
                 f(inf$q1 - 3 * inf$iqr), f(inf$q3 + 3 * inf$iqr))),
      p(tags$b(l$rule_ch[["z"]])), p(l$ex_z),
      fm(sprintf(l$ex_z_f, f(x), f(inf$mean), f(inf$sd), f(sub$z[i]))),
      p(tags$b(l$rule_ch[["robust"]])), p(l$ex_rz),
      fm(sprintf(l$ex_rz_f, f(x), f(inf$median), f(inf$madr / 1.4826), f(sub$rz[i]))),
      p(l$ex_masking)
    )
  })
  output$ol_handle <- renderUI(lapply(L()$ol_handle, p))

  # ---- Shape ----

  sh_pd <- reactive({
    l <- L(); dd <- dat(); v <- input$sh_var
    req(v, v %in% num_vars(dd))
    split <- valid_split(dd, input$sh_split)
    x <- dd$data[[v]]
    grp <- if (!is.null(split)) dd$cats[[split]] else factor(rep(l$p_all, length(x)), levels = l$p_all)
    keep <- !is.na(x) & !is.na(grp)
    pd <- data.frame(value = x[keep], group = droplevels(grp[keep]), row = dd$rows[keep])
    validate(need(nrow(pd) >= 3, l$msg_too_few))
    cnt <- table(pd$group)
    levels(pd$group) <- paste0(names(cnt), " (n = ", as.integer(cnt), ")")
    attr(pd, "var") <- v; attr(pd, "split") <- split
    pd
  })
  output$sh_plot <- renderPlot({
    pd <- sh_pd()
    draw_any(plot_shape(pd, attr(pd, "var"), L()))
  }, height = function() {
    k <- tryCatch(nlevels(sh_pd()$group), error = function(e) 1)
    if (k <= 1) 420 else 120 + 230 * k
  })
  output$sh_numbers <- renderUI({
    l <- L(); pd <- sh_pd()
    rows <- lapply(levels(pd$group), function(g) {
      v <- pd$value[pd$group == g]
      s <- skew_G1(v); k <- kurt_G2(v); w <- shape_words(s, k, l)
      ob <- if (length(v) >= 3 && stats::sd(v) > 0) outside_band(v) else NA
      c(g, length(v), f_n(mean(v)), f_n(stats::median(v)), f_n(s), f_n(k), paste0(ob, " / ", length(v)),
        paste0(w[1], "; ", w[2]))
    })
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    names(df) <- c("", l$st_n, l$st_mean, l$st_median, l$st_skew, l$st_kurt, l$col_outside_band, l$col_words)
    if (nlevels(pd$group) == 1) df <- df[-1]
    tagList(
      div(class = "table-wrap", html_table(df, right = which(names(df) %in% c(l$st_n, l$st_mean, l$st_median, l$st_skew,
                                                                              l$st_kurt, l$col_outside_band)))),
      div(class = "table-notes", lapply(l$sh_notes, p))
    )
  })
  # Compared with a normal distribution: the 68-95-99.7 rule, per group
  output$sh_norm <- renderUI({
    l <- L(); pd <- sh_pd()
    groups <- Filter(function(x) length(x) >= 3 && stats::sd(x) > 0, split(pd$value, pd$group))
    req(length(groups) > 0)
    pc <- function(x) paste0(fmt_fixed(100 * x, 1, l$dec), "%")
    obs <- lapply(groups, function(x) {
      z <- (x - mean(x)) / stats::sd(x)
      c(pc(mean(abs(z) <= 1)), pc(mean(abs(z) <= 2)), pc(mean(abs(z) <= 3)), pc(mean(z < -2)), pc(mean(z > 2)))
    })
    expct <- c(pc(stats::pnorm(1) - stats::pnorm(-1)), pc(stats::pnorm(2) - stats::pnorm(-2)),
               pc(stats::pnorm(3) - stats::pnorm(-3)), pc(stats::pnorm(-2)), pc(stats::pnorm(-2)))
    df <- data.frame(unname(l$norm_rows), expct, check.names = FALSE, stringsAsFactors = FALSE)
    names(df) <- c("", l$norm_expected)
    for (g in names(obs)) df[[if (length(obs) == 1) l$norm_observed else g]] <- obs[[g]]
    tagList(
      div(class = "form-head", l$norm_head),
      div(class = "table-wrap", html_table(df, right = seq_len(ncol(df))[-1])),
      div(class = "table-notes", lapply(l$norm_notes, p))
    )
  })
  output$sh_normal <- renderUI(lapply(L()$sh_normal, p))
  output$sh_read <- renderUI(lapply(L()$sh_read, p))
  output$sh_gallery <- renderPlot(draw_any(plot_gallery(L())))
  output$sh_why <- renderUI(lapply(L()$sh_why, p))
  output$sh_assume <- renderUI(lapply(L()$sh_assume, p))

  # Line-up
  lineup_seed <- reactiveVal(1)
  lineup_answer <- reactiveVal(NULL)
  observeEvent(input$sh_new, {
    lineup_seed(isolate(lineup_seed()) + 1)
    lineup_answer(NULL)
    updateRadioButtons(session, "sh_guess", selected = character(0))
  })
  observeEvent(list(input$sh_var, ver()), {
    lineup_answer(NULL)
    updateRadioButtons(session, "sh_guess", selected = character(0))
  }, ignoreInit = TRUE)
  lineup <- reactive({
    dd <- dat(); v <- input$sh_var
    req(v, v %in% num_vars(dd))
    x <- dd$data[[v]]; x <- x[!is.na(x)]
    validate(need(length(x) >= 5 && stats::sd(x) > 0, L()$msg_too_few))
    lineup_data(x, 7000 + lineup_seed())
  })
  output$sh_lineup <- renderPlot(plot_lineup(lineup(), L()))
  observeEvent(input$sh_show, {
    l <- L(); ld <- lineup(); g <- input$sh_guess
    lineup_answer(
      if (is.null(g) || !nzchar(g)) div(class = "input-error", l$lu_choose)
      else if (as.integer(g) == ld$pos) div(class = "input-ok", sprintf(l$lu_right, ld$pos))
      else div(class = "table-info", p(sprintf(l$lu_wrong, ld$pos)), p(l$lu_wrong_note)))
  })
  output$sh_answer <- renderUI(lineup_answer())

  # ---- Spread ----

  sp_pd <- reactive({
    l <- L(); dd <- dat(); v <- input$sp_var; g <- input$sp_group
    validate(need(length(group_vars(dd)) > 0, l$msg_no_groups))
    req(v, v %in% num_vars(dd), g, g %in% group_vars(dd))
    x <- dd$data[[v]]; grp <- dd$cats[[g]]
    keep <- !is.na(x) & !is.na(grp)
    pd <- data.frame(value = x[keep], group = droplevels(grp[keep]), row = dd$rows[keep])
    validate(need(nlevels(pd$group) >= 2, l$msg_no_groups))
    list(pd = pd, var = v, group = g)
  })
  output$sp_plot <- renderPlot({
    l <- L(); s <- sp_pd(); pd <- s$pd
    cnt <- table(pd$group)
    levels(pd$group) <- paste0(names(cnt), " (n = ", as.integer(cnt), ")")
    plot_groups(pd, s$var, l, sprintf(l$p_sp_title, s$var, s$group), l$p_sp_sub, qmethod())
  }, height = function() {
    k <- tryCatch(nlevels(sp_pd()$pd$group), error = function(e) 2)
    max(240, 130 + 70 * k)
  })
  output$sp_table <- renderUI({
    if (length(group_vars(dat())) == 0) return(NULL)
    l <- L(); s <- sp_pd(); pd <- s$pd
    st <- lapply(levels(pd$group), function(g) {
      v <- pd$value[pd$group == g]; srt <- sort(v)
      c(n = length(v), mean = mean(v), sd = if (length(v) > 1) stats::sd(v) else NA,
        iqr = quant(srt, 0.75, qmethod()) - quant(srt, 0.25, qmethod()),
        madr = 1.4826 * stats::median(abs(v - stats::median(v))))
    })
    df <- data.frame(levels(pd$group),
                     vapply(st, function(z) as.character(z[["n"]]), character(1)),
                     vapply(st, function(z) f_n(z[["mean"]]), character(1)),
                     vapply(st, function(z) f_n(z[["sd"]]), character(1)),
                     vapply(st, function(z) f_n(z[["sd"]]^2), character(1)),
                     vapply(st, function(z) f_n(z[["iqr"]]), character(1)),
                     vapply(st, function(z) f_n(z[["madr"]]), character(1)), check.names = FALSE)
    names(df) <- c(s$group, l$st_n, l$st_mean, l$st_sd, l$st_var, l$st_iqr, l$st_madr)
    sds <- vapply(st, function(z) z[["sd"]], numeric(1))
    ok <- !is.na(sds) & sds > 0
    ratio <- if (sum(ok) >= 2) max(sds[ok]) / min(sds[ok]) else NA
    big <- levels(pd$group)[which.max(sds)]; small <- levels(pd$group)[which.min(sds)]
    tagList(
      div(class = "table-wrap", html_table(df, right = 2:7)),
      if (!is.na(ratio)) div(class = if (ratio >= 2) "table-warn" else "table-info",
                             p(tags$b(sprintf(l$sp_ratio, fmt_fixed(ratio, 2, l$dec), big, small))),
                             p(if (ratio >= 2) l$sp_ratio_big else l$sp_ratio_small)),
      div(class = "table-notes", lapply(l$sp_notes, p))
    )
  })

  sp_ri <- reactive({
    l <- L(); dd <- dat(); x <- input$sp_x; y <- input$sp_y
    req(x, y, x %in% num_vars(dd), y %in% num_vars(dd))
    validate(need(x != y, l$sp_same))
    ri <- resid_info(dd$data[[x]], dd$data[[y]])
    validate(need(!is.null(ri), l$msg_too_few))
    list(ri = ri, x = x, y = y)
  })
  output$sp_resid <- renderPlot({
    s <- sp_ri()
    draw_any(plot_resid(s$ri, s$x, s$y, L()))
  })
  output$sp_resid_table <- renderUI({
    l <- L(); s <- sp_ri(); ri <- s$ri
    df <- data.frame(l$sp_thirds,
                     vapply(ri$ranges, function(r) paste(f_n(r[1]), "–", f_n(r[2])), character(1)),
                     vapply(1:3, function(k) as.character(sum(ri$third == k)), character(1)),
                     f_n(ri$sds), check.names = FALSE)
    names(df) <- c("", l$col_pred_range, l$st_n, l$col_resid_sd)
    ratio <- max(ri$sds) / min(ri$sds)
    tagList(
      p(sprintf(l$sp_eq, eq_text(ri$b[1], ri$b[2], dec_n(), l$dec))),
      div(class = "table-wrap", html_table(df, right = 2:4)),
      div(class = if (ratio >= 2) "table-warn" else "table-info",
          p(sprintf(l$sp_resid_ratio, fmt_fixed(ratio, 2, l$dec))),
          p(if (ratio >= 2) l$sp_resid_big else l$sp_resid_small)),
      div(class = "table-notes", lapply(l$sp_resid_notes, p))
    )
  })

  # ---- Transform ----

  tr_res <- reactive({
    l <- L(); dd <- dat(); v <- input$tr_var
    req(v, v %in% num_vars(dd))
    fun <- if (!is.null(input$tr_fun) && input$tr_fun %in% names(l$fun_ch)) input$tr_fun else "ln"
    x <- dd$data[[v]]
    validate(need(sum(!is.na(x)) >= 3, l$msg_too_few))
    tr <- transform_values(x, fun)
    lab <- fun_label(fun, tr$shift, l)
    list(x = x, y = tr$values, shift = tr$shift, fun = fun, var = v, lab = lab)
  })
  fun_label <- function(fun, shift, l) {
    inner <- if (shift == 0) "x" else paste0("x + ", fmt_short(shift, l$dec))
    switch(fun, ln = paste0("ln(", inner, ")"), log10 = paste0("log10(", inner, ")"),
           sqrt = paste0("sqrt(", inner, ")"), inv = paste0("1 / (", inner, ")"),
           sq = if (shift == 0) "x^2" else paste0("(", inner, ")^2"))
  }
  output$tr_shift_note <- renderUI({
    l <- L(); tr <- tr_res()
    div(class = "param-note",
        if (tr$shift > 0) p(sprintf(l$tr_shift, fmt_short(tr$shift, l$dec), tr$lab)),
        p(l$fun_note[[tr$fun]]))
  })
  output$tr_plot <- renderPlot({
    tr <- tr_res()
    draw_any(plot_transform(tr$x, tr$y, tr$var, tr$lab, L()))
  })
  output$tr_table <- renderUI({
    l <- L(); tr <- tr_res()
    st <- function(v) { v <- v[!is.na(v)]; c(length(v), mean(v), stats::median(v), stats::sd(v), skew_G1(v), kurt_G2(v)) }
    a <- st(tr$x); b <- st(tr$y)
    wa <- shape_words(a[5], a[6], l); wb <- shape_words(b[5], b[6], l)
    df <- data.frame(c(l$st_n, l$st_mean, l$st_median, l$st_sd, l$st_skew, l$st_kurt, l$col_words),
                     c(a[1], f_n(a[2:6]), paste(wa, collapse = "; ")),
                     c(b[1], f_n(b[2:6]), paste(wb, collapse = "; ")), check.names = FALSE)
    names(df) <- c("", tr$var, tr$lab)
    div(class = "table-wrap", html_table(df, right = 2:3))
  })
  output$tr_notes <- renderUI({
    l <- L(); tr <- tr_res()
    extra <- NULL
    if (tr$fun %in% c("ln", "log10")) {
      yy <- tr$y[!is.na(tr$y)]
      gm <- if (tr$fun == "ln") exp(mean(yy)) - tr$shift else 10^mean(yy) - tr$shift
      extra <- p(sprintf(if (tr$shift > 0) l$tr_geo_shift else l$tr_geo, f_n(gm), f_n(mean(tr$x, na.rm = TRUE)), f_n(stats::median(tr$x, na.rm = TRUE))))
    }
    div(class = "table-notes", extra, lapply(l$tr_notes, p))
  })
  observeEvent(input$tr_add, {
    l <- L(); tr <- tr_res()
    if (!reason_ok(input$tr_reason)) { dec_msg$tr <- err_msg(l$dec_err_reason); return() }
    w <- work()$data
    j <- match(tr$var, names(w))
    if (j > ncol(data0())) { dec_msg$tr <- err_msg(l$tr_err_new); return() }
    name <- paste0(tr$var, "_", tr$fun)
    add_entry(list(type = "transform", col = j, fun = tr$fun, name = name, label = tr$lab, shift = tr$shift,
                   reason = trimws(input$tr_reason), origin = "tr"), "tr", structural = TRUE)
    updateTextInput(session, "tr_reason", value = "")
  })

  # ---- Report ----

  col_name <- function(j) {
    nm <- names(data0())
    if (!is.null(j) && j <= length(nm)) nm[j] else "–"
  }
  rows_text <- function(r) {
    r <- sort(r)
    if (length(r) > 12) paste(c(utils::head(r, 12), "..."), collapse = ", ") else paste(r, collapse = ", ")
  }

  output$rp_log <- renderUI({
    l <- L(); lg <- dlog()
    if (length(lg) == 0) return(p(class = "param-note", l$rp_empty))
    vals <- function(v) if (is.numeric(v)) paste(fmt_short(v, l$dec), collapse = "; ") else paste(v, collapse = "; ")
    rows <- lapply(seq_along(lg), function(i) {
      a <- lg[[i]]
      what <- switch(a$type,
                     value = l$action_ch[[a$action]],
                     drop = l$rp_drop, convert = l$rp_convert,
                     transform = sprintf(l$rp_transform, a$name, a$label))
      change <- switch(a$type,
                       value = if (a$action == "keep") vals(a$old) else paste(vals(a$old), "→", vals(a$new)),
                       convert = if (length(a$old)) paste(paste(a$old, collapse = "; "), "→", "–") else "",
                       "")
      if (a$type == "value" && a$action == "winsor" && !is.null(a$rule)) what <- paste0(what, " (", l$rule_short[[a$rule]], ")")
      c(i, l$origin[[a$origin]], if (a$type == "drop") "–" else col_name(a$col),
        if (!is.null(a$rows) && length(a$rows)) rows_text(a$rows) else "–", what, change, a$reason)
    })
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    names(df) <- c("#", l$col_tab, l$col_var, l$col_rows_log, l$col_action, l$col_change, l$col_reason)
    tagList(
      if (!applied()) div(class = "table-warn", p(l$rp_not_applied)),
      div(class = "table-wrap", html_table(df, right = 1, class = "table table-sm table-striped stat-table"))
    )
  })
  observeEvent(input$rp_undo, {
    lg <- dlog()
    if (length(lg) == 0) return()
    last <- lg[[length(lg)]]
    dlog(lg[-length(lg)])
    if (last$type %in% c("convert", "transform")) struct_ctr(isolate(struct_ctr()) + 1)
  })
  observeEvent(input$rp_clear, {
    if (length(dlog()) == 0) return()
    dlog(list())
    struct_ctr(isolate(struct_ctr()) + 1)
  })

  output$rp_compare <- renderUI({
    l <- L(); d0 <- data0(); w <- work(); dd <- dat()
    lg <- if (applied()) dlog() else list()
    changed <- unique(unlist(lapply(lg, function(a) if (a$type %in% c("value", "convert")) a$col)))
    n_vals <- sum(vapply(lg, function(a) if (a$type == "value" && a$action != "keep") length(a$rows) else 0L, integer(1)))
    lines <- tagList(
      p(sprintf(l$rp_rows, nrow(d0), sum(w$keep))),
      p(sprintf(l$rp_values, n_vals)),
      if (ncol(w$data) > ncol(d0)) p(sprintf(l$rp_new_vars, paste(names(w$data)[-(seq_len(ncol(d0)))], collapse = ", ")))
    )
    if (length(changed) == 0) return(tagList(lines, p(class = "param-note", l$rp_no_change)))
    rows <- lapply(changed, function(j) {
      before <- as_number(d0[[j]]); if (is.numeric(d0[[j]])) before <- d0[[j]]
      after <- w$data[[j]][w$keep]
      if (!is.numeric(after)) return(NULL)
      a <- what_if_stats(before); b <- what_if_stats(after)
      c(names(d0)[j], a[["n"]], b[["n"]], f_n(a[["mean"]]), f_n(b[["mean"]]), f_n(a[["sd"]]), f_n(b[["sd"]]))
    })
    rows <- Filter(Negate(is.null), rows)
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    names(df) <- c(l$col_var, paste(l$st_n, l$rp_before), paste(l$st_n, l$rp_after), paste(l$st_mean, l$rp_before),
                   paste(l$st_mean, l$rp_after), paste(l$st_sd, l$rp_before), paste(l$st_sd, l$rp_after))
    tagList(lines, div(class = "table-wrap", html_table(df, right = 2:7)),
            div(class = "table-notes", p(l$rp_compare_note)))
  })

  # Draft text for the method section, built from the log
  output$rp_methods <- renderUI({
    l <- L(); d0 <- data0(); w <- work(); lg <- dlog()
    s <- c(sprintf(l$m_intro, nrow(d0), ncol(d0)))
    if (length(missing_codes())) s <- c(s, sprintf(l$m_codes, paste(missing_codes(), collapse = "; ")))
    vals <- function(v) paste(fmt_short(v, l$dec), collapse = ", ")
    for (a in lg) {
      s <- c(s, switch(a$type,
        drop = sprintf(l$m_drop, length(a$rows), rows_text(a$rows), a$reason),
        convert = sprintf(l$m_convert, col_name(a$col), length(a$rows), a$reason),
        transform = sprintf(l$m_transform, a$name, a$label, col_name(a$col), a$reason),
        value = switch(a$action,
          correct = sprintf(l$m_correct, col_name(a$col), rows_text(a$rows), vals(a$old), vals(a$new), a$reason),
          exclude = sprintf(l$m_exclude, col_name(a$col), length(a$rows), rows_text(a$rows), vals(a$old), a$reason),
          winsor = sprintf(l$m_winsor, col_name(a$col), length(a$rows), rows_text(a$rows), l$rule_short[[a$rule %||% "tukey"]],
                           vals(a$old), vals(a$new), a$reason),
          keep = sprintf(l$m_keep, col_name(a$col), length(a$rows), rows_text(a$rows), vals(a$old), a$reason))))
    }
    if (length(lg) == 0) s <- c(s, l$m_none)
    mi <- tryCatch(mi_info(), error = function(e) NULL)
    if (!is.null(mi) && any(mi$ms$n > 0)) {
      top <- mi$ms[which.max(mi$ms$pct), ]
      s <- c(s, sprintf(l$m_missing, sum(mi$ms$n > 0), fmt_fixed(top$pct, 1, l$dec), top$var))
    }
    s <- c(s, sprintf(l$m_end, sum(w$keep)))
    tagList(
      div(class = "methods-text", p(paste(s, collapse = " "))),
      div(class = "param-note", l$m_note)
    )
  })

  output$rp_download_ui <- renderUI({
    l <- L()
    tagList(downloadButton("rp_dl_data", l$rp_dl_data, class = "btn-outline-primary btn-sm download-btn"),
            downloadButton("rp_dl_log", l$rp_dl_log, class = "btn-outline-primary btn-sm download-btn"))
  })
  output$rp_dl_data <- downloadHandler(
    filename = function() L()$file_clean,
    content = function(file) { w <- work(); write_csv_lang(w$data[w$keep, , drop = FALSE], file) },
    contentType = "text/csv"
  )
  output$rp_dl_log <- downloadHandler(
    filename = function() L()$file_log,
    content = function(file) {
      l <- L(); lg <- dlog()
      vals <- function(v) if (is.numeric(v)) paste(fmt_short(v, l$dec), collapse = "; ") else paste(v, collapse = "; ")
      df <- if (length(lg)) do.call(rbind, lapply(seq_along(lg), function(i) {
        a <- lg[[i]]
        data.frame(nr = i, tab = l$origin[[a$origin]], variable = if (a$type == "drop") "" else col_name(a$col),
                   rows = paste(a$rows, collapse = " "),
                   action = switch(a$type, value = l$action_ch[[a$action]], drop = l$rp_drop, convert = l$rp_convert,
                                   transform = sprintf(l$rp_transform, a$name, a$label)),
                   old = if (!is.null(a$old)) vals(a$old) else "", new = if (!is.null(a$new)) vals(a$new) else "",
                   reason = a$reason, stringsAsFactors = FALSE)
      })) else data.frame(nr = integer(0))
      write_csv_lang(df, file)
    },
    contentType = "text/csv"
  )

  # Also update texts that Shiny regards as hidden, such as the tab names and the titles of
  # closed panels (as in descriptives_app_design.R)
  for (id in c(paste0("t_", static_texts), paste0("lab_", names(sel_labels)), "t_opts_ol", "t_opts_sh", "t_opts_tr", "t_ck_dec_head", "t_ol_dec_head")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

shinyApp(ui, server)
