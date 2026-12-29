# descriptives_app_design.R
#
# Descriptive statistics and descriptive data visualisation for first-year students.
# Companion app: data_integrity_app_design.R.
#
# Tabs
#   Start:         the steps (each opens its tab), three principles and a short glossary.
#   Data:          upload a CSV file, type numbers, or use one of seven built-in examples
#                  (six simulated, plus Anscombe's quartet; each can be downloaded as CSV). Set the measurement level of each
#                  variable, the order of the categories, labels of codes, or treat
#                  text categories as codes 1 to k, or make a dummy (0/1) for one category against
#                  the rest (usable as x in the scatter plot). Values like -99 far from the rest are flagged
#                  as possible codes for missing values; such codes can be entered in the sidebar.
#   Visualisation: histogram and density, dot plot, Q-Q plot, boxplot / violin / points,
#                  raincloud plot, interval plot, scatter plot with distributions in the
#                  margins, bar chart next to pie chart, Pareto chart, Likert chart, tile heatmap,
#                  line chart over time (or over the row number), 100% stacked bar chart; under the
#                  tile heatmap and the stacked bars: the cross table and Cramer's V. Under the scatter plot: Pearson's r or
#                  Spearman's rho, R-squared and the regression line of y on x (with "Show estimation":
#                  95% CIs of r, b0 and b1, and optionally the confidence band of the line), and
#                  "How are r and the regression line computed?".
#   Descriptive statistics: table with Valid and Missing (always) and central tendency,
#                  dispersion, position and shape, split by a group; frequency tables; a plot of
#                  mean, median and the middle 50%; and "How is this computed?" with the formula
#                  filled in with the data and the intermediate results of that statistic.
#
# Didactic choices
#   - Look before you compute: the tab Visualisation comes before Descriptive statistics, so that
#     the summary statistics are chosen after the distributions have been seen.
#   - Only description. No null hypothesis tests (no Shapiro-Wilk, no z-tests of skewness
#     and kurtosis, no Levene). Estimation (SE and 95% CI of the mean, interval plot) is
#     behind the switch "Show estimation", which is off at the start.
#   - Common misunderstandings are formulated correctly: the interpretation of
#     a confidence interval, kurtosis (about the tails, not the peak), the direction of
#     skewness and the patterns in a Q-Q plot. Quartiles are interpolated, as in most statistics software.
#
# Language: English or Dutch, chosen at the top right. All texts are in the table `texts`.
# In Dutch the tables and plots use a decimal comma.
#
# Upload: separator (comma, semicolon or tab) and decimal mark are detected. Text columns
# with a different value in (nearly) every row are treated as identifiers (e.g. names):
# they are not analysed. In Shinylive the data stay in the browser of the user.
#
# Works in Shinylive (webR): only shiny, bslib and ggplot2 (with grid, which comes with R)
# are used. The fixed texts inside the plots are ASCII-only.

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
max_categories <- 30    # most categories in a bar chart, Pareto chart or heatmap
max_pie        <- 8     # most slices in a pie chart
max_preview    <- 15    # rows in the data preview

example_ids <- c("course", "body", "webshop", "complaints", "errors", "revenue", "anscombe")

# Values that are often used as a code for missing values; flagged when they lie far from the rest
suspect_codes <- c(-99999, -9999, -999, -99, -9, 99, 999, 9999, 99999)

# Categorical colours in a fixed order (never cycled); slot 1 is also the single-series colour
col_series <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
col_main   <- "#257de0"   # blue
col_mean   <- "#f47230"   # orange: mean
col_median <- "#191919"   # near black: median
col_band   <- "#cce3fd"   # light blue: middle 50%
col_ref    <- "#666666"   # reference lines
seq_ramp   <- c("#e6f0fc", "#b6d5f8", "#6aabf1", "#2370cd", "#0e3d7e")  # sequential blue (heatmap)

# Diverging colours for Likert charts: red arm (disagree), grey midpoint, blue arm (agree)
likert_red  <- list(c("#ec4647"), c("#c93334", "#f59a9a"), c("#b3292b", "#ec4647", "#f8c0c0"),
                    c("#9e2224", "#d93c3d", "#f07878", "#fad2d2"))
likert_blue <- list(c("#257de0"), c("#84b9f3", "#1b64be"), c("#b6d5f8", "#519ced", "#0f4a96"),
                    c("#cce3fd", "#84b9f3", "#2370cd", "#0e3d7e"))
likert_mid  <- "#d4d4d4"
likert_dark <- c("#9e2224", "#b3292b", "#c93334", "#d93c3d", "#ec4647",
                 "#257de0", "#2370cd", "#1b64be", "#0f4a96", "#0e3d7e", "#519ced")

# Statistics in the table, per block, in the order of the table
# Valid and Missing are not in a block: they are always at the top of the table.
stat_blocks <- list(
  centre   = c("mean", "median", "mode"),
  spread   = c("sd", "variance", "cv", "mad", "mad_robust", "iqr", "range", "min", "max"),
  position = c("quartiles"),
  shape    = c("skew", "kurt"),
  est      = c("se_mean", "ci")
)
stat_default <- list(centre = c("mean", "median"),
                     spread = c("sd", "min", "max"),
                     position = character(0), shape = character(0),
                     est = c("se_mean", "ci"))

# ---- Texts -------------------------------------------------------------------

texts <- list(
  en = list(
    dec = ".",
    window_title = "Descriptive statistics: describe and visualise data",
    title = "Descriptive statistics",
    tab_data = "Data",
    tab_desc = "Descriptive statistics",
    tab_vis = "Visualisation",
    # start page
    tab_start = "Start",
    start_intro = c("This app helps you to describe data, in graphs and in numbers. Start with the data, then look at the distributions, then summarise them in numbers.",
                    "Estimation (standard error and confidence interval) is behind the switch 'Show estimation' in the sidebar. It is off at the start."),
    start_click = "Click a step to open its tab.",
    start_steps = list(
      list(tab = "data", q = "What is in the file?", tech = "Measurement level, order and labels of the categories, dummies (0/1), codes for missing values."),
      list(tab = "vis", q = "What do the distributions look like?", tech = "One variable at a time and two variables together: numeric, over time, categorical, items with the same answer scale. Compared with a normal distribution."),
      list(tab = "desc", q = "Which numbers summarise them?", tech = "Centre, spread, position and shape, chosen after what you saw; frequency tables; how each number is computed.")),
    start_principles_head = "Three principles",
    start_principles = c("Look before you compute: look at the distributions, one variable at a time and two variables together, before you choose summary statistics. A graph shows what a single number hides.",
                         "The measurement level decides which statistics make sense. A mean of categories means nothing, and with ordinal codes it rests on an assumption.",
                         "Report n and the number of missing values, and give a measure of the centre together with a measure of the spread."),
    glossary_head = "Glossary",
    glossary = list(
      c("Measurement level", "Scale (interval or ratio: numbers with equal distances), ordinal (ordered categories) or nominal (categories without order)."),
      c("Mean", "The sum of the values divided by n. Sensitive to extreme values."),
      c("Median", "The middle value after sorting: half of the values are lower, half are higher."),
      c("Mode", "The value that occurs most often."),
      c("Standard deviation (SD)", "The typical distance of the values from the mean. The square root of the variance."),
      c("Variance", "The mean of the squared deviations from the mean (divided by n − 1)."),
      c("Coefficient of variation", "SD divided by the mean: the spread relative to the level. Only for values above 0."),
      c("Quartiles and IQR", "Q1, the median and Q3 cut the sorted values into four equal parts. IQR = Q3 − Q1: the width of the middle 50%."),
      c("MAD", "Median absolute deviation: the median of the distances to the median. Hardly affected by extreme values."),
      c("Range", "Highest minus lowest value."),
      c("Skewness", "Asymmetry. Positive: a long tail to the right; negative: a long tail to the left."),
      c("Kurtosis", "The weight of the tails compared with a normal distribution (0). Positive: more extreme values."),
      c("Normal distribution", "A symmetric, bell-shaped distribution, fully determined by its mean and SD. About 68%, 95% and 99.7% of the values lie within 1, 2 and 3 SD of the mean. A reference, not a requirement."),
      c("z-score", "How many standard deviations a value lies from the mean: z = (x \u2212 mean) / SD."),
      c("Standard error (SE)", "How much the sample mean would vary between samples: SD / √n."),
      c("95% confidence interval", "A range computed with a method that, in many samples, contains the population mean in about 95% of the cases. Not a range with 95% of the values."),
      c("Pearson's r", "Strength and direction of a straight-line relation, from −1 to 1."),
      c("Spearman's rho", "The same for the ranks: for a relation that only goes up or down, and less sensitive to extreme values."),
      c("Regression line", "The straight line y = b₀ + b₁·x with the smallest sum of squared vertical distances to the points."),
      c("Cross table", "Counts for each combination of the categories of two variables."),
      c("Cram\u00e9r's V", "Strength of the association in a cross table, from 0 (none) to 1 (complete)."),
      c("Likert item", "A statement with ordered answers, e.g. 1 = totally disagree to 5 = totally agree."),
      c("Dummy", "A variable with the values 0 and 1: 1 for one category, 0 for all other categories (the reference). With a dummy as x, the regression line compares the means of two groups.")),
    # sidebar
    h_data = "Data",
    source = "Source of the data",
    src_upload = "Upload a CSV file",
    src_type = "Type numbers",
    src_example = "Example data",
    example = "Example",
    ex_title = c(course = "Course evaluation (Likert items)", body = "Height and weight",
                 webshop = "Webshop orders", complaints = "Customer complaints",
                 errors = "Measurements with errors", revenue = "Monthly revenue of two stores",
                 anscombe = "Anscombe's quartet"),
    ex_info = c(course = "120 students rate a course on five statements, coded 1 to 5 with labels. Lesson: ordinal data, the Likert chart, and the question whether you may average codes.",
                body = "200 adults. Lesson: roughly normal data; mean and median lie close together; scatter plot of height and weight.",
                webshop = "300 orders. Lesson: right-skewed data; the mean is larger than the median; a few genuinely large orders.",
                complaints = "250 complaints. Lesson: nominal data; bar chart or pie chart, Pareto chart, and a heatmap of category and channel.",
                errors = "60 participants. The data contain a few errors that you can find with tables and graphs. Lesson: look before you compute.",
                revenue = "48 months for two stores. Lesson: a line chart over time shows trend and season.",
                anscombe = "Four small data sets (I to IV) of 11 points each, made by the statistician Francis Anscombe (1973). The four sets have nearly the same mean and SD of x and of y, the same r and the same regression line, but very different scatter plots. Lesson: look before you compute. In the scatter plot, choose Colour by group: Set."),
    ex_slug = c(course = "course_evaluation", body = "height_weight", webshop = "webshop_orders",
                complaints = "complaints", errors = "measurements_with_errors", revenue = "monthly_revenue",
                anscombe = "anscombe_quartet"),
    note_example = "Simulated data: no real persons.",
    note_example_anscombe = "Constructed data (Anscombe, 1973, The American Statistician): no real persons.",
    download_example = "Download this example (CSV)",
    note_download_ex = "Open the file in your statistics software to compare.",
    note_codes_ex = "Codes are saved without their labels.",
    file_example = "example_%s.csv",
    file = "CSV file (.csv or .txt)",
    browse = "Browse...",
    missing_code = "Code for missing values (optional)",
    note_missing = "More than one code: separate them with a semicolon, e.g. -99; 999.",
    note_upload = c("Separator (comma, semicolon or tab) and decimal mark are found automatically. From Excel: save as CSV.",
                    "Do not upload files with names, student numbers or other personal data."),
    type_name = "Name of the variable",
    type_values = "Numbers",
    note_type = "Separate the numbers with spaces, line breaks or semicolons. Decimals with a point or a comma.",
    status = "%d rows, %d variables",
    h_settings = "Settings",
    decimals = "Decimals in tables",
    qmethod = "Method for quartiles",
    q_type7 = "Interpolation (common in statistics software)",
    q_halves = "Median of each half",
    show_est = "Show estimation (SE, CI)",
    note_est = "Estimation says something about the population the data come from, provided the data are a random sample of it. Switched off, the app only describes the data.",
    # messages about the data
    msg_no_data = "Upload a CSV file, type numbers or choose example data in the sidebar.",
    err_read = "The file could not be read as a CSV file.",
    err_empty = "The file contains no rows with data.",
    err_type = "Not a number: %s",
    err_type_few = "Type at least 2 numbers.",
    # data tab
    card_vars = "Variables and measurement levels",
    col_var = "Variable",
    col_level = "Measurement level",
    col_distinct = "Distinct values",
    col_missing = "Missing",
    col_first = "First values",
    lev = c(nominal = "Nominal", ordinal = "Ordinal", scale = "Scale (interval or ratio)", identifier = "Identifier (not analysed)"),
    notes_levels = c("Nominal: categories without an order (e.g. programme, sex).",
                     "Ordinal: categories with an order (e.g. disagree - neutral - agree).",
                     "Scale (interval or ratio): numbers with equal distances (e.g. age, income, weight).",
                     "Identifier: a name or code per case. Not analysed; can be used to label points in a boxplot."),
    card_order = "Categories: order, codes and labels",
    order_var = "Variable",
    order_text = "One category per line, from first (lowest) to last (highest)",
    order_apply = "Apply order",
    order_reset = "Back to standard order",
    order_none = "There are no nominal or ordinal variables.",
    err_order = "The list must contain each category exactly once.",
    codes_switch = "Treat as codes 1 to %d (in this order)",
    note_codes = "The categories become the numbers 1 to %d in the order above, with the category as label. The variable can then also be used in Descriptive statistics.",
    labels_text = "Labels: one per line, as code = label",
    labels_apply = "Apply labels",
    labels_reset = "Remove labels",
    note_labels = "The order follows the codes. A code without a label is shown as a number. The labels are used in tables and graphs.",
    err_label_line = "Line not understood: '%s'. Use code = label, e.g. 1 = Strongly disagree.",
    dummy_head = "Dummy (0/1)",
    dummy_cat = "Category with code 1",
    dummy_make = "Make dummy",
    dummy_note = "A new variable that is 1 for this category and 0 for all other categories (the reference); a missing value stays missing. Use it, for example, as x in a scatter plot: the regression line then compares the means of two groups.",
    dummy_exists = "Dummies of this variable: %s",
    dummy_remove = "Remove the dummies of this variable",
    dummy_dup = "This dummy already exists.",
    dummy_name = "%s: %s (0/1)",
    dummy_rest = "Other categories",
    lev_dummy = "Dummy (0/1)",
    card_dummies = "Dummies made in the app",
    warn_suspect = "Check '%s': the value %s occurs %d times and lies far from the other values. Is it a code for missing values? Then enter it under 'Code for missing values' in the sidebar.",
    card_preview = "Data: first %d of %d rows",
    # descriptive tab
    card_options = "Options",
    vars = "Variables (numbers)",
    split = "Split by",
    none = "(none)",
    blk = c(centre = "Central tendency", spread = "Dispersion", position = "Position",
            shape = "Shape", est = "Estimation"),
    st = c(n = "Valid", missing = "Missing", mean = "Mean", median = "Median", mode = "Mode",
           sd = "Std. deviation", variance = "Variance", cv = "Coefficient of variation",
           mad = "MAD", mad_robust = "MAD robust", iqr = "IQR", range = "Range",
           min = "Minimum", max = "Maximum", quartiles = "Quartiles",
           q1 = "25th percentile", q2 = "50th percentile", q3 = "75th percentile",
           skew = "Skewness", kurt = "Kurtosis", se_mean = "Std. error of mean",
           ci = "95% CI of mean", ci_l = "95% CI mean, lower", ci_u = "95% CI mean, upper"),
    pct_label = "%sth percentile",
    pcts = "Extra percentiles (e.g. 10 90)",
    transpose = "Transpose table",
    freq_vars = "Frequency tables for",
    card_table = "Descriptive statistics",
    download_table = "Download table (CSV)",
    file_table = "descriptive_statistics.csv",
    foot_mode_multi = "* More than one mode; the smallest is shown.",
    foot_mode_none = "No mode: every value occurs only once.",
    foot_ordinal = "Caution, ordinal variable (%s): the mean and the standard deviation treat the codes as numbers with equal distances, as if the step from 1 to 2 is as large as the step from 4 to 5. That is an assumption. The median and the quartiles do not need it.",
    foot_codes = "Codes of %s: %s.",
    foot_nogroup = "%s: %d value(s) without a value on '%s' are left out.",
    foot_quart = "Quartiles and IQR: method '%s'.",
    foot_kurt = "Kurtosis is shown as excess kurtosis: a normal distribution has 0.",
    foot_dummy = "Dummy (%s): the mean is the proportion of cases with code 1.",
    foot_cv = "Coefficient of variation: only meaningful for values above 0 on a ratio scale (with a true zero, e.g. weight or price). The app cannot check the scale: 'Scale' can be interval or ratio.",
    warn_cv = "Caution (%s): the variable has values of 0 or below. The coefficient of variation is not meaningful here.",
    foot_ci = "95% CI: if many samples were drawn and this interval were computed for each, about 95% of the intervals would contain the population mean. It is not a range that contains 95% of the values.",
    card_freq = "Frequency tables",
    fr = c(code = "Code", cat = "Category", count = "Frequency", pct = "Percent", valid = "Valid percent",
           cum = "Cumulative percent", missing = "Missing", total = "Total"),
    msg_choose_var = "Choose one or more variables with numbers (scale or ordinal).",
    msg_no_numeric = "The data contain no variables with numbers.",
    msg_no_cat = "The data contain no nominal or ordinal variables.",
    card_centre = "Mean, median and middle 50%%: %s",
    note_centre = "Each dot is one value. The variable shown is the first one chosen under 'Variables'.",
    card_explain = "How is this computed?",
    ex_stat = "Statistic",
    ex_var = "Variable",
    ex_group = "Group",
    # visualisation tab
    plot_type = "Type of graph",
    grp_one = "One variable with numbers",
    grp_two = "Two variables with numbers",
    grp_time = "Course over time",
    grp_cat1 = "One categorical variable",
    grp_cat2 = "Two categorical variables",
    grp_items = "Several items with the same answer scale",
    pt = c(distribution = "Histogram and density", dot = "Dot plot", qq = "Q-Q plot",
           box = "Boxplot, violin and points", rain = "Raincloud plot",
           interval = "Interval plot (95% CI)", scatter = "Scatter plot",
           barpie = "Bar chart and pie chart", pareto = "Pareto chart",
           likert = "Likert chart", heatmap = "Tile heatmap", line = "Line chart over time",
           stacked = "Stacked bar chart (100%)"),
    vis_var = "Variable",
    time_var = "Time (x-axis)",
    bins_auto = "Automatic number of bins",
    bins = "Number of bins",
    show_dens = "Show density curve",
    show_norm = "Show normal curve (same mean and SD)",
    p_norm_caption = "Dashed line: normal distribution with the same mean and SD",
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
    norm_explain = "What is a normal distribution?",
    norm_explain_text = c("A normal distribution is a symmetric, bell-shaped distribution. Mean, median and mode are equal, and the shape is fully determined by the mean and the standard deviation.",
                          "About 68% of the values lie within 1 SD of the mean, about 95% within 2 SD and 99.7% within 3 SD (the 68-95-99.7 rule).",
                          "It is a model, not a requirement for your data. Many real variables are not normal: amounts and waiting times are often skewed to the right, scores close to a maximum often skewed to the left, and a Likert item has only a few values.",
                          "In descriptive statistics the normal distribution is a reference: how does my distribution differ from it? Symmetric or skewed, heavier or lighter tails, one peak or two?",
                          "That helps to choose the numbers: close to normal, the mean and the SD describe the data well; clearly skewed or with outliers, the median and the IQR often describe them better.",
                          "The dashed curve and the Q-Q plot compare your data with a normal distribution with the same mean and SD. The app on data integrity looks at shape in more detail. Later, for estimation and testing, the normal distribution comes back, mostly for the distribution of the sample mean."),
    show_box = "Box",
    show_violin = "Violin",
    show_points = "Points",
    label_out = "Label outliers",
    label_by = "Label with",
    row_number = "Row number",
    horizontal = "Horizontal",
    sc_x = "Variable on the x-axis",
    sc_y = "Variable on the y-axis",
    sc_group = "Colour by group",
    sc_line = "Line",
    line_ch = c(none = "None", lm = "Straight line (least squares)", smooth = "Smooth curve (lowess)"),
    sc_marg = "Distributions in the margins",
    marg_ch = c(none = "None", density = "Density", hist = "Histogram"),
    sc_corr = "Correlation coefficient",
    corr_ch = c(pearson = "Pearson (r)", spearman = "Spearman (ρ)"),
    sc_band = "Show 95% confidence band of the line",
    sc_tab = c(group = "Group", n = "n", r = "r (Pearson)", rho = "ρ (Spearman)", r2 = "R²",
               eq = "Regression line", ci_r = "95% CI of r", ci_rho = "95% CI of ρ",
               ci_b0 = "95% CI of b₀", ci_b1 = "95% CI of b₁"),
    sc_notes = c("r describes only the linear association: how well the points fit a straight line. A curved pattern can have an r close to 0. Association is not causation.",
                 "The regression line predicts y from x (least squares). Swap the axes and the equation changes, but r stays the same. R² is the share of the variance of y that the line explains."),
    sc_note_rho = "Spearman's ρ is Pearson's r computed on the ranks: it describes a rising or falling (monotone) association and is less sensitive to outliers and skewness. The regression line is still computed on the values themselves.",
    sc_note_ci = "95% CI: if many samples were drawn, about 95% of such intervals would contain the value in the population. CI of r via Fisher's z-transformation; CI of b₀ and b₁ via the t-distribution with n − 2 degrees of freedom.",
    sc_note_ci_rho = "The CI of ρ is an approximation (Fisher's z with standard error √(1.06 / (n − 3))).",
    sc_note_band = "The band is the 95% CI of the line: of the mean of y at each value of x. It does not show where the points lie; most points fall outside the band.",
    sc_note_dummy = "x is a dummy (0/1). Mean of %s: %s with code 0 (%s) and %s with code 1 (%s); difference %s. With a dummy as x, b\u2080 is the mean of the group with code 0 and b\u2081 is the difference between the two means: the regression line compares two groups.",
    sc_note_dummy_split = "x is a dummy (0/1): per group, b\u2080 is the mean of y with code 0 and b\u2081 is the difference between the means with code 1 and code 0.",
    sc_note_dummy_jitter = "The points are spread out sideways (or up and down for a dummy on the y-axis) so that they do not overlap; the line is computed on the values 0 and 1.",
    sc_note_dummy_y = "y is a dummy (0/1): the mean of y is the proportion with code 1, and the line predicts that proportion. A straight line can predict values below 0 or above 1.",
    sc_note_ordinal = "Caution, ordinal variable (%s): r and the regression line treat the codes as numbers with equal distances. Spearman's ρ does not need that assumption.",
    sc_explain = "How are r and the regression line computed?",
    rank_x = "rank x",
    rank_y = "rank y",
    p_eq_line = "Line: %s",
    p_smooth_few = "Smooth curve left out where there are fewer than 10 different x-values.",
    exr = list(
      intro_r = "Pearson's r measures how well the points fit a straight line: from −1 (perfectly falling) via 0 to +1 (perfectly rising).",
      table_intro = "Deviations from the means x̄ = %s and ȳ = %s. A positive product means that x and y deviate in the same direction (rows in the order of the file):",
      r = "r = Σ(x − x̄)(y − ȳ) / √(Σ(x − x̄)² · Σ(y − ȳ)²) = %s / √(%s · %s) = %s",
      b1 = "b₁ = Σ(x − x̄)(y − ȳ) / Σ(x − x̄)² = %s / %s = %s",
      b1_alt = "The same as b₁ = r · s_y / s_x = %s · %s / %s = %s.",
      b0 = "b₀ = ȳ − b₁ · x̄ = %s − %s · %s = %s",
      eq = "Regression line: %s",
      r2 = "R² = r² = %s² = %s: %s%% of the variance of y is explained by the line.",
      intro_rho = "Spearman's ρ is Pearson's r computed on the ranks of x and of y. Equal values get the mean of their ranks.",
      rank_intro = "Values and their ranks (rows in the order of the file):",
      rho = "ρ = r of the ranks = %s",
      reg_note = "The regression line is computed on the values themselves, not on the ranks:",
      ci_r = c("95%% CI of r via Fisher's z: z = atanh(r) = %s, SE = 1 / √(n − 3) = %s.",
               "z ± 1.96 · SE = [%s; %s]; back with tanh: [%s; %s]."),
      ci_rho = "95%% CI of ρ via Fisher's z (approximation): z = atanh(ρ) = %s, SE = √(1.06 / (n − 3)) = %s.",
      ci_b = c("Residual standard deviation s_e = √(Σ(y − ŷ)² / (n − 2)) = %s; t with n − 2 = %d degrees of freedom = %s.",
               "SE(b₁) = s_e / √Σ(x − x̄)² = %s; 95%% CI of b₁ = %s ± %s · %s = [%s; %s].",
               "SE(b₀) = s_e · √(1/n + x̄² / Σ(x − x̄)²) = %s; 95%% CI of b₀ = %s ± %s · %s = [%s; %s]."),
      too_few = "Too few pairs of values (or no variation in x or y) to compute this."
    ),
    cat_var = "Variable",
    bar_show = "Show",
    bar_ch = c(count = "Counts", pct = "Percentages"),
    items = "Items (same answer scale)",
    hm_row = "Groups (rows or bars)",
    hm_col = "Outcome (columns or segments)",
    hm_cells = "Cells",
    cells_ch = c(count = "Counts", row = "Row percentages", col = "Column percentages"),
    edit_head = "Edit graph",
    ed_xt = "Title x-axis",
    ed_yt = "Title y-axis",
    ed_xmin = "x-axis from",
    ed_xmax = "x-axis to",
    ed_ymin = "y-axis from",
    ed_ymax = "y-axis to",
    ed_reset = "Reset",
    note_edit = "Leave a field empty for the standard value. Ranges apply to axes with numbers.",
    download_png = "Download graph (PNG)",
    msg_need_est = "The interval plot shows estimation. Switch on 'Show estimation' in the sidebar.",
    msg_need_num = "Choose a variable with numbers.",
    msg_need_two = "Choose two different variables with numbers.",
    msg_need_cat = "Choose a nominal or ordinal variable.",
    msg_need_two_cat = "Choose two different nominal or ordinal variables.",
    msg_need_items = "Choose one or more ordinal variables with the same categories.",
    msg_items_differ = "The chosen items do not have the same categories. Choose items with the same answer scale.",
    msg_too_many = "Too many categories (more than %d).",
    msg_too_few = "Too few values to draw this graph.",
    msg_need_time = "Choose a time variable or the row number.",
    notes = list(
      distribution = c("The bars show how many values fall in each bin, as a density so that a curve fits on the same scale.",
                       "The shape depends on the number of bins: try a few. The highest bar contains the most frequent values.",
                       "Look at the bars first. Then switch on the density curve or the normal curve to compare the shape."),
      dot = c("Each dot is one value. Dots of the same (or nearly the same) value are stacked.",
              "The height of a stack shows how often the value occurs."),
      qq = c("Each point is one value: its standardised value z (vertical) against the z that is expected for a normal distribution (horizontal).",
             "Points close to the line: the data look like a normal distribution.",
             "A curve (banana shape) points to skewness. An S-shape points to heavier or lighter tails than a normal distribution.",
             "In small samples the points deviate more from the line, even when the population is normal."),
      box = c("Box: from Q1 to Q3, the middle 50% of the values. Line in the box: the median.",
              "Whiskers: up to the most extreme value within 1.5 x IQR from the box. Dots beyond the whiskers: possible outliers.",
              "Violin: the density curve, mirrored. Points: all values, spread out sideways so that they do not overlap."),
      rain = c("Cloud: the density curve. Box: quartiles and median (whiskers up to 1.5 x IQR). Rain: all values.",
               "One picture with the shape, the summary and the raw data."),
      interval = c("Dot: the mean. Line: the 95% confidence interval for the population mean.",
                   "If many samples were drawn, about 95% of such intervals would contain the population mean. The interval does not show where 95% of the values lie: compare it with the boxplot."),
      scatter = c("Each point is one case: its value on the x-axis and on the y-axis.",
                  "With more than 3 groups, each group gets its own panel instead of a colour; the margins are then not shown."),
      barpie = c("Compare the two charts: in which can you see the differences between the categories best?",
                 "Lengths along a common baseline (bars) are easier to compare than angles and areas (slices)."),
      pareto = c("Bars: percentage per category, from large to small. Line: cumulative percentage. Both on the same axis.",
                 "Dashed line: 80%. Often a few categories account for most of the cases."),
      likert = c("Each bar is one item. Left of 0: disagree, right of 0: agree. The neutral answer is split in half around 0.",
                 "The items are sorted by the percentage that agrees. Missing answers are left out."),
      heatmap = c("Each tile is a combination of two categories. The darker the tile, the higher the number or percentage.",
                  "Row percentages add up to 100% per row, column percentages per column.",
                  "The tile heatmap is a coloured cross table: see the table below the graph."),
      stacked = c("Each bar is one group and adds up to 100%: the segments show how the outcome is divided within that group (row percentages).",
                  "Compare the groups by the length of the segments. The number of cases per group is next to its name."),
      line = c("The line connects the values in the order of time. With a group: one line per group.",
               "Without a time variable the row number is used: the order in the file. That helps to spot jumps, drift or input errors.",
               "If several values belong to the same moment, the line runs through all of them; a mean per moment is then clearer.",
               "Dates written with the day first are read as day-month-year: 03/04/2024 is 3 April 2024. Check this if your file writes the month first.")
    ),
    # explanations: How is this computed?
    ex_more = "... and %d more",
    ex_pos = "position",
    ex_val = "value",
    ex_nr = "nr.",
    ex_sum = "Sum",
    ex = list(
      mean = c("The mean is the sum of all values divided by the number of values.",
               "x̄ = Σx / n = %s / %d = %s",
               "Σx = %s = %s",
               "Sensitive to extreme values: one very large value pulls the mean towards it."),
      median_intro = "The median is the middle value of the sorted values: half of the values are lower, half are higher.",
      median_odd = "n = %d is odd: the median is value number (n + 1) / 2 = %d: Mdn = %s.",
      median_even = "n = %d is even: the median is the mean of values number %d and %d: (%s + %s) / 2 = %s.",
      median_note = "Less sensitive to extreme values than the mean.",
      sorted = "Sorted values (n = %d). The highlighted positions are used:",
      mode = "The mode is the value that occurs most often.",
      mode_one = "%s occurs %d times; no other value occurs as often.",
      mode_multi = "%d values occur %d times each: %s. The smallest is shown in the table.",
      mode_none = "Every value occurs only once: there is no mode.",
      mode_note = "For measurements with many decimals (weight, time) the mode is often not informative; use the histogram instead.",
      mode_cols = c("Value", "Frequency"),
      sd = c("Each value minus the mean x̄ = %s gives its deviation x − x̄. Squared, all deviations become positive (rows in the order of the file):",
             "Sum of squared deviations: Σ(x − x̄)² = %s",
             "Variance: s² = Σ(x − x̄)² / (n − 1) = %s / %d = %s",
             "Standard deviation: s = √s² = √%s = %s",
             "The SD is in the unit of the data, the variance in squared units. Dividing by n − 1 instead of n corrects for the fact that the deviations are taken from the sample mean."),
      cv = c("CV = s / x̄ = %s / %s = %s",
             "Relative spread: the SD as a fraction of the mean. Only meaningful for positive values on a ratio scale (weight, price), not for e.g. temperature in °C."),
      mad = c("Median Mdn = %s. Absolute deviations |x − Mdn|, sorted (n = %d); the middle one is the MAD:",
              "MAD = median of the absolute deviations from the median: median(|x − Mdn|) = %s.",
              "Robust: one or two extreme values hardly change the MAD."),
      mad_robust = c("MAD robust = 1.4826 × MAD = 1.4826 × %s = %s.",
                     "The factor 1.4826 makes the MAD comparable with the SD when the data are normally distributed. Here SD = %s."),
      q_type7 = c("Q1 lies at position 1 + 0.25 × (n − 1) = %s in the sorted values, Q3 at position 1 + 0.75 × (n − 1) = %s.",
                  "Between two positions the value is interpolated. This is the usual method of statistics software. By hand, the median of each half is often used; that can give slightly different values, especially with a small n."),
      q_halves = c("The sorted values are split into a lower and an upper half of %d values each (with an odd n the median is left out).",
                   "Q1 is the median of the lower half, Q3 the median of the upper half. Textbooks often use this method; statistics software usually interpolates, which can give slightly different values."),
      q_interp = "%s = x(%d) + %s × (x(%d) − x(%d)) = %s + %s × (%s − %s) = %s",
      q_exact = "%s = x(%d) = %s",
      q_halves_pos = "Lower half: positions 1 to %d; upper half: positions %d to %d.",
      inputs = "Input: n = %d, mean x̄ = %s, standard deviation s = %s.",
      quart = c("Q1 = %s, Mdn = %s, Q3 = %s.",
                "IQR = Q3 − Q1 = %s − %s = %s.",
                "The middle 50% of the values lie between Q1 and Q3."),
      range = c("Range = maximum − minimum = %s − %s = %s.",
                "Depends only on the two most extreme values."),
      skew = c("Skewness describes how asymmetric the distribution is.",
               "0: symmetric. Positive: a long tail to the right (towards the high values); the mean is then usually larger than the median. Negative: a long tail to the left.",
               "Here: mean %s, median %s.",
               "Computation: g1 = m3 / m2^(3/2), where m2 and m3 are the means of (x − x̄)² and (x − x̄)³. Corrected for the sample size: G1 = g1 × √(n(n − 1)) / (n − 2) = %s.",
               "Rule of thumb: |skewness| below 0.5: roughly symmetric; 0.5 to 1: moderately skewed; above 1: strongly skewed. This value: %s."),
      skew_class = c("roughly symmetric", "moderately skewed", "strongly skewed"),
      kurt = c("Kurtosis describes the tails: how often extreme values occur compared with a normal distribution.",
               "It is shown as excess kurtosis: a normal distribution has 0. Positive: heavier tails (more extreme values). Negative: lighter tails.",
               "Kurtosis says little about how pointed the peak is.",
               "Computation: g2 = m4 / m2² − 3. Corrected for the sample size: G2 = ((n + 1) g2 + 6)(n − 1) / ((n − 2)(n − 3)) = %s."),
      se_mean = c("SE = s / √n = %s / √%d = %s.",
                  "The SE describes how much the mean would vary from sample to sample. A larger sample gives a smaller SE."),
      ci = c("95%% CI = x̄ ± t × SE, with t from the t-distribution with n − 1 = %d degrees of freedom: t = %s.",
             "= %s ± %s × %s = [%s; %s].",
             "With a large n, t is close to 1.96.",
             "Interpretation: if many samples were drawn and this interval were computed for each, about 95% of the intervals would contain the population mean. It is not a range that contains 95% of the values."),
      too_few = "Too few values to compute this statistic."
    ),
    # plot texts (ASCII only)
    p_density = "Density",
    p_count = "Count",
    p_percent = "Percent",
    p_all = "All",
    p_hist = "Histogram",
    p_hist_dens = "Histogram and estimated density",
    p_dot = "Dot plot: each dot is one value",
    p_qq = "Q-Q plot: observed against normal distribution",
    p_qq_x = "Expected z (normal distribution)",
    p_qq_y = "Observed z",
    p_box = "Boxplot",
    p_rain = "Raincloud plot",
    p_interval = "Mean with 95% confidence interval",
    p_mean = "mean",
    p_median = "median",
    p_iqr = "middle 50% (Q1 to Q3)",
    p_scatter = "Scatter plot",
    p_bar = "Bar chart",
    p_pie = "Pie chart",
    p_pie_many = "A pie chart with more than %d\ncategories is hard to read.",
    p_pareto = "Pareto chart",
    p_per_cat = "per category",
    p_cum = "cumulative",
    p_likert = "Percentage of respondents per answer",
    p_likert_x = "Percent (left: disagree, right: agree)",
    p_heat = "Tile heatmap",
    p_stacked = "Percentage per group",
    p_stacked_x = "Percent within the group",
    msg_too_many_seg = "Too many categories in the outcome for colours that can be told apart (more than %d).",
    ct_head = "Cross table",
    ct_total = "Total",
    ct_note = c(count = "Cells: counts. Totals: number of cases per row and per column.",
                row = "Cells: count (row percentage). The bottom row shows how the outcome is divided over all cases.",
                col = "Cells: count (column percentage). The right column shows how the groups are divided over all cases."),
    cv_line = "Cram\u00e9r's V = %s: %s association (rule of thumb for a table of this size).",
    cv_class = c("no or a negligible", "a small", "a moderate", "a large"),
    cv_calc = "Computed: expected count per cell E = row total \u00d7 column total / n; \u03c7\u00b2 = \u03a3 (O \u2212 E)\u00b2 / E = %s; V = \u221a(\u03c7\u00b2 / (n \u00b7 (k \u2212 1))) = \u221a(%s / (%d \u00b7 %d)) = %s, with k = the smaller number of rows or columns (%d).",
    cv_note = "Cram\u00e9r's V describes the strength of the association between two categorical variables, from 0 (none) to 1 (complete). It says nothing about the direction and is not a test. Empty rows and columns are left out.",
    p_n = "n = %d",
    p_missing_left = "%d missing values left out",
    p_nogroup = "%d without a group left out",
    p_line_time = "Values over time",
    p_line_row = "Values in the order of the file",
    # example data (simulated)
    exd = list(
      course_groups = c("Full-time", "Part-time"),
      course_answers = c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree"),
      course_names = c("Mode of study", "Hours per week", "Exam grade", "Lectures were clear", "Workload was reasonable",
                       "Materials were useful", "Feedback was timely", "Would recommend the course"),
      body_names = c("Sex", "Height (cm)", "Weight (kg)"),
      body_sex = c("Female", "Male"),
      web_names = c("Order value (EUR)", "Number of items", "Channel", "Customer"),
      web_channel = c("App", "Website"),
      web_customer = c("New", "Returning"),
      comp_names = c("Category", "Channel", "Handling time (days)"),
      comp_cat = c("Late delivery", "Damaged product", "Wrong item", "Billing", "Customer service",
                   "Website", "Returns", "Other"),
      comp_channel = c("Email", "Phone", "Chat", "Social media"),
      err_names = c("Participant", "Group", "Age (years)", "Weight (kg)", "Reaction time (ms)"),
      rev_names = c("Month", "Store", "Revenue (EUR x 1000)"),
      ans_names = c("Set", "x", "y")
    )
  ),
  nl = list(
    dec = ",",
    window_title = "Beschrijvende statistiek: data beschrijven en zichtbaar maken",
    title = "Beschrijvende statistiek",
    tab_data = "Data",
    tab_desc = "Beschrijvende statistiek",
    tab_vis = "Visualisatie",
    # start page
    tab_start = "Start",
    start_intro = c("Deze app helpt je om data te beschrijven, in grafieken en in getallen. Begin bij de data, bekijk dan de verdelingen, en vat ze daarna samen in getallen.",
                    "Schatten (standaardfout en betrouwbaarheidsinterval) zit achter de schakelaar 'Toon schatting' in de zijbalk. Die staat aan het begin uit."),
    start_click = "Klik op een stap om het tabblad te openen.",
    start_steps = list(
      list(tab = "data", q = "Wat staat er in het bestand?", tech = "Meetniveau, volgorde en labels van de categorieën, dummy's (0/1), codes voor ontbrekende waarden."),
      list(tab = "vis", q = "Hoe zien de verdelingen eruit?", tech = "Eén variabele tegelijk en twee variabelen samen: numeriek, in de tijd, categorisch, items met dezelfde antwoordschaal. Vergeleken met een normale verdeling."),
      list(tab = "desc", q = "Welke getallen vatten ze samen?", tech = "Centrum, spreiding, positie en vorm, gekozen op basis van wat je zag; frequentietabellen; hoe elk getal wordt berekend.")),
    start_principles_head = "Drie principes",
    start_principles = c("Eerst kijken, dan rekenen: bekijk de verdelingen, één voor één en twee aan twee, voordat je kengetallen kiest. Een grafiek laat zien wat één getal verbergt.",
                         "Het meetniveau bepaalt welke statistieken zinvol zijn. Een gemiddelde van categorieën betekent niets, en bij ordinale codes rust het op een aanname.",
                         "Rapporteer n en het aantal ontbrekende waarden, en geef een maat voor het centrum samen met een maat voor de spreiding."),
    glossary_head = "Begrippenlijst",
    glossary = list(
      c("Meetniveau", "Scale (interval of ratio: getallen met gelijke afstanden), ordinaal (geordende categorieën) of nominaal (categorieën zonder volgorde)."),
      c("Gemiddelde", "De som van de waarden gedeeld door n. Gevoelig voor extreme waarden."),
      c("Mediaan", "De middelste waarde na sorteren: de helft van de waarden is lager, de helft hoger."),
      c("Modus", "De waarde die het vaakst voorkomt."),
      c("Standaardafwijking (SD)", "De gebruikelijke afstand van de waarden tot het gemiddelde. De wortel uit de variantie."),
      c("Variantie", "Het gemiddelde van de gekwadrateerde afwijkingen van het gemiddelde (gedeeld door n − 1)."),
      c("Variatieco\u00ebffici\u00ebnt", "SD gedeeld door het gemiddelde: de spreiding ten opzichte van het niveau. Alleen voor waarden boven 0."),
      c("Kwartielen en IKA", "Q1, de mediaan en Q3 verdelen de gesorteerde waarden in vier gelijke delen. IKA = Q3 − Q1: de breedte van de middelste 50%."),
      c("MAD", "Mediaan van de absolute afwijkingen: de mediaan van de afstanden tot de mediaan. Wordt nauwelijks beïnvloed door extreme waarden."),
      c("Bereik", "Hoogste min laagste waarde."),
      c("Scheefheid", "Asymmetrie. Positief: een lange staart naar rechts; negatief: een lange staart naar links."),
      c("Kurtosis", "Het gewicht van de staarten vergeleken met een normale verdeling (0). Positief: meer extreme waarden."),
      c("Normale verdeling", "Een symmetrische, klokvormige verdeling, helemaal bepaald door gemiddelde en SD. Ongeveer 68%, 95% en 99,7% van de waarden ligt binnen 1, 2 en 3 SD van het gemiddelde. Een referentie, geen eis."),
      c("z-score", "Hoeveel standaardafwijkingen een waarde van het gemiddelde ligt: z = (x \u2212 gemiddelde) / SD."),
      c("Standaardfout (SE)", "Hoeveel het steekproefgemiddelde zou variëren tussen steekproeven: SD / √n."),
      c("95%-betrouwbaarheidsinterval", "Een interval, berekend met een methode die in veel steekproeven in ongeveer 95% van de gevallen het populatiegemiddelde bevat. Geen gebied met 95% van de waarden."),
      c("Pearsons r", "Sterkte en richting van een rechtlijnig verband, van −1 tot 1."),
      c("Spearmans rho", "Hetzelfde voor de rangnummers: voor een verband dat alleen stijgt of daalt, en minder gevoelig voor extreme waarden."),
      c("Regressielijn", "De rechte lijn y = b₀ + b₁·x met de kleinste som van gekwadrateerde verticale afstanden tot de punten."),
      c("Kruistabel", "Aantallen voor elke combinatie van de categorieën van twee variabelen."),
      c("Cram\u00e9rs V", "Sterkte van de samenhang in een kruistabel, van 0 (geen) tot 1 (volledig)."),
      c("Likert-item", "Een stelling met geordende antwoorden, bijvoorbeeld 1 = helemaal oneens tot 5 = helemaal eens."),
      c("Dummy", "Een variabele met de waarden 0 en 1: 1 voor één categorie, 0 voor alle andere categorieën (de referentie). Met een dummy als x vergelijkt de regressielijn de gemiddelden van twee groepen.")),
    h_data = "Data",
    source = "Bron van de data",
    src_upload = "Upload een CSV-bestand",
    src_type = "Typ getallen in",
    src_example = "Voorbeelddata",
    example = "Voorbeeld",
    ex_title = c(course = "Cursusevaluatie (Likert-items)", body = "Lengte en gewicht",
                 webshop = "Bestellingen van een webshop", complaints = "Klachten van klanten",
                 errors = "Metingen met fouten", revenue = "Maandomzet van twee winkels",
                 anscombe = "Kwartet van Anscombe"),
    ex_info = c(course = "120 studenten beoordelen een cursus op vijf stellingen, gecodeerd 1 tot en met 5 met labels. Les: ordinale data, het Likertdiagram, en de vraag of je codes mag middelen.",
                body = "200 volwassenen. Les: ongeveer normaal verdeelde data; gemiddelde en mediaan liggen dicht bij elkaar; spreidingsdiagram van lengte en gewicht.",
                webshop = "300 bestellingen. Les: rechtsscheve data; het gemiddelde is groter dan de mediaan; een paar echt grote bestellingen.",
                complaints = "250 klachten. Les: nominale data; staafdiagram of cirkeldiagram, Paretodiagram, en een tegeldiagram van categorie en kanaal.",
                errors = "60 deelnemers. De data bevatten een paar fouten die je met tabellen en grafieken kunt vinden. Les: eerst kijken, dan rekenen.",
                revenue = "48 maanden voor twee winkels. Les: een lijngrafiek in de tijd laat trend en seizoen zien.",
                anscombe = "Vier kleine datasets (I tot en met IV) van elk 11 punten, gemaakt door de statisticus Francis Anscombe (1973). De vier sets hebben bijna hetzelfde gemiddelde en dezelfde SD van x en van y, dezelfde r en dezelfde regressielijn, maar heel verschillende spreidingsdiagrammen. Les: eerst kijken, dan rekenen. Kies bij het spreidingsdiagram Kleur naar groep: Set."),
    ex_slug = c(course = "cursusevaluatie", body = "lengte_gewicht", webshop = "webshop_bestellingen",
                complaints = "klachten", errors = "metingen_met_fouten", revenue = "maandomzet",
                anscombe = "kwartet_van_anscombe"),
    note_example = "Gesimuleerde data: geen echte personen.",
    note_example_anscombe = "Geconstrueerde data (Anscombe, 1973, The American Statistician): geen echte personen.",
    download_example = "Download dit voorbeeld (CSV)",
    note_download_ex = "Open het bestand in je statistiekprogramma om te vergelijken.",
    note_codes_ex = "Codes worden zonder labels opgeslagen.",
    file_example = "voorbeeld_%s.csv",
    file = "CSV-bestand (.csv of .txt)",
    browse = "Bladeren...",
    missing_code = "Code voor ontbrekende waarden (optioneel)",
    note_missing = "Meer dan één code: scheid ze met een puntkomma, bv. -99; 999.",
    note_upload = c("Scheidingsteken (komma, puntkomma of tab) en decimaalteken worden automatisch herkend. Vanuit Excel: opslaan als CSV.",
                    "Upload geen bestanden met namen, studentnummers of andere persoonsgegevens."),
    type_name = "Naam van de variabele",
    type_values = "Getallen",
    note_type = "Scheid de getallen met spaties, enters of puntkomma's. Decimalen met een punt of een komma.",
    status = "%d rijen, %d variabelen",
    h_settings = "Instellingen",
    decimals = "Decimalen in tabellen",
    qmethod = "Methode voor kwartielen",
    q_type7 = "Interpolatie (gangbaar in statistiekprogramma's)",
    q_halves = "Mediaan van elke helft",
    show_est = "Toon schatting (SE, BI)",
    note_est = "Schatting zegt iets over de populatie waar de data vandaan komen, als de data daaruit een aselecte steekproef zijn. Uitgeschakeld beschrijft de app alleen de data.",
    msg_no_data = "Upload een CSV-bestand, typ getallen in of kies voorbeelddata in de zijbalk.",
    err_read = "Het bestand kon niet als CSV-bestand worden gelezen.",
    err_empty = "Het bestand bevat geen rijen met data.",
    err_type = "Geen getal: %s",
    err_type_few = "Typ minstens 2 getallen in.",
    card_vars = "Variabelen en meetniveaus",
    col_var = "Variabele",
    col_level = "Meetniveau",
    col_distinct = "Verschillende waarden",
    col_missing = "Ontbrekend",
    col_first = "Eerste waarden",
    lev = c(nominal = "Nominaal", ordinal = "Ordinaal", scale = "Scale (interval of ratio)", identifier = "Identificatie (niet geanalyseerd)"),
    notes_levels = c("Nominaal: categorieën zonder volgorde (bv. opleiding, geslacht).",
                     "Ordinaal: categorieën met een volgorde (bv. oneens - neutraal - eens).",
                     "Scale (interval of ratio): getallen met gelijke afstanden (bv. leeftijd, inkomen, gewicht).",
                     "Identificatie: een naam of code per waarneming. Wordt niet geanalyseerd; kan punten in een boxplot labelen."),
    card_order = "Categorieën: volgorde, codes en labels",
    order_var = "Variabele",
    order_text = "Eén categorie per regel, van eerste (laagste) tot laatste (hoogste)",
    order_apply = "Volgorde toepassen",
    order_reset = "Terug naar standaardvolgorde",
    order_none = "Er zijn geen nominale of ordinale variabelen.",
    err_order = "De lijst moet elke categorie precies één keer bevatten.",
    codes_switch = "Behandel als codes 1 tot en met %d (in deze volgorde)",
    note_codes = "De categorieën worden de getallen 1 tot en met %d in de volgorde hierboven, met de categorie als label. De variabele kan dan ook gebruikt worden bij Beschrijvende statistiek.",
    labels_text = "Labels: één per regel, als code = label",
    labels_apply = "Labels toepassen",
    labels_reset = "Labels verwijderen",
    note_labels = "De volgorde volgt de codes. Een code zonder label wordt als getal getoond. De labels worden in tabellen en grafieken gebruikt.",
    err_label_line = "Regel niet begrepen: '%s'. Gebruik code = label, bv. 1 = Helemaal oneens.",
    dummy_head = "Dummy (0/1)",
    dummy_cat = "Categorie met code 1",
    dummy_make = "Maak dummy",
    dummy_note = "Een nieuwe variabele die 1 is voor deze categorie en 0 voor alle andere categorieën (de referentie); een ontbrekende waarde blijft ontbrekend. Gebruik haar bijvoorbeeld als x in een spreidingsdiagram: de regressielijn vergelijkt dan de gemiddelden van twee groepen.",
    dummy_exists = "Dummy's van deze variabele: %s",
    dummy_remove = "Verwijder de dummy's van deze variabele",
    dummy_dup = "Deze dummy bestaat al.",
    dummy_name = "%s: %s (0/1)",
    dummy_rest = "Overige categorieën",
    lev_dummy = "Dummy (0/1)",
    card_dummies = "Dummy's die in de app zijn gemaakt",
    warn_suspect = "Controleer '%s': de waarde %s komt %d keer voor en ligt ver van de andere waarden. Is het een code voor ontbrekende waarden? Vul die dan in bij 'Code voor ontbrekende waarden' in de zijbalk.",
    card_preview = "Data: eerste %d van %d rijen",
    card_options = "Opties",
    vars = "Variabelen (getallen)",
    split = "Splitsen naar",
    none = "(geen)",
    blk = c(centre = "Centrale tendentie", spread = "Spreiding", position = "Positie",
            shape = "Vorm", est = "Schatting"),
    st = c(n = "Geldig", missing = "Ontbrekend", mean = "Gemiddelde", median = "Mediaan", mode = "Modus",
           sd = "Standaardafwijking", variance = "Variantie", cv = "Variatiecoëfficiënt",
           mad = "MAD", mad_robust = "MAD robuust", iqr = "IKA (IQR)", range = "Bereik",
           min = "Minimum", max = "Maximum", quartiles = "Kwartielen",
           q1 = "25e percentiel", q2 = "50e percentiel", q3 = "75e percentiel",
           skew = "Scheefheid", kurt = "Kurtosis", se_mean = "Standaardfout van gemiddelde",
           ci = "95%-BI van gemiddelde", ci_l = "95%-BI gemiddelde, onder", ci_u = "95%-BI gemiddelde, boven"),
    pct_label = "%se percentiel",
    pcts = "Extra percentielen (bv. 10 90)",
    transpose = "Tabel transponeren",
    freq_vars = "Frequentietabellen voor",
    card_table = "Beschrijvende statistiek",
    download_table = "Download tabel (CSV)",
    file_table = "beschrijvende_statistiek.csv",
    foot_mode_multi = "* Meer dan één modus; de kleinste wordt getoond.",
    foot_mode_none = "Geen modus: elke waarde komt maar één keer voor.",
    foot_ordinal = "Let op, ordinale variabele (%s): het gemiddelde en de standaardafwijking behandelen de codes als getallen met gelijke afstanden, alsof de stap van 1 naar 2 even groot is als de stap van 4 naar 5. Dat is een aanname. De mediaan en de kwartielen hebben die aanname niet nodig.",
    foot_codes = "Codes van %s: %s.",
    foot_nogroup = "%s: %d waarde(n) zonder waarde op '%s' zijn weggelaten.",
    foot_quart = "Kwartielen en IKA: methode '%s'.",
    foot_kurt = "Kurtosis is weergegeven als excess kurtosis: een normale verdeling heeft 0.",
    foot_dummy = "Dummy (%s): het gemiddelde is het aandeel waarnemingen met code 1.",
    foot_cv = "Variatiecoëfficiënt: alleen zinvol bij waarden boven 0 op een ratioschaal (met een echt nulpunt, bv. gewicht of prijs). De app kan de schaal niet controleren: 'Scale' kan interval of ratio zijn.",
    warn_cv = "Let op (%s): de variabele heeft waarden van 0 of lager. De variatiecoëfficiënt is hier niet zinvol.",
    foot_ci = "95%-BI: als er heel veel steekproeven getrokken werden en voor elke steekproef dit interval berekend werd, dan zou ongeveer 95% van de intervallen het populatiegemiddelde bevatten. Het is geen gebied waarin 95% van de waarden ligt.",
    card_freq = "Frequentietabellen",
    fr = c(code = "Code", cat = "Categorie", count = "Frequentie", pct = "Percentage", valid = "Geldig percentage",
           cum = "Cumulatief percentage", missing = "Ontbrekend", total = "Totaal"),
    msg_choose_var = "Kies een of meer variabelen met getallen (scale of ordinaal).",
    msg_no_numeric = "De data bevatten geen variabelen met getallen.",
    msg_no_cat = "De data bevatten geen nominale of ordinale variabelen.",
    card_centre = "Gemiddelde, mediaan en middelste 50%%: %s",
    note_centre = "Elke stip is één waarde. De getoonde variabele is de eerste die bij 'Variabelen' gekozen is.",
    card_explain = "Hoe wordt dit berekend?",
    ex_stat = "Kengetal",
    ex_var = "Variabele",
    ex_group = "Groep",
    plot_type = "Soort grafiek",
    grp_one = "Eén variabele met getallen",
    grp_two = "Twee variabelen met getallen",
    grp_time = "Verloop in de tijd",
    grp_cat1 = "Eén categorische variabele",
    grp_cat2 = "Twee categorische variabelen",
    grp_items = "Meerdere items met dezelfde antwoordschaal",
    pt = c(distribution = "Histogram en dichtheid", dot = "Stippendiagram", qq = "Q-Q-plot",
           box = "Boxplot, viool en punten", rain = "Raincloudplot",
           interval = "Intervalplot (95%-BI)", scatter = "Spreidingsdiagram",
           barpie = "Staafdiagram en cirkeldiagram", pareto = "Paretodiagram",
           likert = "Likertdiagram", heatmap = "Tegeldiagram (heatmap)", line = "Lijngrafiek in de tijd",
           stacked = "Gestapeld staafdiagram (100%)"),
    vis_var = "Variabele",
    bins_auto = "Automatisch aantal klassen",
    bins = "Aantal klassen",
    show_dens = "Toon dichtheidscurve",
    show_norm = "Toon normale curve (zelfde gemiddelde en SD)",
    p_norm_caption = "Stippellijn: normale verdeling met hetzelfde gemiddelde en dezelfde SD",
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
    norm_explain = "Wat is een normale verdeling?",
    norm_explain_text = c("Een normale verdeling is een symmetrische, klokvormige verdeling. Gemiddelde, mediaan en modus zijn gelijk, en de vorm wordt helemaal bepaald door het gemiddelde en de standaardafwijking.",
                          "Ongeveer 68% van de waarden ligt binnen 1 SD van het gemiddelde, ongeveer 95% binnen 2 SD en 99,7% binnen 3 SD (de 68-95-99,7-regel).",
                          "Het is een model, geen eis aan je data. Veel echte variabelen zijn niet normaal verdeeld: bedragen en wachttijden zijn vaak rechtsscheef, scores dicht bij een maximum vaak linksscheef, en een Likert-item heeft maar een paar waarden.",
                          "Bij beschrijvende statistiek is de normale verdeling een referentie: hoe wijkt mijn verdeling ervan af? Symmetrisch of scheef, zwaardere of lichtere staarten, één top of twee?",
                          "Dat helpt bij het kiezen van de getallen: dicht bij normaal beschrijven het gemiddelde en de SD de data goed; duidelijk scheef of met uitschieters beschrijven de mediaan en de IKA ze vaak beter.",
                          "De stippellijn en de Q-Q-plot vergelijken je data met een normale verdeling met hetzelfde gemiddelde en dezelfde SD. De app over data-integriteit kijkt uitgebreider naar de vorm. Later, bij schatten en toetsen, komt de normale verdeling terug, vooral voor de verdeling van het steekproefgemiddelde."),
    show_box = "Box",
    show_violin = "Viool",
    show_points = "Punten",
    label_out = "Label uitschieters",
    label_by = "Label met",
    row_number = "Rijnummer",
    time_var = "Tijd (x-as)",
    horizontal = "Horizontaal",
    sc_x = "Variabele op de x-as",
    sc_y = "Variabele op de y-as",
    sc_group = "Kleur naar groep",
    sc_line = "Lijn",
    line_ch = c(none = "Geen", lm = "Rechte lijn (kleinste kwadraten)", smooth = "Vloeiende curve (lowess)"),
    sc_marg = "Verdelingen in de marges",
    marg_ch = c(none = "Geen", density = "Dichtheid", hist = "Histogram"),
    sc_corr = "Correlatiecoëfficiënt",
    corr_ch = c(pearson = "Pearson (r)", spearman = "Spearman (ρ)"),
    sc_band = "Toon 95%-betrouwbaarheidsband van de lijn",
    sc_tab = c(group = "Groep", n = "n", r = "r (Pearson)", rho = "ρ (Spearman)", r2 = "R²",
               eq = "Regressielijn", ci_r = "95%-BI van r", ci_rho = "95%-BI van ρ",
               ci_b0 = "95%-BI van b₀", ci_b1 = "95%-BI van b₁"),
    sc_notes = c("r beschrijft alleen de lineaire samenhang: hoe goed de punten bij een rechte lijn passen. Een gebogen patroon kan een r dicht bij 0 hebben. Samenhang is geen oorzaak.",
                 "De regressielijn voorspelt y uit x (kleinste kwadraten). Wissel je de assen om, dan verandert de vergelijking, maar r blijft gelijk. R² is het deel van de variantie van y dat de lijn verklaart."),
    sc_note_rho = "Spearmans ρ is Pearsons r berekend op de rangnummers: hij beschrijft een stijgende of dalende (monotone) samenhang en is minder gevoelig voor uitschieters en scheefheid. De regressielijn wordt nog steeds op de waarden zelf berekend.",
    sc_note_ci = "95%-BI: als er heel veel steekproeven getrokken werden, zou ongeveer 95% van zulke intervallen de waarde in de populatie bevatten. BI van r via Fishers z-transformatie; BI van b₀ en b₁ via de t-verdeling met n − 2 vrijheidsgraden.",
    sc_note_ci_rho = "Het BI van ρ is een benadering (Fishers z met standaardfout √(1,06 / (n − 3))).",
    sc_note_band = "De band is het 95%-BI van de lijn: van het gemiddelde van y bij elke waarde van x. De band laat niet zien waar de punten liggen; de meeste punten vallen erbuiten.",
    sc_note_dummy = "x is een dummy (0/1). Gemiddelde van %s: %s bij code 0 (%s) en %s bij code 1 (%s); verschil %s. Met een dummy als x is b\u2080 het gemiddelde van de groep met code 0 en b\u2081 het verschil tussen de twee gemiddelden: de regressielijn vergelijkt twee groepen.",
    sc_note_dummy_split = "x is een dummy (0/1): per groep is b\u2080 het gemiddelde van y bij code 0 en b\u2081 het verschil tussen de gemiddelden bij code 1 en code 0.",
    sc_note_dummy_jitter = "De punten zijn zijwaarts (of bij een dummy op de y-as op en neer) een stukje uit elkaar gezet, zodat ze niet overlappen; de lijn wordt berekend op de waarden 0 en 1.",
    sc_note_dummy_y = "y is een dummy (0/1): het gemiddelde van y is het aandeel met code 1, en de lijn voorspelt dat aandeel. Een rechte lijn kan waarden onder 0 of boven 1 voorspellen.",
    sc_note_ordinal = "Let op, ordinale variabele (%s): r en de regressielijn behandelen de codes als getallen met gelijke afstanden. Spearmans ρ heeft die aanname niet nodig.",
    sc_explain = "Hoe worden r en de regressielijn berekend?",
    rank_x = "rang x",
    rank_y = "rang y",
    p_eq_line = "Lijn: %s",
    p_smooth_few = "Vloeiende curve weggelaten waar er minder dan 10 verschillende x-waarden zijn.",
    exr = list(
      intro_r = "Pearsons r meet hoe goed de punten bij een rechte lijn passen: van −1 (perfect dalend) via 0 tot +1 (perfect stijgend).",
      table_intro = "Afwijkingen van de gemiddelden x̄ = %s en ȳ = %s. Een positief product betekent dat x en y in dezelfde richting afwijken (rijen in de volgorde van het bestand):",
      r = "r = Σ(x − x̄)(y − ȳ) / √(Σ(x − x̄)² · Σ(y − ȳ)²) = %s / √(%s · %s) = %s",
      b1 = "b₁ = Σ(x − x̄)(y − ȳ) / Σ(x − x̄)² = %s / %s = %s",
      b1_alt = "Hetzelfde als b₁ = r · s_y / s_x = %s · %s / %s = %s.",
      b0 = "b₀ = ȳ − b₁ · x̄ = %s − %s · %s = %s",
      eq = "Regressielijn: %s",
      r2 = "R² = r² = %s² = %s: %s%% van de variantie van y wordt door de lijn verklaard.",
      intro_rho = "Spearmans ρ is Pearsons r berekend op de rangnummers van x en van y. Gelijke waarden krijgen het gemiddelde van hun rangnummers.",
      rank_intro = "Waarden en hun rangnummers (rijen in de volgorde van het bestand):",
      rho = "ρ = r van de rangnummers = %s",
      reg_note = "De regressielijn wordt op de waarden zelf berekend, niet op de rangnummers:",
      ci_r = c("95%%-BI van r via Fishers z: z = atanh(r) = %s, SE = 1 / √(n − 3) = %s.",
               "z ± 1,96 · SE = [%s; %s]; terug met tanh: [%s; %s]."),
      ci_rho = "95%%-BI van ρ via Fishers z (benadering): z = atanh(ρ) = %s, SE = √(1,06 / (n − 3)) = %s.",
      ci_b = c("Standaardafwijking van de residuen s_e = √(Σ(y − ŷ)² / (n − 2)) = %s; t met n − 2 = %d vrijheidsgraden = %s.",
               "SE(b₁) = s_e / √Σ(x − x̄)² = %s; 95%%-BI van b₁ = %s ± %s · %s = [%s; %s].",
               "SE(b₀) = s_e · √(1/n + x̄² / Σ(x − x̄)²) = %s; 95%%-BI van b₀ = %s ± %s · %s = [%s; %s]."),
      too_few = "Te weinig paren van waarden (of geen variatie in x of y) om dit te berekenen."
    ),
    cat_var = "Variabele",
    bar_show = "Toon",
    bar_ch = c(count = "Aantallen", pct = "Percentages"),
    items = "Items (zelfde antwoordschaal)",
    hm_row = "Groepen (rijen of staven)",
    hm_col = "Uitkomst (kolommen of segmenten)",
    hm_cells = "Cellen",
    cells_ch = c(count = "Aantallen", row = "Rijpercentages", col = "Kolompercentages"),
    edit_head = "Grafiek aanpassen",
    ed_xt = "Titel x-as",
    ed_yt = "Titel y-as",
    ed_xmin = "x-as van",
    ed_xmax = "x-as tot",
    ed_ymin = "y-as van",
    ed_ymax = "y-as tot",
    ed_reset = "Herstel",
    note_edit = "Laat een veld leeg voor de standaardwaarde. Bereiken gelden voor assen met getallen.",
    download_png = "Download grafiek (PNG)",
    msg_need_est = "De intervalplot toont schatting. Zet 'Toon schatting' in de zijbalk aan.",
    msg_need_num = "Kies een variabele met getallen.",
    msg_need_two = "Kies twee verschillende variabelen met getallen.",
    msg_need_cat = "Kies een nominale of ordinale variabele.",
    msg_need_two_cat = "Kies twee verschillende nominale of ordinale variabelen.",
    msg_need_items = "Kies een of meer ordinale variabelen met dezelfde categorieën.",
    msg_items_differ = "De gekozen items hebben niet dezelfde categorieën. Kies items met dezelfde antwoordschaal.",
    msg_too_many = "Te veel categorieën (meer dan %d).",
    msg_too_few = "Te weinig waarden om deze grafiek te tekenen.",
    msg_need_time = "Kies een tijdvariabele of het rijnummer.",
    notes = list(
      distribution = c("De staven tonen hoeveel waarden in elke klasse vallen, als dichtheid zodat een curve op dezelfde schaal past.",
                       "De vorm hangt af van het aantal klassen: probeer er een paar. De hoogste staaf bevat de waarden die het vaakst voorkomen.",
                       "Kijk eerst naar de staven. Zet daarna de dichtheidscurve of de normale curve aan om de vorm te vergelijken."),
      dot = c("Elke stip is één waarde. Stippen met (bijna) dezelfde waarde worden gestapeld.",
              "De hoogte van een stapel laat zien hoe vaak de waarde voorkomt."),
      qq = c("Elk punt is één waarde: de gestandaardiseerde waarde z (verticaal) tegen de z die bij een normale verdeling verwacht wordt (horizontaal).",
             "Punten dicht bij de lijn: de data lijken op een normale verdeling.",
             "Een kromme (banaanvorm) wijst op scheefheid. Een S-vorm wijst op zwaardere of lichtere staarten dan bij een normale verdeling.",
             "In kleine steekproeven wijken de punten meer af van de lijn, ook als de populatie normaal verdeeld is."),
      box = c("Box: van Q1 tot Q3, de middelste 50% van de waarden. Lijn in de box: de mediaan.",
              "Snorharen: tot de meest extreme waarde binnen 1,5 x IKA van de box. Stippen daarbuiten: mogelijke uitschieters.",
              "Viool: de dichtheidscurve, gespiegeld. Punten: alle waarden, zijwaarts uit elkaar gezet zodat ze niet overlappen."),
      rain = c("Wolk: de dichtheidscurve. Box: kwartielen en mediaan (snorharen tot 1,5 x IKA). Regen: alle waarden.",
               "Eén beeld met de vorm, de samenvatting en de ruwe data."),
      interval = c("Stip: het gemiddelde. Lijn: het 95%-betrouwbaarheidsinterval voor het populatiegemiddelde.",
                   "Als er heel veel steekproeven getrokken werden, zou ongeveer 95% van zulke intervallen het populatiegemiddelde bevatten. Het interval laat niet zien waar 95% van de waarden ligt: vergelijk met de boxplot."),
      scatter = c("Elk punt is één waarneming: de waarde op de x-as en op de y-as.",
                  "Bij meer dan 3 groepen krijgt elke groep een eigen paneel in plaats van een kleur; de marges worden dan niet getoond."),
      barpie = c("Vergelijk de twee diagrammen: in welk diagram zie je de verschillen tussen de categorieën het best?",
                 "Lengtes langs een gemeenschappelijke basislijn (staven) zijn makkelijker te vergelijken dan hoeken en oppervlakken (taartpunten)."),
      pareto = c("Staven: percentage per categorie, van groot naar klein. Lijn: cumulatief percentage. Beide op dezelfde as.",
                 "Stippellijn: 80%. Vaak zijn een paar categorieën goed voor het grootste deel van de waarnemingen."),
      likert = c("Elke balk is één item. Links van 0: oneens, rechts van 0: eens. Het neutrale antwoord is in tweeën gedeeld rond 0.",
                 "De items zijn gesorteerd op het percentage dat het eens is. Ontbrekende antwoorden zijn weggelaten."),
      heatmap = c("Elke tegel is een combinatie van twee categorieën. Hoe donkerder de tegel, hoe hoger het aantal of percentage.",
                  "Rijpercentages tellen per rij op tot 100%, kolompercentages per kolom.",
                  "Het tegeldiagram is een gekleurde kruistabel: zie de tabel onder de grafiek."),
      stacked = c("Elke staaf is één groep en telt op tot 100%: de segmenten laten zien hoe de uitkomst binnen die groep verdeeld is (rijpercentages).",
                  "Vergelijk de groepen aan de hand van de lengte van de segmenten. Het aantal waarnemingen per groep staat bij de naam."),
      line = c("De lijn verbindt de waarden in de volgorde van de tijd. Met een groep: één lijn per groep.",
               "Zonder tijdvariabele wordt het rijnummer gebruikt: de volgorde in het bestand. Zo zie je sprongen, verloop of invoerfouten.",
               "Horen er meerdere waarden bij hetzelfde moment, dan loopt de lijn door al die waarden; een gemiddelde per moment is dan duidelijker.",
               "Datums met de dag voorop worden gelezen als dag-maand-jaar: 03/04/2024 is 3 april 2024. Controleer dit als je bestand de maand voorop zet.")
    ),
    ex_more = "... en nog %d",
    ex_pos = "positie",
    ex_val = "waarde",
    ex_nr = "nr.",
    ex_sum = "Som",
    ex = list(
      mean = c("Het gemiddelde is de som van alle waarden gedeeld door het aantal waarden.",
               "x̄ = Σx / n = %s / %d = %s",
               "Σx = %s = %s",
               "Gevoelig voor extreme waarden: één heel grote waarde trekt het gemiddelde naar zich toe."),
      median_intro = "De mediaan is de middelste waarde van de gesorteerde waarden: de helft van de waarden is lager, de helft hoger.",
      median_odd = "n = %d is oneven: de mediaan is waarde nummer (n + 1) / 2 = %d: Mdn = %s.",
      median_even = "n = %d is even: de mediaan is het gemiddelde van waarde nummer %d en %d: (%s + %s) / 2 = %s.",
      median_note = "Minder gevoelig voor extreme waarden dan het gemiddelde.",
      sorted = "Gesorteerde waarden (n = %d). De gemarkeerde posities worden gebruikt:",
      mode = "De modus is de waarde die het vaakst voorkomt.",
      mode_one = "%s komt %d keer voor; geen andere waarde komt zo vaak voor.",
      mode_multi = "%d waarden komen elk %d keer voor: %s. In de tabel staat de kleinste.",
      mode_none = "Elke waarde komt maar één keer voor: er is geen modus.",
      mode_note = "Bij metingen met veel decimalen (gewicht, tijd) zegt de modus vaak weinig; kijk dan naar het histogram.",
      mode_cols = c("Waarde", "Frequentie"),
      sd = c("Elke waarde min het gemiddelde x̄ = %s geeft de afwijking x − x̄. Gekwadrateerd worden alle afwijkingen positief (rijen in de volgorde van het bestand):",
             "Som van de gekwadrateerde afwijkingen: Σ(x − x̄)² = %s",
             "Variantie: s² = Σ(x − x̄)² / (n − 1) = %s / %d = %s",
             "Standaardafwijking: s = √s² = √%s = %s",
             "De standaardafwijking heeft de eenheid van de data, de variantie de gekwadrateerde eenheid. Delen door n − 1 in plaats van n corrigeert ervoor dat de afwijkingen ten opzichte van het steekproefgemiddelde genomen worden."),
      cv = c("VC = s / x̄ = %s / %s = %s",
             "Relatieve spreiding: de standaardafwijking als deel van het gemiddelde. Alleen zinvol voor positieve waarden op een ratioschaal (gewicht, prijs), niet voor bv. temperatuur in °C."),
      mad = c("Mediaan Mdn = %s. Absolute afwijkingen |x − Mdn|, gesorteerd (n = %d); de middelste is de MAD:",
              "MAD = mediaan van de absolute afwijkingen ten opzichte van de mediaan: mediaan(|x − Mdn|) = %s.",
              "Robuust: een of twee extreme waarden veranderen de MAD nauwelijks."),
      mad_robust = c("MAD robuust = 1,4826 × MAD = 1,4826 × %s = %s.",
                     "De factor 1,4826 maakt de MAD vergelijkbaar met de standaardafwijking als de data normaal verdeeld zijn. Hier is de standaardafwijking %s."),
      q_type7 = c("Q1 ligt op positie 1 + 0,25 × (n − 1) = %s in de gesorteerde waarden, Q3 op positie 1 + 0,75 × (n − 1) = %s.",
                  "Tussen twee posities wordt de waarde geïnterpoleerd. Dit is de gebruikelijke methode van statistiekprogramma's. Met de hand wordt vaak de mediaan van elke helft gebruikt; dat kan iets andere waarden geven, vooral bij een kleine n."),
      q_halves = c("De gesorteerde waarden worden verdeeld in een onderste en een bovenste helft van elk %d waarden (bij een oneven n blijft de mediaan buiten beschouwing).",
                   "Q1 is de mediaan van de onderste helft, Q3 de mediaan van de bovenste helft. Leerboeken gebruiken vaak deze methode; statistiekprogramma's interpoleren meestal, wat iets andere waarden kan geven."),
      q_interp = "%s = x(%d) + %s × (x(%d) − x(%d)) = %s + %s × (%s − %s) = %s",
      q_exact = "%s = x(%d) = %s",
      q_halves_pos = "Onderste helft: posities 1 tot en met %d; bovenste helft: posities %d tot en met %d.",
      inputs = "Invoer: n = %d, gemiddelde x̄ = %s, standaardafwijking s = %s.",
      quart = c("Q1 = %s, Mdn = %s, Q3 = %s.",
                "IKA = Q3 − Q1 = %s − %s = %s.",
                "De middelste 50% van de waarden ligt tussen Q1 en Q3."),
      range = c("Bereik = maximum − minimum = %s − %s = %s.",
                "Hangt alleen af van de twee meest extreme waarden."),
      skew = c("Scheefheid beschrijft hoe asymmetrisch de verdeling is.",
               "0: symmetrisch. Positief: een lange staart naar rechts (naar de hoge waarden); het gemiddelde is dan meestal groter dan de mediaan. Negatief: een lange staart naar links.",
               "Hier: gemiddelde %s, mediaan %s.",
               "Berekening: g1 = m3 / m2^(3/2), met m2 en m3 de gemiddelden van (x − x̄)² en (x − x̄)³. Gecorrigeerd voor de steekproefomvang: G1 = g1 × √(n(n − 1)) / (n − 2) = %s.",
               "Vuistregel: |scheefheid| onder 0,5: ongeveer symmetrisch; 0,5 tot 1: matig scheef; boven 1: sterk scheef. Deze waarde: %s."),
      skew_class = c("ongeveer symmetrisch", "matig scheef", "sterk scheef"),
      kurt = c("Kurtosis beschrijft de staarten: hoe vaak extreme waarden voorkomen in vergelijking met een normale verdeling.",
               "Weergegeven als excess kurtosis: een normale verdeling heeft 0. Positief: zwaardere staarten (meer extreme waarden). Negatief: lichtere staarten.",
               "Kurtosis zegt weinig over hoe spits de top is.",
               "Berekening: g2 = m4 / m2² − 3. Gecorrigeerd voor de steekproefomvang: G2 = ((n + 1) g2 + 6)(n − 1) / ((n − 2)(n − 3)) = %s."),
      se_mean = c("SE = s / √n = %s / √%d = %s.",
                  "De standaardfout beschrijft hoeveel het gemiddelde van steekproef tot steekproef zou variëren. Een grotere steekproef geeft een kleinere standaardfout."),
      ci = c("95%%-BI = x̄ ± t × SE, met t uit de t-verdeling met n − 1 = %d vrijheidsgraden: t = %s.",
             "= %s ± %s × %s = [%s; %s].",
             "Bij een grote n ligt t dicht bij 1,96.",
             "Interpretatie: als er heel veel steekproeven getrokken werden en voor elke steekproef dit interval berekend werd, dan zou ongeveer 95% van de intervallen het populatiegemiddelde bevatten. Het is geen gebied waarin 95% van de waarden ligt."),
      too_few = "Te weinig waarden om dit kengetal te berekenen."
    ),
    p_density = "Dichtheid",
    p_count = "Aantal",
    p_percent = "Percentage",
    p_all = "Alle",
    p_hist = "Histogram",
    p_hist_dens = "Histogram en geschatte dichtheid",
    p_dot = "Stippendiagram: elke stip is een waarde",
    p_qq = "Q-Q-plot: waargenomen tegen normale verdeling",
    p_qq_x = "Verwachte z (normale verdeling)",
    p_qq_y = "Waargenomen z",
    p_box = "Boxplot",
    p_rain = "Raincloudplot",
    p_interval = "Gemiddelde met 95%-betrouwbaarheidsinterval",
    p_mean = "gemiddelde",
    p_median = "mediaan",
    p_iqr = "middelste 50% (Q1 tot Q3)",
    p_scatter = "Spreidingsdiagram",
    p_bar = "Staafdiagram",
    p_pie = "Cirkeldiagram",
    p_pie_many = "Een cirkeldiagram met meer dan %d\ncategorieen is moeilijk te lezen.",
    p_pareto = "Paretodiagram",
    p_per_cat = "per categorie",
    p_cum = "cumulatief",
    p_likert = "Percentage respondenten per antwoord",
    p_likert_x = "Percentage (links: oneens, rechts: eens)",
    p_heat = "Tegeldiagram",
    p_stacked = "Percentage per groep",
    p_stacked_x = "Percentage binnen de groep",
    msg_too_many_seg = "Te veel categorieën in de uitkomst voor kleuren die te onderscheiden zijn (meer dan %d).",
    ct_head = "Kruistabel",
    ct_total = "Totaal",
    ct_note = c(count = "Cellen: aantallen. Totalen: aantal waarnemingen per rij en per kolom.",
                row = "Cellen: aantal (rijpercentage). De onderste rij laat zien hoe de uitkomst over alle waarnemingen verdeeld is.",
                col = "Cellen: aantal (kolompercentage). De rechterkolom laat zien hoe de groepen over alle waarnemingen verdeeld zijn."),
    cv_line = "Cram\u00e9rs V = %s: %s samenhang (vuistregel voor een tabel van deze omvang).",
    cv_class = c("geen of een verwaarloosbare", "een kleine", "een middelgrote", "een grote"),
    cv_calc = "Berekening: verwacht aantal per cel E = rijtotaal \u00d7 kolomtotaal / n; \u03c7\u00b2 = \u03a3 (O \u2212 E)\u00b2 / E = %s; V = \u221a(\u03c7\u00b2 / (n \u00b7 (k \u2212 1))) = \u221a(%s / (%d \u00b7 %d)) = %s, met k = het kleinste aantal rijen of kolommen (%d).",
    cv_note = "Cram\u00e9rs V beschrijft de sterkte van de samenhang tussen twee categorische variabelen, van 0 (geen) tot 1 (volledig). V zegt niets over de richting en is geen toets. Lege rijen en kolommen worden weggelaten.",
    p_n = "n = %d",
    p_missing_left = "%d ontbrekende waarden weggelaten",
    p_nogroup = "%d zonder groep weggelaten",
    p_line_time = "Waarden in de tijd",
    p_line_row = "Waarden in de volgorde van het bestand",
    # voorbeelddata (gesimuleerd)
    exd = list(
      course_groups = c("Voltijd", "Deeltijd"),
      course_answers = c("Helemaal oneens", "Oneens", "Neutraal", "Eens", "Helemaal eens"),
      course_names = c("Studievorm", "Uren per week", "Tentamencijfer", "Colleges waren helder", "Studielast was redelijk",
                       "Materiaal was bruikbaar", "Feedback kwam op tijd", "Zou de cursus aanraden"),
      body_names = c("Geslacht", "Lengte (cm)", "Gewicht (kg)"),
      body_sex = c("Vrouw", "Man"),
      web_names = c("Orderbedrag (EUR)", "Aantal artikelen", "Kanaal", "Klant"),
      web_channel = c("App", "Website"),
      web_customer = c("Nieuw", "Terugkerend"),
      comp_names = c("Categorie", "Kanaal", "Afhandeltijd (dagen)"),
      comp_cat = c("Levering te laat", "Product beschadigd", "Verkeerd artikel", "Facturering", "Klantenservice",
                   "Website", "Retour", "Overig"),
      comp_channel = c("E-mail", "Telefoon", "Chat", "Sociale media"),
      err_names = c("Deelnemer", "Groep", "Leeftijd (jaren)", "Gewicht (kg)", "Reactietijd (ms)"),
      rev_names = c("Maand", "Winkel", "Omzet (EUR x 1000)"),
      ans_names = c("Set", "x", "y")
    )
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

# Dates written as text: 2024-03-15, 15-03-2024, 15/03/2024, 2024/03/15, 2024-03, 03-2024, 03/2024.
# Returns a Date vector, or NULL if the text is not a date in one of these forms.
parse_dates <- function(x) {
  if (is.numeric(x)) return(NULL)
  s <- trimws(as.character(x))
  ok <- !is.na(s) & nzchar(s)
  if (!any(ok)) return(NULL)
  forms <- list(
    list("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", function(z) z, "%Y-%m-%d"),
    list("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$", function(z) z, "%d-%m-%Y"),
    list("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", function(z) z, "%d/%m/%Y"),
    list("^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$", function(z) z, "%Y/%m/%d"),
    list("^[0-9]{4}-[0-9]{1,2}$", function(z) paste0(z, "-01"), "%Y-%m-%d"),
    list("^[0-9]{1,2}-[0-9]{4}$", function(z) paste0("01-", z), "%d-%m-%Y"),
    list("^[0-9]{1,2}/[0-9]{4}$", function(z) paste0("01/", z), "%d/%m/%Y")
  )
  for (f in forms) {
    if (!all(grepl(f[[1]], s[ok]))) next
    dt <- as.Date(rep(NA_character_, length(s)))
    dt[ok] <- as.Date(f[[2]](s[ok]), format = f[[3]])
    if (all(!is.na(dt[ok]))) return(dt)
  }
  NULL
}

# Numbers typed in the text area
parse_typed <- function(txt) {
  tok <- unlist(strsplit(trimws(txt %||% ""), "[;[:space:]]+"))
  tok <- tok[nzchar(tok)]
  tok <- sub(",$", "", tok)              # "1, 2, 3": the comma is a separator
  tok <- tok[nzchar(tok)]
  vals <- suppressWarnings(as.numeric(gsub(",", ".", tok, fixed = TRUE)))
  list(values = vals, bad = tok[is.na(vals)])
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

# Built-in examples: simulated data with a fixed seed, so that every student sees the same data.
# Each returns list(data, levels, orders, labels); names and categories follow the language.
make_example <- function(id, L) {
  E <- L$exd
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = .GlobalEnv))
  set.seed(c(course = 2026, body = 2027, webshop = 2028, complaints = 2029, errors = 2030, revenue = 2031, anscombe = 2032)[[id]])
  switch(id,
    course = {
      n <- 120
      grp <- sample(E$course_groups, n, replace = TRUE, prob = c(0.6, 0.4))
      hours <- round(rgamma(n, shape = 3, rate = 0.25) * 2) / 2
      hours[c(23, 87)] <- c(44, 51)
      grade <- round(pmin(10, pmax(1, 4.2 + 0.13 * pmin(hours, 30) + rnorm(n, 0, 1.1))), 1)
      probs <- list(c(.05, .10, .20, .45, .20), c(.15, .30, .25, .22, .08), c(.03, .07, .15, .45, .30),
                    c(.20, .25, .25, .20, .10), c(.06, .12, .22, .35, .25))
      items <- lapply(probs, function(p) sample(5, n, replace = TRUE, prob = p))
      items[[2]][c(5, 61)] <- NA
      items[[4]][40] <- NA
      d <- data.frame(grp, hours, grade, items)
      names(d) <- E$course_names
      lab <- setNames(E$course_answers, 1:5)
      list(data = d,
           levels = setNames(c("nominal", "scale", "scale", rep("ordinal", 5)), E$course_names),
           orders = setNames(list(E$course_groups), E$course_names[1]),
           labels = setNames(rep(list(lab), 5), E$course_names[4:8]))
    },
    body = {
      n <- 200
      sex <- sample(E$body_sex, n, replace = TRUE)
      female <- sex == E$body_sex[1]
      h <- round(ifelse(female, rnorm(n, 168, 6.5), rnorm(n, 181, 7)), 1)
      w <- round(-95 + 0.95 * h + rnorm(n, 0, 7.5), 1)
      d <- data.frame(sex, h, w)
      names(d) <- E$body_names
      list(data = d, levels = setNames(c("nominal", "scale", "scale"), E$body_names),
           orders = setNames(list(E$body_sex), E$body_names[1]))
    },
    webshop = {
      n <- 300
      items <- 1 + rpois(n, 1.3)
      value <- round(items * exp(rnorm(n, log(22), 0.55)), 2)
      value[c(57, 140, 233)] <- c(612.40, 845.00, 1239.95)
      channel <- sample(E$web_channel, n, replace = TRUE, prob = c(0.55, 0.45))
      customer <- sample(E$web_customer, n, replace = TRUE, prob = c(0.35, 0.65))
      d <- data.frame(value, items, channel, customer)
      names(d) <- E$web_names
      list(data = d, levels = setNames(c("scale", "ordinal", "nominal", "nominal"), E$web_names),
           orders = setNames(list(E$web_channel, E$web_customer), E$web_names[3:4]))
    },
    complaints = {
      n <- 250
      cat_p <- c(.30, .20, .14, .11, .09, .07, .05, .04)
      cats <- sample(8, n, replace = TRUE, prob = cat_p)
      ch_p <- rbind(c(.35, .30, .20, .15), c(.40, .25, .20, .15), c(.40, .30, .15, .15), c(.55, .35, .05, .05),
                    c(.25, .45, .15, .15), c(.20, .10, .45, .25), c(.45, .20, .25, .10), c(.30, .30, .20, .20))
      ch <- vapply(cats, function(k) sample(4, 1, prob = ch_p[k, ]), integer(1))
      days <- 1 + round(rgamma(n, shape = 2, rate = 0.5) * ifelse(cats == 4, 1.8, 1))
      d <- data.frame(E$comp_cat[cats], E$comp_channel[ch], days)
      names(d) <- E$comp_names
      list(data = d, levels = setNames(c("nominal", "nominal", "scale"), E$comp_names),
           orders = setNames(list(E$comp_cat, E$comp_channel), E$comp_names[1:2]))
    },
    errors = {
      n <- 60
      id <- sprintf("P%02d", seq_len(n))
      grp <- rep(c("A", "B"), length.out = n)
      age <- round(pmin(35, pmax(18, rnorm(n, 23, 3))))
      age[17] <- 250                                  # an extra digit: 25 became 250
      weight <- round(rnorm(n, 74, 9), 1)
      weight[38] <- 7.8                               # a misplaced decimal point: 78 became 7.8
      rt <- round(rnorm(n, 350, 55))
      rt[c(5, 22, 41, 53)] <- -99                     # code for missing values
      d <- data.frame(id, grp, age, weight, rt)
      names(d) <- E$err_names
      list(data = d, levels = setNames(c("identifier", "nominal", "scale", "scale", "scale"), E$err_names))
    },
    revenue = {
      months <- format(seq(as.Date("2022-01-01"), by = "month", length.out = 48), "%Y-%m")
      t <- seq_along(months); m <- as.integer(substr(months, 6, 7))
      season <- 10 * sin(2 * pi * (m - 4) / 12) + ifelse(m == 12, 22, 0) - ifelse(m %in% 7:8, 8, 0)
      ams <- 120 + 0.6 * t + season + rnorm(48, 0, 5)
      utr <- 85 + 0.25 * t + 0.7 * season + rnorm(48, 0, 4)
      d <- data.frame(rep(months, 2), rep(c("Amsterdam", "Utrecht"), each = 48), round(c(ams, utr), 1))
      names(d) <- E$rev_names
      list(data = d, levels = setNames(c("nominal", "nominal", "scale"), E$rev_names))
    },
    anscombe = {
      # Anscombe, F. J. (1973). Graphs in statistical analysis. The American Statistician, 27(1), 17-21.
      # Fixed values (the same as datasets::anscombe in R), in long form: one row per point.
      x123 <- c(10, 8, 13, 9, 11, 14, 6, 4, 12, 7, 5)
      x4 <- c(8, 8, 8, 8, 8, 8, 8, 19, 8, 8, 8)
      y <- c(8.04, 6.95, 7.58, 8.81, 8.33, 9.96, 7.24, 4.26, 10.84, 4.82, 5.68,
             9.14, 8.14, 8.74, 8.77, 9.26, 8.10, 6.13, 3.10, 9.13, 7.26, 4.74,
             7.46, 6.77, 12.74, 7.11, 7.81, 8.84, 6.08, 5.39, 8.15, 6.42, 5.73,
             6.58, 5.76, 7.71, 8.84, 8.47, 7.04, 5.25, 12.50, 5.56, 7.91, 6.89)
      sets <- c("I", "II", "III", "IV")
      d <- data.frame(rep(sets, each = 11), c(x123, x123, x123, x4), y)
      names(d) <- E$ans_names
      list(data = d, levels = setNames(c("nominal", "scale", "scale"), E$ans_names),
           orders = setNames(list(sets), E$ans_names[1]))
    })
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

mode_info <- function(v) {
  if (length(v) == 0) return(list(value = NA_real_, flag = "none", count = 0L, values = numeric(0)))
  tab <- table(v)
  mx <- max(tab)
  vals <- sort(as.numeric(names(tab)[tab == mx]))
  if (mx == 1 && length(v) > 1) return(list(value = NA_real_, flag = "none", count = 1L, values = vals))
  list(value = vals[1], flag = if (length(vals) > 1) "multi" else "one", count = as.integer(mx), values = vals)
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

compute_stats <- function(x, method = "type7", pcts = numeric(0)) {
  v <- x[!is.na(x)]
  n <- length(v)
  s <- sort(v)
  mi <- mode_info(v)
  m <- if (n > 0) mean(v) else NA_real_
  sdv <- if (n > 1) stats::sd(v) else NA_real_
  med <- if (n > 0) stats::median(v) else NA_real_
  q1 <- quant(s, 0.25, method); q3 <- quant(s, 0.75, method)
  mad0 <- if (n > 0) stats::median(abs(v - med)) else NA_real_
  se <- if (n > 1) sdv / sqrt(n) else NA_real_
  tq <- if (n > 1) stats::qt(0.975, n - 1) else NA_real_
  out <- list(
    n = n, missing = sum(is.na(x)), mean = m, median = med,
    mode = mi$value, mode_flag = mi$flag,
    sd = sdv, variance = sdv^2, cv = if (!is.na(m) && m != 0) sdv / m else NA_real_,
    mad = mad0, mad_robust = 1.4826 * mad0,
    q1 = q1, q2 = med, q3 = q3, iqr = q3 - q1,
    range = if (n > 0) max(v) - min(v) else NA_real_,
    min = if (n > 0) min(v) else NA_real_, max = if (n > 0) max(v) else NA_real_,
    skew = skew_G1(v), kurt = kurt_G2(v),
    se_mean = se, ci_l = m - tq * se, ci_u = m + tq * se
  )
  for (p in pcts) out[[paste0("pct_", p)]] <- quant(s, p / 100, "type7")
  out
}

# Percentiles typed by the user, e.g. "10 90" or "2,5; 97,5"
parse_pcts <- function(txt) {
  tok <- unlist(strsplit(trimws(txt %||% ""), "[;[:space:]]+"))
  vals <- suppressWarnings(as.numeric(gsub(",", ".", tok[nzchar(tok)], fixed = TRUE)))
  sort(unique(vals[!is.na(vals) & vals > 0 & vals < 100]))
}

# Box statistics with the chosen quartile method; whiskers up to 1.5 x IQR
box_stats <- function(v, method) {
  s <- sort(v[!is.na(v)])
  q1 <- quant(s, 0.25, method); q3 <- quant(s, 0.75, method); md <- stats::median(s)
  iqr <- q3 - q1
  lo <- q1 - 1.5 * iqr; hi <- q3 + 1.5 * iqr
  inside <- s[s >= lo & s <= hi]
  list(q1 = q1, med = md, q3 = q3,
       wl = if (length(inside)) min(inside) else q1, wu = if (length(inside)) max(inside) else q3,
       lo = lo, hi = hi)
}

# Correlation and regression line of y on x (least squares), with 95% CIs
corr_stats <- function(x, y, method = "pearson") {
  n <- length(x)
  out <- list(n = n, r = NA_real_, r2 = NA_real_, b0 = NA_real_, b1 = NA_real_,
              ci_r = c(NA_real_, NA_real_), ci_b0 = c(NA_real_, NA_real_), ci_b1 = c(NA_real_, NA_real_))
  if (n < 3 || stats::sd(x) == 0 || stats::sd(y) == 0) return(out)
  r <- stats::cor(x, y, method = method)
  fit <- stats::lm(y ~ x)
  out$r <- r; out$r2 <- stats::cor(x, y)^2
  out$b0 <- unname(stats::coef(fit)[1]); out$b1 <- unname(stats::coef(fit)[2])
  if (n >= 4 && abs(r) < 1) {
    se <- if (method == "spearman") sqrt(1.06 / (n - 3)) else 1 / sqrt(n - 3)
    out$ci_r <- tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) * se)
  }
  ci <- suppressWarnings(stats::confint(fit))
  if (all(is.finite(ci))) { out$ci_b0 <- unname(ci[1, ]); out$ci_b1 <- unname(ci[2, ]) }
  out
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

# Regression equation: "y = 4.21 + 0.13 x" (ASCII, for plots) or "ŷ = 4,21 + 0,13 · x" (tables)
eq_text <- function(b0, b1, d, dec, ascii = FALSE) {
  if (is.na(b0) || is.na(b1)) return("\u2013")
  num <- function(v) { out <- fmt_fixed(v, d, dec); if (ascii) out else sub("^-", "\u2212", out) }
  paste0(if (ascii) "y = " else "\u0177 = ", num(b0),
         if (b1 < 0) (if (ascii) " - " else " \u2212 ") else " + ", num(abs(b1)),
         if (ascii) " x" else " \u00b7 x")
}

# The pairs of the scatter plot: both values present and (with a split) a group
scatter_data <- function(dd, xv, yv, split, L) {
  x <- dd$data[[xv]]; y <- dd$data[[yv]]
  grp <- if (!is.null(split)) dd$cats[[split]] else factor(rep(L$p_all, length(x)), levels = L$p_all)
  keep <- !is.na(x) & !is.na(y) & !is.na(grp)
  sd <- data.frame(x = x[keep], y = y[keep], group = droplevels(grp[keep]), row = which(keep))
  attr(sd, "n_nogroup") <- sum(!is.na(x) & !is.na(y) & is.na(grp))
  sd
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

# Keys of the rows of the descriptive table, in table order
expand_keys <- function(keys, pcts) {
  out <- character(0)
  for (k in unlist(stat_blocks)) {
    if (!k %in% keys) next
    out <- c(out, switch(k, quartiles = c("q1", "q2", "q3"), ci = c("ci_l", "ci_u"), k))
  }
  # extra percentiles after the quartiles (or after the dispersion block)
  if (length(pcts) > 0) {
    pos <- max(c(0, which(out %in% c(stat_blocks$centre, stat_blocks$spread, "q1", "q2", "q3"))))
    out <- append(out, paste0("pct_", pcts), after = pos)
  }
  out
}

# Label text of codes, e.g. "1 = Strongly disagree; 2 = Disagree"
codes_text <- function(lab, dec) {
  cd <- suppressWarnings(as.numeric(names(lab)))
  o <- order(cd)
  paste(paste0(fmt_short(cd[o], dec), " = ", lab[o]), collapse = "; ")
}

build_desc_table <- function(dd, vars, split, keys, method, pcts, d, L, transpose) {
  grp <- if (!is.null(split)) dd$cats[[split]] else NULL
  # Valid and Missing are always shown, at the top
  rows <- c("n", "missing", expand_keys(keys, pcts))
  cols <- list(); col_names <- character(0); any_multi <- FALSE; any_none <- FALSE
  for (v in vars) {
    x <- dd$data[[v]]
    glev <- if (is.null(grp)) "" else levels(grp)
    for (g in glev) {
      xx <- if (is.null(grp)) x else x[!is.na(grp) & grp == g]
      st <- compute_stats(xx, method, pcts)
      cell <- vapply(rows, function(k) {
        if (k %in% c("n", "missing")) return(fmt_int(st[[k]]))
        if (k == "mode") {
          if (st$mode_flag == "none") { any_none <<- TRUE; return("\u2013") }
          val <- fmt_fixed(st$mode, d, L$dec)
          if (st$mode_flag == "multi") { any_multi <<- TRUE; val <- paste0(val, " *") }
          return(val)
        }
        fmt_fixed(st[[k]], d, L$dec)
      }, character(1))
      cols[[length(cols) + 1]] <- cell
      col_names <- c(col_names, if (is.null(grp)) v else paste0(v, " (", g, ")"))
    }
  }
  row_labels <- vapply(rows, function(k) {
    if (startsWith(k, "pct_")) sprintf(L$pct_label, fmt_short(as.numeric(sub("pct_", "", k)), L$dec))
    else L$st[[k]]
  }, character(1))
  if (!transpose) {
    df <- data.frame(row_labels, do.call(cbind, cols), check.names = FALSE, stringsAsFactors = FALSE,
                     row.names = NULL)
    names(df) <- c("", col_names)
  } else {
    df <- data.frame(col_names, do.call(rbind, cols), check.names = FALSE, stringsAsFactors = FALSE,
                     row.names = NULL)
    names(df) <- c("", row_labels)
  }
  notes <- character(0); warns <- character(0)
  if (any_multi) notes <- c(notes, L$foot_mode_multi)
  if (any_none) notes <- c(notes, L$foot_mode_none)
  # values without a group are left out when splitting: say so
  if (!is.null(grp)) {
    for (v in vars) {
      k <- sum(!is.na(dd$data[[v]]) & is.na(grp))
      if (k > 0) notes <- c(notes, sprintf(L$foot_nogroup, v, k, split))
    }
  }
  # codes with labels, grouped when several variables share the same labels
  labv <- vars[vapply(vars, function(v) length(dd$labels[[v]]) > 0, logical(1))]
  if (length(labv)) {
    key <- vapply(labv, function(v) codes_text(dd$labels[[v]], L$dec), character(1))
    for (k in unique(key)) notes <- c(notes, sprintf(L$foot_codes, paste(labv[key == k], collapse = ", "), k))
  }
  dumv <- vars[dd$levels[vars] %in% "dummy"]
  if (length(dumv) && "mean" %in% keys) notes <- c(notes, sprintf(L$foot_dummy, paste(dumv, collapse = ", ")))
  if ("kurt" %in% keys) notes <- c(notes, L$foot_kurt)
  if ("cv" %in% keys) {
    notes <- c(notes, L$foot_cv)
    nonpos <- vars[vapply(vars, function(v) any(dd$data[[v]] <= 0, na.rm = TRUE), logical(1))]
    if (length(nonpos)) warns <- c(warns, sprintf(L$warn_cv, paste(nonpos, collapse = ", ")))
  }
  if ("ci" %in% keys) notes <- c(notes, L$foot_ci)
  ordv <- vars[dd$levels[vars] == "ordinal"]
  if (length(ordv) && any(c("mean", "sd", "variance", "cv", "se_mean", "ci") %in% keys))
    warns <- c(warns, sprintf(L$foot_ordinal, paste(ordv, collapse = ", ")))
  list(df = df, notes = notes, warns = warns)
}

# Frequency table; with labelled codes an extra column with the code
freq_table <- function(f, L, codes = NULL, labels = NULL) {
  cnt <- as.vector(table(f))
  nmiss <- sum(is.na(f)); ntot <- length(f); nval <- ntot - nmiss
  pct <- 100 * cnt / ntot; vpct <- 100 * cnt / max(nval, 1); cum <- cumsum(vpct)
  df <- data.frame(c(levels(f), if (nmiss > 0) L$fr[["missing"]], L$fr[["total"]]),
                   c(fmt_int(cnt), if (nmiss > 0) fmt_int(nmiss), fmt_int(ntot)),
                   c(fmt_fixed(pct, 1, L$dec), if (nmiss > 0) fmt_fixed(100 * nmiss / ntot, 1, L$dec), fmt_fixed(100, 1, L$dec)),
                   c(fmt_fixed(vpct, 1, L$dec), if (nmiss > 0) "", fmt_fixed(100, 1, L$dec)),
                   c(fmt_fixed(cum, 1, L$dec), if (nmiss > 0) "", ""),
                   stringsAsFactors = FALSE)
  names(df) <- unname(L$fr[c("cat", "count", "pct", "valid", "cum")])
  if (length(labels) > 0 && !is.null(codes)) {
    df <- cbind(setNames(data.frame(c(fmt_short(codes, L$dec), if (nmiss > 0) "", ""),
                                    stringsAsFactors = FALSE), L$fr[["code"]]), df)
  }
  df
}

# ---- Helpers: "How is this computed?" -----------------------------------------

# Part of the sorted values as a small table: position above, value below.
# hl: positions that are used (highlighted). With many values only the parts around hl are shown.
seq_window <- function(s, hl, f, L, show_all = 24, caption = NULL) {
  n <- length(s)
  hl <- unique(hl[hl >= 1 & hl <= n])
  idx <- if (n <= show_all) seq_len(n) else
    sort(unique(unlist(lapply(hl, function(h) max(1, h - 2):min(n, h + 2)))))
  pos <- list(tags$th(L$ex_pos)); val <- list(tags$th(L$ex_val)); prev <- 0
  for (i in idx) {
    if (i > prev + 1) { pos <- c(pos, list(tags$td("…"))); val <- c(val, list(tags$td("…"))) }
    cls <- if (i %in% hl) "hl" else NULL
    pos <- c(pos, list(tags$td(i, class = cls)))
    val <- c(val, list(tags$td(f(s[i]), class = cls)))
    prev <- i
  }
  if (prev < n) { pos <- c(pos, list(tags$td("…"))); val <- c(val, list(tags$td("…"))) }
  div(class = "table-wrap seq-wrap",
      if (!is.null(caption)) div(class = "seq-caption", caption),
      tags$table(class = "seq-table", tags$tr(class = "pos", pos), tags$tr(class = "val", val)))
}

# Several windows next to each other (e.g. Q1, median and Q3); with few values one table
seq_windows <- function(s, parts, f, L, show_all = 24) {
  if (length(s) <= show_all) return(seq_window(s, unlist(parts), f, L, show_all))
  div(class = "seq-row", lapply(names(parts), function(nm) seq_window(s, parts[[nm]], f, L, show_all, nm)))
}

# Computation table of the deviations from the mean (first rows, last rows and the sums)
dev_table <- function(v, f, L) {
  n <- length(v); m <- mean(v)
  idx <- if (n <= 8) seq_len(n) else c(1:5, n - 1, n)
  row <- function(i) tags$tr(tags$td(i), tags$td(f(v[i])), tags$td(f(v[i] - m)), tags$td(f((v[i] - m)^2)))
  body <- list(); prev <- 0
  for (i in idx) {
    if (i > prev + 1) body <- c(body, list(tags$tr(tags$td("…"), tags$td("…"), tags$td("…"), tags$td("…"))))
    body <- c(body, list(row(i))); prev <- i
  }
  body <- c(body, list(tags$tr(class = "sum", tags$td(L$ex_sum), tags$td(f(sum(v))),
                               tags$td(f(sum(v - m))), tags$td(f(sum((v - m)^2))))))
  div(class = "table-wrap",
      tags$table(class = "dev-table",
                 tags$thead(tags$tr(tags$th(L$ex_nr), tags$th("x"), tags$th("x − x̄"),
                                    tags$th("(x − x̄)²"))),
                 tags$tbody(body)))
}

# "How is this computed?": the formula with the data filled in, and the intermediate results that
# belong to that statistic. Returns a list of elements: text, formula or html.
explain_stat <- function(stat, x, method, L, d = 3, lab = NULL) {
  E <- L$ex; dec <- L$dec
  f <- function(v) fmt_fixed(v, d, dec)          # computed results: decimals of the settings
  fv <- function(v) fmt_short(v, dec)            # data values: as they are
  labof <- function(v) {                         # label of a code, if there is one
    k <- as.character(v)
    if (length(lab) && k %in% names(lab)) paste0(" (", lab[[k]], ")") else ""
  }
  v <- x[!is.na(x)]; n <- length(v); s <- sort(v)
  tx <- function(t) list(type = "text", txt = t)
  fm <- function(t) list(type = "formula", txt = t)
  ht <- function(h) list(type = "html", tag = h)
  need <- c(mean = 1, median = 1, mode = 1, sd = 2, cv = 2, mad = 1, mad_robust = 2, quartiles = 2,
            range = 1, skew = 3, kurt = 4, se_mean = 2, ci = 2)[[stat]]
  if (n < need) return(list(tx(E$too_few)))
  inputs <- function() fm(sprintf(E$inputs, n, f(mean(v)), if (n > 1) f(stats::sd(v)) else "–"))
  switch(stat,
    mean = {
      terms <- if (n <= 12) paste(fv(v), collapse = " + ") else
        paste(paste(fv(v[1:4]), collapse = " + "), "+ … +", fv(v[n]))
      list(tx(E$mean[1]), fm(sprintf(E$mean[3], terms, fv(sum(v)))),
           fm(sprintf(E$mean[2], fv(sum(v)), n, f(mean(v)))), tx(E$mean[4]))
    },
    median = {
      hl <- if (n %% 2 == 1) (n + 1) / 2 else c(n / 2, n / 2 + 1)
      line <- if (n %% 2 == 1) sprintf(E$median_odd, n, (n + 1) / 2, paste0(fv(s[(n + 1) / 2]), labof(s[(n + 1) / 2])))
              else sprintf(E$median_even, n, n / 2, n / 2 + 1, fv(s[n / 2]), fv(s[n / 2 + 1]),
                           paste0(fv(stats::median(s)), labof(stats::median(s))))
      list(tx(E$median_intro), tx(sprintf(E$sorted, n)), ht(seq_window(s, hl, fv, L)), fm(line), tx(E$median_note))
    },
    mode = {
      mi <- mode_info(v)
      tb <- sort(table(v), decreasing = TRUE)
      top <- utils::head(tb, 5)
      vals <- as.numeric(names(top))
      tab <- tags$table(class = "dev-table",
                        tags$thead(tags$tr(tags$th(E$mode_cols[1]), tags$th(E$mode_cols[2]))),
                        tags$tbody(lapply(seq_along(top), function(i)
                          tags$tr(class = if (top[[i]] == max(tb) && max(tb) > 1) "hl-row",
                                  tags$td(paste0(fv(vals[i]), labof(vals[i]))), tags$td(top[[i]])))))
      line <- switch(mi$flag,
        one = sprintf(E$mode_one, paste0(fv(mi$value), labof(mi$value)), mi$count),
        multi = sprintf(E$mode_multi, length(mi$values), mi$count,
                        paste(fv(utils::head(mi$values, 10)), collapse = "; ")),
        none = E$mode_none)
      list(tx(E$mode), ht(div(class = "table-wrap", tab)), fm(line), tx(E$mode_note))
    },
    sd = {
      ss <- sum((v - mean(v))^2); va <- ss / (n - 1)
      list(tx(sprintf(E$sd[1], f(mean(v)))), ht(dev_table(v, f, L)),
           fm(sprintf(E$sd[2], f(ss))), fm(sprintf(E$sd[3], f(ss), n - 1, f(va))),
           fm(sprintf(E$sd[4], f(va), f(sqrt(va)))), tx(E$sd[5]))
    },
    cv = list(inputs(), fm(sprintf(E$cv[1], f(stats::sd(v)), f(mean(v)), f(stats::sd(v) / mean(v)))), tx(E$cv[2])),
    mad = {
      md <- stats::median(v); ad <- sort(abs(v - md))
      hl <- if (n %% 2 == 1) (n + 1) / 2 else c(n / 2, n / 2 + 1)
      list(tx(sprintf(E$mad[1], fv(md), n)), ht(seq_window(ad, hl, fv, L)),
           fm(sprintf(E$mad[2], f(stats::median(ad)))), tx(E$mad[3]))
    },
    mad_robust = {
      m0 <- stats::median(abs(v - stats::median(v)))
      list(fm(sprintf(E$mad_robust[1], f(m0), f(1.4826 * m0))), tx(sprintf(E$mad_robust[2], f(stats::sd(v)))))
    },
    quartiles = {
      q1 <- quant(s, 0.25, method); q3 <- quant(s, 0.75, method); md <- stats::median(s)
      mpos <- if (n %% 2 == 1) (n + 1) / 2 else c(n / 2, n / 2 + 1)
      if (method == "halves") {
        h <- n %/% 2
        hpos <- function(off) if (h %% 2 == 1) off + (h + 1) / 2 else off + c(h / 2, h / 2 + 1)
        parts <- list(Q1 = hpos(0), Mdn = mpos, Q3 = hpos(n - h))
        how <- list(tx(sprintf(E$q_halves[1], h)), fm(sprintf(E$q_halves_pos, h, n - h + 1, n)), tx(E$q_halves[2]))
        calc <- list()
      } else {
        interp <- function(name, p) {
          pos <- 1 + p * (n - 1); j <- floor(pos); fr <- pos - j
          if (fr < 1e-9 || j >= n) return(fm(sprintf(E$q_exact, name, j, fv(s[j]))))
          fm(sprintf(E$q_interp, name, j, fv(fr), j + 1, j, fv(s[j]), fv(fr), fv(s[j + 1]), fv(s[j]),
                     f(s[j] + fr * (s[j + 1] - s[j]))))
        }
        p1 <- 1 + 0.25 * (n - 1); p3 <- 1 + 0.75 * (n - 1)
        parts <- list(Q1 = unique(c(floor(p1), ceiling(p1))), Mdn = mpos, Q3 = unique(c(floor(p3), ceiling(p3))))
        how <- list(fm(sprintf(E$q_type7[1], fv(p1), fv(p3))), tx(E$q_type7[2]))
        calc <- list(interp("Q1", 0.25), interp("Q3", 0.75))
      }
      c(list(tx(sprintf(E$sorted, n)), ht(seq_windows(s, parts, fv, L))), how, calc,
        list(fm(sprintf(E$quart[1], paste0(f(q1), labof(q1)), paste0(f(md), labof(md)), paste0(f(q3), labof(q3)))),
             fm(sprintf(E$quart[2], f(q3), f(q1), f(q3 - q1))), tx(E$quart[3])))
    },
    range = list(fm(sprintf(E$range[1], fv(max(v)), fv(min(v)), fv(max(v) - min(v)))), tx(E$range[2])),
    skew = {
      g <- skew_G1(v)
      cls <- if (is.na(g)) "–" else E$skew_class[if (abs(g) < 0.5) 1 else if (abs(g) <= 1) 2 else 3]
      list(tx(E$skew[1]), tx(E$skew[2]), inputs(), fm(sprintf(E$skew[3], f(mean(v)), f(stats::median(v)))),
           fm(sprintf(E$skew[4], f(g))), tx(sprintf(E$skew[5], cls)))
    },
    kurt = list(tx(E$kurt[1]), tx(E$kurt[2]), tx(E$kurt[3]), inputs(), fm(sprintf(E$kurt[4], f(kurt_G2(v))))),
    se_mean = list(inputs(), fm(sprintf(E$se_mean[1], f(stats::sd(v)), n, f(stats::sd(v) / sqrt(n)))), tx(E$se_mean[2])),
    ci = {
      se <- stats::sd(v) / sqrt(n); tq <- stats::qt(0.975, n - 1); m <- mean(v)
      list(inputs(), fm(sprintf(E$ci[1], n - 1, f(tq))),
           fm(sprintf(E$ci[2], f(m), f(tq), f(se), f(m - tq * se), f(m + tq * se))),
           tx(E$ci[3]), tx(E$ci[4]))
    })
}

# Computation table for r and b1: deviations from the means and their products
corr_table <- function(x, y, f, L) {
  n <- length(x); mx <- mean(x); my <- mean(y)
  idx <- if (n <= 8) seq_len(n) else c(1:5, n - 1, n)
  cells <- function(i) list(i, f(x[i]), f(y[i]), f(x[i] - mx), f(y[i] - my), f((x[i] - mx) * (y[i] - my)),
                            f((x[i] - mx)^2), f((y[i] - my)^2))
  body <- list(); prev <- 0
  for (i in idx) {
    if (i > prev + 1) body <- c(body, list(tags$tr(lapply(1:8, function(j) tags$td("\u2026")))))
    body <- c(body, list(tags$tr(lapply(cells(i), tags$td)))); prev <- i
  }
  body <- c(body, list(tags$tr(class = "sum", tags$td(L$ex_sum), tags$td(f(sum(x))), tags$td(f(sum(y))),
                               tags$td(f(sum(x - mx))), tags$td(f(sum(y - my))),
                               tags$td(f(sum((x - mx) * (y - my)))), tags$td(f(sum((x - mx)^2))),
                               tags$td(f(sum((y - my)^2))))))
  hd <- c(L$ex_nr, "x", "y", "x \u2212 x\u0304", "y \u2212 \u0233", "(x \u2212 x\u0304)(y \u2212 \u0233)",
          "(x \u2212 x\u0304)\u00b2", "(y \u2212 \u0233)\u00b2")
  div(class = "table-wrap", tags$table(class = "dev-table", tags$thead(tags$tr(lapply(hd, tags$th))),
                                       tags$tbody(body)))
}

rank_table <- function(x, y, fv, f, L) {
  n <- length(x); rx <- rank(x); ry <- rank(y)
  idx <- if (n <= 8) seq_len(n) else c(1:5, n - 1, n)
  body <- list(); prev <- 0
  for (i in idx) {
    if (i > prev + 1) body <- c(body, list(tags$tr(lapply(1:5, function(j) tags$td("\u2026")))))
    body <- c(body, list(tags$tr(tags$td(i), tags$td(fv(x[i])), tags$td(fmt_short(rx[i], L$dec)),
                                 tags$td(fv(y[i])), tags$td(fmt_short(ry[i], L$dec)))))
    prev <- i
  }
  div(class = "table-wrap", tags$table(class = "dev-table",
      tags$thead(tags$tr(lapply(c(L$ex_nr, "x", L$rank_x, "y", L$rank_y), tags$th))), tags$tbody(body)))
}

explain_corr <- function(x, y, method, est, L, d = 3) {
  E <- L$exr; dec <- L$dec
  f <- function(v) fmt_fixed(v, d, dec); fv <- function(v) fmt_short(v, dec)
  tx <- function(t) list(type = "text", txt = t)
  fm <- function(t) list(type = "formula", txt = t)
  ht <- function(h) list(type = "html", tag = h)
  n <- length(x)
  if (n < 3 || stats::sd(x) == 0 || stats::sd(y) == 0) return(list(tx(E$too_few)))
  mx <- mean(x); my <- mean(y)
  sxy <- sum((x - mx) * (y - my)); sxx <- sum((x - mx)^2); syy <- sum((y - my)^2)
  r <- sxy / sqrt(sxx * syy); b1 <- sxy / sxx; b0 <- my - b1 * mx
  out <- list()
  if (method == "spearman") {
    rho <- stats::cor(x, y, method = "spearman")
    out <- c(out, list(tx(E$intro_rho), tx(E$rank_intro), ht(rank_table(x, y, fv, f, L)),
                       fm(sprintf(E$rho, f(rho))), tx(E$reg_note)))
  } else {
    out <- c(out, list(tx(E$intro_r)))
  }
  out <- c(out, list(
    tx(sprintf(E$table_intro, f(mx), f(my))), ht(corr_table(x, y, f, L)),
    fm(sprintf(E$r, f(sxy), f(sxx), f(syy), f(r))),
    fm(sprintf(E$b1, f(sxy), f(sxx), f(b1))),
    tx(sprintf(E$b1_alt, f(r), f(stats::sd(y)), f(stats::sd(x)), f(b1))),
    fm(sprintf(E$b0, f(my), f(b1), f(mx), f(b0))),
    fm(sprintf(E$eq, eq_text(b0, b1, d, dec))),
    fm(sprintf(E$r2, f(r), f(r^2), fmt_fixed(100 * r^2, 1, dec)))))
  if (est) {
    rr <- if (method == "spearman") stats::cor(x, y, method = "spearman") else r
    if (n >= 4 && abs(rr) < 1) {
      se <- if (method == "spearman") sqrt(1.06 / (n - 3)) else 1 / sqrt(n - 3)
      z <- atanh(rr); q <- stats::qnorm(0.975)
      first <- if (method == "spearman") sprintf(E$ci_rho, f(z), f(se)) else sprintf(E$ci_r[1], f(z), f(se))
      out <- c(out, list(fm(first),
                         fm(sprintf(E$ci_r[2], f(z - q * se), f(z + q * se), f(tanh(z - q * se)), f(tanh(z + q * se))))))
    }
    se_e <- sqrt(sum((y - b0 - b1 * x)^2) / (n - 2)); tq <- stats::qt(0.975, n - 2)
    se1 <- se_e / sqrt(sxx); se0 <- se_e * sqrt(1 / n + mx^2 / sxx)
    out <- c(out, list(
      fm(sprintf(E$ci_b[1], f(se_e), n - 2, f(tq))),
      fm(sprintf(E$ci_b[2], f(se1), f(b1), f(tq), f(se1), f(b1 - tq * se1), f(b1 + tq * se1))),
      fm(sprintf(E$ci_b[3], f(se0), f(b0), f(tq), f(se0), f(b0 - tq * se0), f(b0 + tq * se0)))))
  }
  out
}

# ---- Plots -------------------------------------------------------------------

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

no_edits <- list(xt = "", yt = "", xlim = c(NA, NA), ylim = c(NA, NA))

# Axis limits: the user's values where given, otherwise the standard
merge_lim <- function(user, rng, default = NULL) {
  if (is.null(user) || all(is.na(user)) || is.null(rng)) return(default)
  pad <- 0.05 * diff(range(rng)); if (pad == 0) pad <- 1
  lim <- c(if (is.na(user[1])) min(rng) - pad else user[1],
           if (is.na(user[2])) max(rng) + pad else user[2])
  if (lim[1] >= lim[2]) return(default)
  lim
}

finish <- function(g, ed, xlab, ylab, xr = NULL, yr = NULL, dec = ".", expand = TRUE,
                   xdef = NULL, ydef = NULL) {
  ed <- ed %||% no_edits
  g + labs(x = if (nzchar(ed$xt)) ed$xt else xlab, y = if (nzchar(ed$yt)) ed$yt else ylab) +
    coord_cartesian(xlim = merge_lim(ed$xlim, xr, xdef), ylim = merge_lim(ed$ylim, yr, ydef),
                    expand = expand)
}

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

# Values of one variable with group (and labels for outliers); NA values left out
prep_num <- function(dd, var, split, L, label_var = NULL) {
  x <- dd$data[[var]]
  grp <- if (!is.null(split)) dd$cats[[split]] else factor(rep(L$p_all, length(x)), levels = L$p_all)
  lab <- if (!is.null(label_var)) as.character(dd$data[[label_var]]) else as.character(seq_along(x))
  keep <- !is.na(x) & !is.na(grp)
  pd <- data.frame(value = x[keep], group = droplevels(grp[keep]), row = which(keep),
                   label = lab[keep], stringsAsFactors = FALSE)
  # group labels with the number of values
  cnt <- table(pd$group)
  levels(pd$group) <- paste0(names(cnt), " (", sprintf(L$p_n, as.integer(cnt)), ")")
  attr(pd, "n_missing") <- sum(is.na(x))
  attr(pd, "n_nogroup") <- if (!is.null(split)) sum(!is.na(x) & is.na(grp)) else 0
  pd
}

# Subtitle with a second line about left-out values (or an empty line, so that plots line up)
subtitle_missing <- function(pd, L, base) {
  nm <- attr(pd, "n_missing") %||% 0
  ng <- attr(pd, "n_nogroup") %||% 0
  extra <- c(if (nm > 0) sprintf(L$p_missing_left, nm), if (ng > 0) sprintf(L$p_nogroup, ng))
  paste0(base, "\n", if (length(extra)) paste(extra, collapse = "; ") else " ")
}

plot_distribution <- function(pd, var, auto_bins, bins, show_dens, L, ed, show_norm = FALSE) {
  lev <- levels(pd$group); k <- length(lev)
  nb <- if (isTRUE(auto_bins)) max(5, min(50, grDevices::nclass.FD(pd$value))) else bins
  g <- ggplot(pd, aes(value)) +
    geom_histogram(aes(y = after_stat(density), fill = group), bins = nb,
                   colour = "white", linewidth = 0.4, alpha = if (show_dens) 0.45 else 0.8)
  dd <- pd[ave(pd$value, pd$group, FUN = function(v) length(v) >= 2 && stats::sd(v) > 0) == 1, ]
  if (show_dens && nrow(dd) > 0)
    g <- g + geom_density(data = dd, aes(colour = group), linewidth = 0.9)
  # normal curve with the same mean and SD (a reference, drawn dashed)
  if (show_norm && nrow(dd) > 0) {
    nc <- do.call(rbind, lapply(split(dd, droplevels(dd$group)), function(d) {
      m <- mean(d$value); s <- stats::sd(d$value); r <- range(d$value); pad <- 0.1 * diff(r)
      xs <- seq(r[1] - pad, r[2] + pad, length.out = 200)
      data.frame(value = xs, y = stats::dnorm(xs, m, s), group = d$group[1])
    }))
    nc$group <- factor(as.character(nc$group), levels = lev)
    g <- g + geom_line(data = nc, aes(value, y), colour = "#191919", linetype = "dashed", linewidth = 0.8)
  }
  g <- g + man_fill(group_cols(lev), guide = "none") +
    man_colour(group_cols(lev), guide = "none") +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(labels = axis_labels(L$dec), expand = expansion(mult = c(0, 0.08)))
  if (k > 1) g <- g + facet_wrap(~group, ncol = 1)
  g <- g + labs(title = var, subtitle = subtitle_missing(pd, L, if (show_dens) L$p_hist_dens else L$p_hist),
                caption = if (show_norm) L$p_norm_caption) +
    base_theme
  finish(g, ed, var, L$p_density, xr = range(pd$value), yr = c(0, 1), dec = L$dec)
}

plot_dot <- function(pd, var, L, ed) {
  lev <- levels(pd$group)
  u <- sort(unique(pd$value))
  whole <- all(abs(pd$value - round(pd$value)) < 1e-9)
  if (whole && length(u) <= 40) {
    pd$bin <- pd$value
  } else {
    w <- diff(range(pd$value)) / 30
    pd$bin <- min(pd$value) + (floor((pd$value - min(pd$value)) / w) + 0.5) * w
  }
  pd <- pd[order(pd$group, pd$bin, pd$value), ]
  pd$stack <- stats::ave(pd$value, pd$group, pd$bin, FUN = seq_along)
  mx <- max(pd$stack)
  size <- max(0.8, min(3.6, 3.6 * 20 / max(mx, 20)))
  g <- ggplot(pd, aes(bin, stack)) +
    geom_point(aes(fill = group), shape = 21, colour = "white", stroke = 0.3, size = size) +
    man_fill(group_cols(lev), guide = "none") +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(labels = axis_labels(L$dec), expand = expansion(mult = c(0.03, 0.08)))
  if (length(lev) > 1) g <- g + facet_wrap(~group, ncol = 1)
  g <- g + labs(title = var, subtitle = subtitle_missing(pd, L, L$p_dot)) + base_theme
  finish(g, ed, var, L$p_count, xr = range(pd$value), yr = c(0, mx), dec = L$dec)
}

plot_qq <- function(pd, var, L, ed) {
  lev <- levels(pd$group)
  parts <- lapply(split(pd, pd$group), function(d) {
    if (nrow(d) < 3 || stats::sd(d$value) == 0) return(NULL)
    d <- d[order(d$value), ]
    d$z <- (d$value - mean(d$value)) / stats::sd(d$value)
    d$theo <- stats::qnorm(stats::ppoints(nrow(d)))
    d
  })
  qd <- do.call(rbind, parts)
  validate(need(!is.null(qd) && nrow(qd) > 0, L$msg_too_few))
  rng <- range(c(qd$z, qd$theo))
  g <- ggplot(qd, aes(theo, z)) +
    geom_abline(intercept = 0, slope = 1, colour = col_ref, linewidth = 0.7) +
    geom_point(aes(fill = group), shape = 21, colour = "white", stroke = 0.3,
               size = if (nrow(qd) > 500) 1.8 else 2.6) +
    man_fill(group_cols(lev), guide = "none") +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(labels = axis_labels(L$dec))
  if (length(lev) > 1) g <- g + facet_wrap(~group, nrow = 1)
  g <- g + labs(title = var, subtitle = subtitle_missing(pd, L, L$p_qq)) +
    base_theme + theme(aspect.ratio = 1)
  finish(g, ed, L$p_qq_x, L$p_qq_y, xr = rng, yr = rng, dec = L$dec, xdef = rng, ydef = rng)
}

plot_box <- function(pd, var, show_box, show_violin, show_points, label_out, method, L, ed) {
  lev <- levels(pd$group); k <- length(lev)
  pd$pos <- as.integer(pd$group)
  bs <- do.call(rbind, lapply(seq_len(k), function(i) {
    b <- box_stats(pd$value[pd$pos == i], method)
    data.frame(pos = i, group = lev[i], q1 = b$q1, med = b$med, q3 = b$q3, wl = b$wl, wu = b$wu,
               lo = b$lo, hi = b$hi)
  }))
  pd$out <- pd$value < bs$lo[pd$pos] | pd$value > bs$hi[pd$pos]
  hw <- if (show_violin) 0.12 else 0.2   # half width of the box
  g <- ggplot()
  if (show_violin) {
    vd <- pd[stats::ave(pd$value, pd$pos, FUN = function(v) length(v) >= 2 && stats::sd(v) > 0) == 1, ]
    if (nrow(vd) > 0)
      g <- g + geom_violin(data = vd, aes(x = pos, y = value, group = pos, fill = group),
                           colour = NA, alpha = 0.3, width = 0.8, scale = "width")
  }
  if (show_points) {
    pd$xj <- pd$pos + soft_jitter(pd$row) * (if (show_violin) 0.3 else 0.25)
    g <- g + geom_point(data = pd, aes(x = xj, y = value, fill = group), shape = 21, colour = "white",
                        stroke = 0.3, size = if (nrow(pd) > 500) 1.4 else 2.2, alpha = 0.75)
  }
  if (show_box) {
    g <- g +
      geom_segment(data = bs, aes(x = pos, xend = pos, y = wl, yend = q1), colour = "#333333", linewidth = 0.6) +
      geom_segment(data = bs, aes(x = pos, xend = pos, y = q3, yend = wu), colour = "#333333", linewidth = 0.6) +
      geom_segment(data = bs, aes(x = pos - hw / 2, xend = pos + hw / 2, y = wl, yend = wl), colour = "#333333", linewidth = 0.6) +
      geom_segment(data = bs, aes(x = pos - hw / 2, xend = pos + hw / 2, y = wu, yend = wu), colour = "#333333", linewidth = 0.6) +
      geom_rect(data = bs, aes(xmin = pos - hw, xmax = pos + hw, ymin = q1, ymax = q3),
                fill = "white", alpha = if (show_points) 0.55 else 0.9, colour = "#333333", linewidth = 0.6) +
      geom_segment(data = bs, aes(x = pos - hw, xend = pos + hw, y = med, yend = med),
                   colour = "#191919", linewidth = 1.2)
    if (!show_points && any(pd$out))
      g <- g + geom_point(data = pd[pd$out, ], aes(x = pos, y = value, fill = group), shape = 21,
                          colour = "white", stroke = 0.3, size = 2.6)
  }
  if (label_out && any(pd$out)) {
    od <- pd[pd$out, ]
    od$xl <- od$pos + (if (show_points) soft_jitter(od$row) * (if (show_violin) 0.3 else 0.25) else 0) + 0.06
    g <- g + geom_text(data = od, aes(x = xl, y = value, label = label), hjust = 0, size = 3.4,
                       colour = "#191919")
  }
  g <- g + man_fill(group_cols(lev), guide = "none") +
    scale_x_continuous(breaks = seq_len(k), labels = lev, expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = axis_labels(L$dec)) +
    labs(title = var, subtitle = subtitle_missing(pd, L, L$p_box)) + base_theme +
    theme(panel.grid.major.x = element_blank())
  finish(g, ed, "", var, yr = range(pd$value), dec = L$dec)
}

plot_rain <- function(pd, var, horizontal, method, L, ed) {
  lev <- levels(pd$group); k <- length(lev)
  # horizontal: first group on top
  pd$pos <- if (horizontal) k + 1L - as.integer(pd$group) else as.integer(pd$group)
  lev_pos <- if (horizontal) rev(lev) else lev
  # cloud: density per group, scaled to a height of 0.45 above the box
  cl <- do.call(rbind, lapply(seq_len(k), function(i) {
    v <- pd$value[pd$pos == i]
    if (length(v) < 2 || stats::sd(v) == 0) return(NULL)
    de <- stats::density(v, n = 256, from = min(v), to = max(v))
    h <- de$y / max(de$y) * 0.45
    data.frame(pos = i, group = lev_pos[i], val = c(de$x, rev(de$x)),
               off = i + 0.1 + c(h, rep(0, length(h))))
  }))
  bs <- do.call(rbind, lapply(seq_len(k), function(i) {
    b <- box_stats(pd$value[pd$pos == i], method)
    data.frame(pos = i, q1 = b$q1, med = b$med, q3 = b$q3, wl = b$wl, wu = b$wu)
  }))
  # rain: the values below the box
  pd$off <- pd$pos - 0.22 + soft_jitter(pd$row) * 0.09
  bw <- 0.035
  # Horizontal: values on the x-axis; vertical: values on the y-axis.
  # Position (a) and value (b) are swapped into x and y as needed.
  to_xy <- function(a, b) if (horizontal) list(x = b, y = a) else list(x = a, y = b)
  g <- ggplot()
  if (!is.null(cl)) {
    xy <- to_xy(cl$off, cl$val)
    cl$x <- xy$x; cl$y <- xy$y
    g <- g + geom_polygon(data = cl, aes(x, y, group = pos, fill = group),
                          alpha = 0.55, colour = "white", linewidth = 0.4)
  }
  whisk <- rbind(data.frame(a1 = bs$pos, a2 = bs$pos, b1 = bs$wl, b2 = bs$q1),
                 data.frame(a1 = bs$pos, a2 = bs$pos, b1 = bs$q3, b2 = bs$wu))
  medl <- data.frame(a1 = bs$pos - bw, a2 = bs$pos + bw, b1 = bs$med, b2 = bs$med)
  seg_xy <- function(d) {
    p1 <- to_xy(d$a1, d$b1); p2 <- to_xy(d$a2, d$b2)
    data.frame(x = p1$x, y = p1$y, xend = p2$x, yend = p2$y)
  }
  r1 <- to_xy(bs$pos - bw, bs$q1); r2 <- to_xy(bs$pos + bw, bs$q3)
  rect_df <- data.frame(xmin = r1$x, xmax = r2$x, ymin = r1$y, ymax = r2$y)
  xy <- to_xy(pd$off, pd$value); pd$x <- xy$x; pd$y <- xy$y
  g <- g +
    geom_segment(data = seg_xy(whisk), aes(x = x, xend = xend, y = y, yend = yend),
                 colour = "#333333", linewidth = 0.6) +
    geom_rect(data = rect_df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = "white", colour = "#333333", linewidth = 0.6) +
    geom_segment(data = seg_xy(medl), aes(x = x, xend = xend, y = y, yend = yend),
                 colour = "#191919", linewidth = 1.2) +
    geom_point(data = pd, aes(x, y, fill = group), shape = 21, colour = "white", stroke = 0.3,
               size = if (nrow(pd) > 500) 1.3 else 2, alpha = 0.8) +
    man_fill(group_cols(lev), guide = "none") +
    labs(title = var, subtitle = subtitle_missing(pd, L, L$p_rain)) + base_theme
  pos_exp <- expansion(add = c(0.45, 0.65))
  if (horizontal) {
    g <- g + scale_y_continuous(breaks = seq_len(k), labels = lev_pos, expand = pos_exp) +
      scale_x_continuous(labels = axis_labels(L$dec)) + theme(panel.grid.major.y = element_blank())
    finish(g, ed, var, "", xr = range(pd$value), dec = L$dec)
  } else {
    g <- g + scale_x_continuous(breaks = seq_len(k), labels = lev, expand = pos_exp) +
      scale_y_continuous(labels = axis_labels(L$dec)) + theme(panel.grid.major.x = element_blank())
    finish(g, ed, "", var, yr = range(pd$value), dec = L$dec)
  }
}

plot_interval <- function(pd, var, L, ed) {
  lev <- levels(pd$group); k <- length(lev)
  st <- do.call(rbind, lapply(seq_len(k), function(i) {
    v <- pd$value[as.integer(pd$group) == i]
    n <- length(v)
    if (n < 2) return(NULL)
    se <- stats::sd(v) / sqrt(n); tq <- stats::qt(0.975, n - 1)
    data.frame(pos = i, group = lev[i], m = mean(v), lo = mean(v) - tq * se, hi = mean(v) + tq * se)
  }))
  validate(need(!is.null(st), L$msg_too_few))
  g <- ggplot(st, aes(pos, m)) +
    geom_errorbar(aes(ymin = lo, ymax = hi, colour = group), width = 0.12, linewidth = 0.9) +
    geom_point(aes(fill = group), shape = 21, colour = "white", stroke = 0.6, size = 4) +
    man_fill(group_cols(lev), guide = "none") +
    man_colour(group_cols(lev), guide = "none") +
    scale_x_continuous(breaks = st$pos, labels = st$group, expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = axis_labels(L$dec)) +
    labs(title = var, subtitle = subtitle_missing(pd, L, L$p_interval)) + base_theme +
    theme(panel.grid.major.x = element_blank())
  finish(g, ed, "", var, yr = range(c(st$lo, st$hi)), dec = L$dec)
}

plot_scatter <- function(dd, xv, yv, split, line, marg, L, ed, band = FALSE, d = 3) {
  sd <- scatter_data(dd, xv, yv, split, L)
  n_nogroup <- attr(sd, "n_nogroup")
  validate(need(nrow(sd) >= 3, L$msg_too_few))
  lev <- levels(sd$group); k <- length(lev)
  facets <- k > 3
  colour_groups <- !is.null(split) && !facets
  cols <- if (colour_groups) group_cols(lev) else setNames(rep(col_main, k), lev)
  # a dummy (0/1) on an axis: the points are spread out a little, so that they do not overlap;
  # lines and statistics use the values 0 and 1 themselves
  xd <- isTRUE(dd$levels[xv] == "dummy"); yd <- isTRUE(dd$levels[yv] == "dummy")
  sd$xp <- if (xd) sd$x + soft_jitter(sd$row) * 0.09 else sd$x
  sd$yp <- if (yd) sd$y + soft_jitter(sd$row * 7 + 3) * 0.09 else sd$y
  xr <- if (xd) c(-0.25, 1.25) else range(sd$x); yr <- if (yd) c(-0.25, 1.25) else range(sd$y)
  pad <- function(r) { p <- 0.04 * diff(r); if (p == 0) p <- 1; r + c(-p, p) }
  xl <- merge_lim(ed$xlim, xr, pad(xr)); yl <- merge_lim(ed$ylim, yr, pad(yr))
  dummy_scale <- function(v, scale_fun) {
    lab <- dd$labels[[v]]
    scale_fun(breaks = c(0, 1), labels = paste0(c("0", "1"), " = ", c(lab[["0"]] %||% "0", lab[["1"]] %||% "1")))
  }
  n <- nrow(sd)
  main <- ggplot(sd, aes(x, y)) +
    geom_point(aes(x = xp, y = yp, fill = group), shape = 21, colour = "white", stroke = 0.4,
               size = if (n > 1000) 1.6 else 2.6, alpha = if (n >= 200) 0.65 else 0.9)
  if (line == "lm") {
    # with groups the band gets the colour of the group, otherwise the colour of the line
    main <- main + if (colour_groups)
      geom_smooth(aes(colour = group, fill = group), method = "lm", formula = y ~ x,
                  se = band, level = 0.95, alpha = 0.18, linewidth = 1)
    else geom_smooth(aes(colour = group), fill = col_mean, method = "lm", formula = y ~ x,
                     se = band, level = 0.95, alpha = 0.18, linewidth = 1)
  }
  smooth_left_out <- FALSE
  if (line == "smooth") {
    sm <- smooth_curves(sd)
    smooth_left_out <- sm$left_out
    if (!is.null(sm$data)) main <- main + geom_line(data = sm$data, aes(x, y, colour = group), linewidth = 1)
  }
  line_col <- if (colour_groups) cols else setNames(rep(col_mean, k), lev)
  main <- main +
    man_fill(cols, guide = if (colour_groups) "legend" else "none") +
    man_colour(line_col, guide = "none") +
    (if (xd) dummy_scale(xv, scale_x_continuous) else scale_x_continuous(labels = axis_labels(L$dec))) +
    (if (yd) dummy_scale(yv, scale_y_continuous) else scale_y_continuous(labels = axis_labels(L$dec))) +
    labs(x = if (nzchar(ed$xt)) ed$xt else xv, y = if (nzchar(ed$yt)) ed$yt else yv) +
    coord_cartesian(xlim = xl, ylim = yl, expand = FALSE) + base_theme +
    theme(legend.position = if (colour_groups) "bottom" else "none", legend.justification = "center") +
    guides(fill = guide_legend(override.aes = list(size = 4, alpha = 1)))
  if (facets) main <- main + facet_wrap(~group)
  # the regression equation(s) as caption, when the straight line is drawn
  if (line == "lm") {
    eqs <- vapply(lev, function(g) {
      st <- corr_stats(sd$x[sd$group == g], sd$y[sd$group == g])
      e <- eq_text(st$b0, st$b1, d, L$dec, ascii = TRUE)
      if (k > 1) paste0(g, ": ", e) else sprintf(L$p_eq_line, e)
    }, character(1))
    main <- main + labs(caption = paste(eqs, collapse = "\n"))
  }
  if (smooth_left_out) main <- main + labs(caption = L$p_smooth_few)
  title <- paste0(L$p_scatter, ": ", yv, " - ", xv)
  sub <- sprintf(L$p_n, n)
  if (n_nogroup > 0) sub <- paste0(sub, "; ", sprintf(L$p_nogroup, n_nogroup))
  if (marg == "none" || facets) {
    return(main + labs(title = title, subtitle = sub))
  }
  # Distributions in the margins, on exactly the same axis ranges as the scatter plot.
  # Density curves are computed with stats::density, so that their tails continue beyond the
  # lowest and highest value instead of stopping abruptly. The axis of the curves or bars gets
  # room above the highest point (the coordinate system has expand = FALSE, which would
  # otherwise cut off the peak).
  thm_m <- theme_void(base_size = 13) + theme(legend.position = "none", plot.margin = margin(2, 12, 2, 8))
  if (marg == "density") {
    dens <- function(v, g) {
      if (length(v) < 2 || stats::sd(v) == 0) return(NULL)
      d <- stats::density(v)
      data.frame(pos = d$x, h = d$y, group = g)
    }
    dx <- do.call(rbind, lapply(lev, function(g) dens(sd$x[sd$group == g], g)))
    dy <- do.call(rbind, lapply(lev, function(g) dens(sd$y[sd$group == g], g)))
    if (is.null(dx) || is.null(dy)) return(main + labs(title = title, subtitle = sub))
    dx$group <- factor(dx$group, levels = lev); dy$group <- factor(dy$group, levels = lev)
    top <- ggplot(dx, aes(pos, h)) +
      geom_ribbon(aes(ymin = 0, ymax = h, fill = group), alpha = 0.25, colour = NA) +
      geom_line(aes(colour = group), linewidth = 0.8)
    right <- ggplot(dy, aes(h, pos)) +
      geom_ribbon(aes(xmin = 0, xmax = h, fill = group), alpha = 0.25, colour = NA, orientation = "y") +
      geom_path(aes(colour = group), linewidth = 0.8)
    top_max <- max(dx$h); right_max <- max(dy$h)
  } else {
    top <- ggplot(sd, aes(x, fill = group)) +
      geom_histogram(bins = max(5, min(40, grDevices::nclass.FD(sd$x))), colour = "white", linewidth = 0.3,
                     position = "stack")
    right <- ggplot(sd, aes(y = y, fill = group)) +
      geom_histogram(bins = max(5, min(40, grDevices::nclass.FD(sd$y))), colour = "white", linewidth = 0.3,
                     position = "stack")
    top_max <- max(layer_data(top)$ymax, na.rm = TRUE)
    right_max <- max(layer_data(right)$xmax, na.rm = TRUE)
  }
  top <- top + man_fill(cols) + man_colour(cols) +
    coord_cartesian(xlim = xl, ylim = c(0, 1.1 * top_max), expand = FALSE) + thm_m
  right <- right + man_fill(cols) + man_colour(cols) +
    coord_cartesian(xlim = c(0, 1.1 * right_max), ylim = yl, expand = FALSE) + thm_m
  legend <- NULL
  if (colour_groups) {
    gl <- ggplotGrob(main + theme(legend.position = "right", legend.direction = "vertical"))
    idx <- grep("guide-box", gl$layout$name)
    idx <- idx[vapply(idx, function(i) !inherits(gl$grobs[[i]], "zeroGrob"), logical(1))]
    if (length(idx)) legend <- gl$grobs[[idx[1]]]
  }
  gm <- ggplotGrob(main + theme(legend.position = "none"))
  gt <- ggplotGrob(top); gr <- ggplotGrob(right)
  if (length(gm$widths) == length(gt$widths)) {
    w <- grid::unit.pmax(gm$widths, gt$widths); gm$widths <- w; gt$widths <- w
  }
  if (length(gm$heights) == length(gr$heights)) {
    h <- grid::unit.pmax(gm$heights, gr$heights); gm$heights <- h; gr$heights <- h
  }
  composite(function() {
    grid::grid.newpage()
    lay <- grid::grid.layout(3, 2, widths = grid::unit(c(4, 1), "null"),
                             heights = grid::unit.c(grid::unit(3.2, "lines"), grid::unit(1, "null"), grid::unit(4, "null")))
    grid::pushViewport(grid::viewport(layout = lay))
    grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 1:2))
    grid::grid.text(title, x = grid::unit(10, "pt"), y = grid::unit(1, "npc") - grid::unit(1.1, "lines"),
                    just = "left", gp = grid::gpar(fontsize = 14, fontface = "bold"))
    grid::grid.text(sub, x = grid::unit(10, "pt"), y = grid::unit(1, "npc") - grid::unit(2.4, "lines"),
                    just = "left", gp = grid::gpar(fontsize = 11, col = "#555555"))
    grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.row = 2, layout.pos.col = 1)); grid::grid.draw(gt); grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.row = 3, layout.pos.col = 1)); grid::grid.draw(gm); grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.row = 3, layout.pos.col = 2)); grid::grid.draw(gr); grid::popViewport()
    if (!is.null(legend)) {
      grid::pushViewport(grid::viewport(layout.pos.row = 2, layout.pos.col = 2)); grid::grid.draw(legend); grid::popViewport()
    }
    grid::popViewport()
  })
}

# Values in the order of time (or of the rows), one line per group
plot_line <- function(dd, var, tvar, tdates, split, L, ed) {
  x <- dd$data[[var]]
  n <- length(x)
  is_date <- !is.null(tdates)
  t <- if (tvar == ".row") seq_len(n) else if (is_date) tdates else dd$data[[tvar]]
  grp <- if (!is.null(split)) dd$cats[[split]] else factor(rep(L$p_all, n), levels = L$p_all)
  keep <- !is.na(x) & !is.na(t) & !is.na(grp)
  ld <- data.frame(t = t[keep], value = x[keep], group = droplevels(grp[keep]))
  validate(need(nrow(ld) >= 2, L$msg_too_few))
  ld <- ld[order(ld$group, ld$t), ]
  lev <- levels(ld$group); k <- length(lev)
  cols <- if (k > 1) group_cols(lev) else setNames(col_main, lev)
  g <- ggplot(ld, aes(t, value, colour = group, group = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = if (nrow(ld) > 200) 0.9 else 1.8) +
    man_colour(cols, guide = if (k > 1) "legend" else "none") +
    scale_y_continuous(labels = axis_labels(L$dec))
  g <- g + if (is_date) scale_x_date(labels = function(b) format(b, "%Y-%m")) else
    scale_x_continuous(labels = axis_labels(L$dec))
  nm <- sum(is.na(x)); ng <- if (!is.null(split)) sum(!is.na(x) & is.na(grp)) else 0
  extra <- c(if (nm > 0) sprintf(L$p_missing_left, nm), if (ng > 0) sprintf(L$p_nogroup, ng))
  sub <- paste0(if (tvar == ".row") L$p_line_row else L$p_line_time, "\n",
                if (length(extra)) paste(extra, collapse = "; ") else " ")
  g <- g + labs(title = var, subtitle = sub) + base_theme
  finish(g, ed, if (tvar == ".row") L$row_number else tvar, var,
         xr = if (is_date) NULL else range(ld$t), yr = range(ld$value), dec = L$dec)
}

cat_counts <- function(f) {
  tb <- table(f)
  data.frame(cat = factor(names(tb), levels = names(tb)), n = as.vector(tb))
}

plot_barpie <- function(f, var, show, L, ed) {
  cd <- cat_counts(f)
  N <- sum(cd$n); cd$pct <- 100 * cd$n / N
  validate(need(N > 0, L$msg_too_few))
  k <- nrow(cd)
  validate(need(k <= max_categories, sprintf(L$msg_too_many, max_categories)))
  cd$val <- if (show == "pct") cd$pct else cd$n
  cd$lab <- if (show == "pct") paste0(fmt_fixed(cd$pct, 1, L$dec), "%") else as.character(cd$n)
  long <- max(nchar(levels(cd$cat))) > 10 || k > 6
  bar <- ggplot(cd, aes(cat, val)) +
    geom_col(fill = col_main, width = 0.7) +
    geom_text(aes(label = lab), vjust = -0.5, size = 3.6, colour = "#191919") +
    scale_y_continuous(labels = if (show == "pct") pct_axis(L$dec) else axis_labels(L$dec),
                       expand = expansion(mult = c(0, 0.12))) +
    labs(title = L$p_bar, subtitle = paste0(var, "\n", sprintf(L$p_n, N))) + base_theme +
    theme(panel.grid.major.x = element_blank(),
          axis.text.x = if (long) element_text(angle = 30, hjust = 1) else element_text())
  bar <- finish(bar, ed, "", if (show == "pct") L$p_percent else L$p_count, yr = c(0, max(cd$val)), dec = L$dec)
  if (k <= max_pie) {
    cd$mid <- cumsum(cd$n) - cd$n / 2
    pie <- ggplot(cd, aes(x = 1, y = n, fill = cat)) +
      geom_col(width = 1, colour = "white", linewidth = 0.8, position = position_stack(reverse = TRUE)) +
      geom_text(data = cd[cd$pct >= 5, ], aes(x = 1.15, y = mid, label = paste0(fmt_fixed(pct, 0, L$dec), "%")),
                size = 3.6, colour = "#191919") +
      coord_polar(theta = "y", direction = 1) +
      scale_y_continuous(limits = c(0, N)) +
      man_fill(setNames(col_series[seq_len(k)], levels(cd$cat)), breaks = levels(cd$cat)) +
      labs(title = L$p_pie, subtitle = paste0(var, "\n", sprintf(L$p_n, N))) +
      theme_void(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 14),
            plot.subtitle = element_text(colour = "#555555", size = 11),
            legend.title = element_blank(), legend.position = "right",
            plot.margin = margin(8, 12, 8, 8))
  } else {
    pie <- NULL
  }
  composite(function() {
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 2, widths = grid::unit(c(1.15, 1), "null"))))
    grid::pushViewport(grid::viewport(layout.pos.col = 1)); print(bar, newpage = FALSE); grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.col = 2))
    if (is.null(pie)) {
      grid::grid.text(sprintf(L$p_pie_many, max_pie), gp = grid::gpar(fontsize = 12, col = "#555555"))
    } else print(pie, newpage = FALSE)
    grid::popViewport(); grid::popViewport()
  })
}

plot_pareto <- function(f, var, L, ed) {
  cd <- cat_counts(f)
  cd <- cd[cd$n > 0, ]
  N <- sum(cd$n)
  validate(need(N > 0, L$msg_too_few))
  validate(need(nrow(cd) <= max_categories, sprintf(L$msg_too_many, max_categories)))
  cd <- cd[order(-cd$n), ]
  cd$cat <- factor(as.character(cd$cat), levels = as.character(cd$cat))
  cd$pct <- 100 * cd$n / N; cd$cum <- cumsum(cd$pct); cd$pos <- seq_len(nrow(cd))
  long <- max(nchar(levels(cd$cat))) > 10 || nrow(cd) > 6
  g <- ggplot(cd, aes(pos)) +
    geom_hline(yintercept = 80, colour = col_ref, linetype = "dashed", linewidth = 0.5) +
    geom_col(aes(y = pct, fill = L$p_per_cat), width = 0.7) +
    geom_line(aes(y = cum, colour = L$p_cum), linewidth = 0.9) +
    geom_point(aes(y = cum, colour = L$p_cum), size = 2.8) +
    annotate("text", x = 0.45, y = 80, label = "80%", vjust = -0.5, hjust = 0, size = 3.4, colour = col_ref) +
    man_fill(setNames(col_main, L$p_per_cat)) +
    man_colour(setNames(col_mean, L$p_cum)) +
    scale_x_continuous(breaks = cd$pos, labels = levels(cd$cat), expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = pct_axis(L$dec), breaks = seq(0, 100, 20)) +
    labs(title = paste0(L$p_pareto, ": ", var), subtitle = sprintf(L$p_n, N)) + base_theme +
    theme(panel.grid.major.x = element_blank(),
          axis.text.x = if (long) element_text(angle = 30, hjust = 1) else element_text())
  finish(g, ed, "", L$p_percent, yr = c(0, 100), dec = L$dec, ydef = c(0, 103))
}

likert_colours <- function(k) {
  m <- k %/% 2
  if (m < 1 || m > 4) {
    return(grDevices::colorRampPalette(c("#b3292b", likert_mid, "#0f4a96"))(k))
  }
  c(likert_red[[m]], if (k %% 2 == 1) likert_mid, likert_blue[[m]])
}

plot_likert <- function(dd, items, L, ed) {
  lv <- levels(dd$cats[[items[1]]])
  k <- length(lv)
  cols <- likert_colours(k)
  m <- k %/% 2; neutral <- k %% 2 == 1
  rows <- lapply(items, function(it) {
    f <- dd$cats[[it]]
    n <- sum(!is.na(f))
    p <- as.vector(table(f)) / max(n, 1)
    start <- -(sum(p[seq_len(m)]) + if (neutral) p[m + 1] / 2 else 0)
    xmin <- start + c(0, cumsum(p)[-k])
    data.frame(item = it, cat = factor(lv, levels = lv), p = p, xmin = xmin, xmax = xmin + p,
               agree = sum(p[(k - m + 1):k]), n = n)
  })
  ld <- do.call(rbind, rows)
  ord <- unique(ld$item[order(ld$agree)])
  ld$y <- match(ld$item, ord)
  nvals <- tapply(ld$n, ld$item, max)
  lab_items <- vapply(ord, function(s) paste0(paste(strwrap(s, 28), collapse = "\n"),
                                              "\n(", sprintf(L$p_n, nvals[[s]]), ")"), character(1))
  ld$txt <- ifelse(ld$p >= 0.07, paste0(round(100 * ld$p), "%"), "")
  ld$tcol <- ifelse(cols[as.integer(ld$cat)] %in% likert_dark, "white", "#191919")
  ext <- max(abs(c(ld$xmin, ld$xmax)))
  ext <- min(1, ceiling(ext * 10) / 10)
  g <- ggplot(ld) +
    geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.5) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.32, ymax = y + 0.32, fill = cat),
              colour = "white", linewidth = 0.6) +
    geom_text(aes(x = (xmin + xmax) / 2, y = y, label = txt, colour = tcol), size = 3.3) +
    scale_colour_identity() +
    man_fill(setNames(cols, lv), breaks = lv, drop = FALSE) +
    scale_y_continuous(breaks = seq_along(ord), labels = lab_items, expand = expansion(add = 0.5)) +
    scale_x_continuous(breaks = seq(-1, 1, 0.25), labels = function(b) paste0(abs(round(100 * b)), "%")) +
    coord_cartesian(xlim = c(-ext, ext)) +
    labs(title = L$p_likert, subtitle = NULL,
         x = if (nzchar(ed$xt)) ed$xt else L$p_likert_x, y = if (nzchar(ed$yt)) ed$yt else NULL) +
    guides(fill = guide_legend(nrow = 1, reverse = FALSE)) +
    base_theme + theme(panel.grid.major.y = element_blank(), legend.position = "bottom",
                       legend.justification = "center")
  g
}

plot_heatmap <- function(rf, cf, rv, cv, cells, L, ed) {
  keep <- !is.na(rf) & !is.na(cf)
  validate(need(sum(keep) > 0, L$msg_too_few))
  tb <- table(rf[keep], cf[keep])
  validate(need(nrow(tb) <= max_categories && ncol(tb) <= max_categories, sprintf(L$msg_too_many, max_categories)))
  hd <- as.data.frame(tb, stringsAsFactors = FALSE)
  names(hd) <- c("r", "c", "n")
  hd$r <- factor(hd$r, levels = rev(rownames(tb))); hd$c <- factor(hd$c, levels = colnames(tb))
  rs <- rowSums(tb); cs <- colSums(tb)
  hd$val <- switch(cells,
                   count = hd$n,
                   row = 100 * hd$n / rs[as.character(hd$r)],
                   col = 100 * hd$n / cs[as.character(hd$c)])
  hd$val[is.nan(hd$val)] <- 0
  hd$lab <- if (cells == "count") as.character(hd$n) else paste0(fmt_fixed(hd$val, 1, L$dec), "%")
  mx <- max(hd$val)
  hd$tcol <- ifelse(hd$val > 0.6 * mx, "white", "#191919")
  g <- ggplot(hd, aes(c, r)) +
    geom_tile(aes(fill = val), colour = "white", linewidth = 1.5) +
    geom_text(aes(label = lab, colour = tcol), size = 4) +
    scale_colour_identity() +
    scale_fill_gradientn(colours = seq_ramp, limits = c(0, mx),
                        labels = if (cells == "count") axis_labels(L$dec) else pct_axis(L$dec),
                        name = L$cells_ch[[cells]]) +
    labs(title = paste0(L$p_heat, ": ", rv, " x ", cv), subtitle = sprintf(L$p_n, sum(tb)),
         x = if (nzchar(ed$xt)) ed$xt else cv, y = if (nzchar(ed$yt)) ed$yt else rv) +
    base_theme + theme(panel.grid = element_blank(), legend.position = "right",
                       legend.title = element_text(size = 10, colour = "#555555"),
                       legend.justification = "center")
  g
}

# Text colour that can be read on a fill colour: dark on light fills, white on dark fills
text_on <- function(hex) {
  m <- grDevices::col2rgb(hex) / 255
  ifelse(0.2126 * m[1, ] + 0.7152 * m[2, ] + 0.0722 * m[3, ] > 0.5, "#191919", "white")
}

# 100% stacked bars: one bar per group, segments = the outcome (row percentages)
plot_stacked <- function(rf, cf, rv, cv, ordinal, L, ed) {
  keep <- !is.na(rf) & !is.na(cf)
  validate(need(sum(keep) > 0, L$msg_too_few))
  tb <- table(rf[keep], cf[keep])
  tb <- tb[rowSums(tb) > 0, colSums(tb) > 0, drop = FALSE]
  k <- ncol(tb)
  validate(need(nrow(tb) <= max_categories, sprintf(L$msg_too_many, max_categories)))
  max_seg <- if (ordinal) 11 else length(col_series)
  validate(need(k <= max_seg, sprintf(L$msg_too_many_seg, max_seg)))
  # ordinal outcome: diverging colours as in the Likert chart; nominal: categorical colours
  cols <- setNames(if (ordinal) likert_colours(k) else col_series[seq_len(k)], colnames(tb))
  hd <- as.data.frame(tb, stringsAsFactors = FALSE)
  names(hd) <- c("r", "c", "n")
  rs <- rowSums(tb)
  hd$pct <- 100 * hd$n / rs[hd$r]
  hd$rpos <- match(hd$r, rownames(tb))
  hd$c <- factor(hd$c, levels = colnames(tb))
  hd <- hd[order(hd$rpos, hd$c), ]
  hd$xmax <- stats::ave(hd$pct, hd$rpos, FUN = cumsum)
  hd$xmin <- hd$xmax - hd$pct
  hd$y <- nrow(tb) - hd$rpos + 1                      # first group on top
  hd$txt <- ifelse(hd$pct >= 6, paste0(fmt_fixed(hd$pct, 0, L$dec), "%"), "")
  hd$tcol <- text_on(cols[as.character(hd$c)])
  rlab <- paste0(vapply(rownames(tb), function(s) paste(strwrap(s, 26), collapse = "\n"), character(1)),
                 " (", sprintf(L$p_n, as.integer(rs)), ")")
  ggplot(hd) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.35, ymax = y + 0.35, fill = c),
              colour = "white", linewidth = 0.6) +
    geom_text(aes(x = (xmin + xmax) / 2, y = y, label = txt, colour = tcol), size = 3.3) +
    scale_colour_identity() +
    man_fill(cols) +
    scale_y_continuous(breaks = seq_len(nrow(tb)), labels = rev(rlab), expand = expansion(add = 0.5)) +
    scale_x_continuous(breaks = seq(0, 100, 25), labels = function(b) paste0(b, "%"),
                       expand = expansion(mult = c(0, 0.01))) +
    coord_cartesian(xlim = c(0, 100)) +
    labs(title = paste0(L$p_stacked, ": ", cv), subtitle = paste0(rv, "\n", sprintf(L$p_n, sum(tb))),
         x = if (nzchar(ed$xt)) ed$xt else L$p_stacked_x, y = if (nzchar(ed$yt)) ed$yt else NULL) +
    guides(fill = guide_legend(nrow = if (k > 5) 2 else 1)) +
    base_theme + theme(panel.grid.major.y = element_blank(), legend.position = "bottom",
                       legend.justification = "center")
}

# Cramer's V of a cross table (empty rows and columns left out), with the chi-square it is based on
cramers_v <- function(tb) {
  tb <- tb[rowSums(tb) > 0, colSums(tb) > 0, drop = FALSE]
  if (nrow(tb) < 2 || ncol(tb) < 2) return(NULL)
  n <- sum(tb)
  e <- outer(rowSums(tb), colSums(tb)) / n
  chi2 <- sum((tb - e)^2 / e)
  k <- min(dim(tb))
  list(v = sqrt(chi2 / (n * (k - 1))), chi2 = chi2, n = n, k = k)
}

# Rule of thumb for V (Cohen): thresholds for small, moderate and large by k - 1
cv_class <- function(v, k) {
  th <- list(c(0.10, 0.30, 0.50), c(0.07, 0.21, 0.35), c(0.06, 0.17, 0.29), c(0.05, 0.15, 0.25),
             c(0.04, 0.13, 0.22))[[min(k - 1, 5)]]
  1 + sum(v >= th)
}

# Dots of one variable with mean, median and the middle 50%
plot_centre <- function(pd, method, L) {
  lev <- levels(pd$group)
  st <- do.call(rbind, lapply(lev, function(g) {
    v <- pd$value[pd$group == g]
    s <- sort(v)
    data.frame(group = factor(g, levels = lev), mean = mean(v), median = stats::median(v),
               q1 = quant(s, 0.25, method), q3 = quant(s, 0.75, method))
  }))
  ln <- rbind(data.frame(group = st$group, x = st$mean, stat = L$p_mean),
              data.frame(group = st$group, x = st$median, stat = L$p_median))
  ln$stat <- factor(ln$stat, levels = c(L$p_mean, L$p_median))
  pd$yj <- soft_jitter(pd$row)
  ggplot(pd, aes(value, yj)) +
    geom_rect(data = st, aes(xmin = q1, xmax = q3, ymin = -Inf, ymax = Inf, fill = L$p_iqr),
              inherit.aes = FALSE) +
    geom_point(shape = 21, fill = col_main, colour = "white", stroke = 0.3,
               size = if (nrow(pd) > 500) 1.5 else 2.4, alpha = 0.7) +
    geom_vline(data = ln, aes(xintercept = x, colour = stat, linetype = stat), linewidth = 1.1) +
    man_fill(setNames(col_band, L$p_iqr)) +
    man_colour(setNames(c(col_mean, col_median), c(L$p_mean, L$p_median))) +
    man_linetype(setNames(c("solid", "22"), c(L$p_mean, L$p_median))) +
    scale_x_continuous(labels = axis_labels(L$dec)) +
    scale_y_continuous(limits = c(-1.3, 1.3)) +
    facet_wrap(~group, ncol = 1) +
    labs(x = NULL, y = NULL) + base_theme +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
          legend.key.width = grid::unit(1.6, "lines"))
}

# ---- UI ----------------------------------------------------------------------

L0 <- texts[[default_lang]]   # texts when the app opens; replaced on a change of language

# A text in the chosen language (as in regression-app-design.R and sampling-regression-app-design.R).
# It starts with the text in the opening language, so that it is visible at once (also the tab
# names in the navigation bar, which Shiny would otherwise only fill in after the first action);
# the server replaces it when the language changes. `id` is needed when the same text appears in
# two places. The server uses renderUI, so that letters like e-acute show well in every locale.
html_out <- function(id, content) tags$span(id = id, class = "shiny-html-output", content)
tx <- function(key, id = paste0("t_", key)) html_out(id, L0[[key]])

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

title_js <- "
  Shiny.addCustomMessageHandler('set-title', function (txt) { document.title = txt; });
"

one_var_types <- c("distribution", "dot", "qq", "box", "rain", "interval", "line")
js_in <- function(values) sprintf("[%s].indexOf(input.plot_type) >= 0",
                                  paste0("'", values, "'", collapse = ","))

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
      .sidebar .shiny-input-container { margin-bottom: 0.5rem; }
      .sidebar label, .opt-card label { font-size: 0.92rem; }
      .opt-card .shiny-input-container { margin-bottom: 0.55rem; }
      .opt-card .form-check { margin-bottom: 0.1rem; }
      .opt-card .control-label { font-weight: 600; }
      .card-header { font-weight: 700; }
      .data-status { font-size: 0.9rem; font-weight: 600; color: #2c3e50; margin-top: 0.3rem; }
      .stat-table { font-size: 0.92rem; width: auto; min-width: 50%; }
      .stat-table th { font-weight: 700; border-bottom: 2px solid #2c3e50 !important; white-space: nowrap; }
      .stat-table td:first-child { white-space: nowrap; padding-right: 1.5rem; }
      .stat-table td { padding-left: 0.8rem; }
      .table-wrap { overflow-x: auto; }
      .table-notes { font-size: 0.85rem; color: #555; margin-top: 0.4rem; }
      .table-notes p { margin-bottom: 0.25rem; }
      .var-table td { vertical-align: middle; font-size: 0.92rem; }
      .var-table .shiny-input-container { margin-bottom: 0; }
      .var-table .first-vals { color: #555; font-size: 0.85rem; }
      .freq-head { font-weight: 700; margin: 0.6rem 0 0.2rem 0; }
      .explain .ex-text { margin-bottom: 0.35rem; }
      .explain .ex-formula { font-family: 'SFMono-Regular', Menlo, Consolas, monospace; font-size: 0.92rem;
        background: #f4f6f8; border-left: 3px solid #257de0; padding: 0.3rem 0.6rem; margin: 0.35rem 0; }
      .explain .ex-values { white-space: pre-wrap; font-family: 'SFMono-Regular', Menlo, Consolas, monospace; font-size: 0.85rem;
        color: #444; margin-bottom: 0.6rem; word-wrap: break-word; }
      .download-btn { margin-top: 0.4rem; }
      /* language choice in the navigation bar (as in regression-app-design.R): a small
         segmented switch, white on the bar, the chosen language filled white. Readable on a
         dark and on a teal navigation bar (the colour of the bar differs between bslib versions). */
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
      .edit-accordion .accordion-button { font-weight: 600; padding: 0.45rem 0.8rem; font-size: 0.95rem; }
      .table-warn { font-size: 0.88rem; color: #8a4b00; background: #fff4e5; border-left: 3px solid #f2a600;
        padding: 0.35rem 0.6rem; margin-top: 0.5rem; }
      .table-warn p { margin-bottom: 0.25rem; }
      .seq-table, .dev-table { font-family: 'SFMono-Regular', Menlo, Consolas, monospace; font-size: 0.85rem;
        border-collapse: collapse; margin: 0.3rem 0 0.5rem 0; }
      .seq-table td, .seq-table th { padding: 0.15rem 0.45rem; text-align: center; border: 1px solid #e3e6ea; }
      .seq-table th { font-family: inherit; color: #555; font-weight: 600; text-align: left; background: #f4f6f8; }
      .seq-table tr.pos td { color: #777; font-size: 0.78rem; }
      .seq-row { display: flex; flex-wrap: wrap; gap: 0.2rem 1.2rem; }
      .seq-wrap { display: inline-block; }
      .seq-caption { font-size: 0.8rem; font-weight: 700; color: #2c3e50; margin-top: 0.2rem; }
      .seq-table td.hl { background: #cce3fd; font-weight: 700; color: #0e3d7e; }
      .dev-table th, .dev-table td { padding: 0.15rem 0.7rem; text-align: right; border-bottom: 1px solid #e3e6ea; }
      .dev-table th { border-bottom: 2px solid #2c3e50; }
      .dev-table tr.sum td { font-weight: 700; border-top: 2px solid #2c3e50; }
      .dev-table tr.hl-row td { background: #cce3fd; font-weight: 700; }
      .ct-table td, .ct-table th { white-space: nowrap; }
      .ct-table td.ct-total, .ct-table tr.ct-total-row td { font-weight: 600; background: #f4f6f8; }
      .ct-table tr.ct-total-row td { border-top: 2px solid #2c3e50; }
      .table-notes .ct-calc { font-family: 'SFMono-Regular', Menlo, Consolas, monospace; font-size: 0.82rem; }
      .example-info { font-size: 0.88rem; color: #444; margin-bottom: 0.4rem; }
      .example-info p { margin-bottom: 0.3rem; }
    "))
  ),

  sidebar = sidebar(
    width = 300,
    h5(tx("h_data")),
    radioButtons("source", L0$source,
                 choiceNames = c(L0$src_upload, L0$src_type, L0$src_example),
                 choiceValues = c("upload", "type", "example"), selected = "upload"),
    conditionalPanel(
      "input.source == 'upload'",
      fileInput("file", label = tx("file"), accept = c(".csv", ".txt", ".tsv"),
                buttonLabel = tx("browse"), placeholder = "..."),
      uiOutput("note_upload")
    ),
    conditionalPanel(
      "input.source == 'example'",
      selectInput("example", tx("example"), choices = setNames(example_ids, L0$ex_title[example_ids]),
                  selected = "course"),
      uiOutput("example_info")
    ),
    conditionalPanel(
      "input.source == 'type'",
      textInput("type_name", L0$type_name, value = "x"),
      textAreaInput("typed", L0$type_values, rows = 5,
                    value = "1 1 2 2 3 3 4 4 4 4 5 5 5 6 7 8 8 9 10 10 10"),
      div(class = "param-note", tx("note_type"))
    ),
    textInput("missing_code", L0$missing_code, value = ""),
    div(class = "param-note", tx("note_missing")),
    uiOutput("data_status"),
    hr(),
    h5(tx("h_settings")),
    numericInput("decimals", L0$decimals, value = 3, min = 0, max = 6, step = 1),
    input_switch("show_est", L0$show_est, value = FALSE),
    div(class = "param-note", tx("note_est"))
  ),

  nav_panel(
    title = tx("tab_start"),
    value = "start",
    card(uiOutput("start_page"))
  ),

  nav_panel(
    title = tx("tab_data"),
    value = "data",
    layout_columns(
      col_widths = c(8, 4),
      card(card_header(tx("card_vars")), uiOutput("var_table"), uiOutput("dummy_table")),
      card(card_header(tx("card_order")), uiOutput("order_ui"))
    ),
    card(card_header(html_out("t_card_preview", L0$tab_data)), uiOutput("preview"))
  ),

  nav_panel(
    title = tx("tab_vis"),
    value = "vis",
    layout_columns(
      col_widths = c(3, 9),
      card(
        class = "opt-card",
        card_header(html_out("t_opts_vis", L0$card_options)),
        uiOutput("vis_opts"),
        accordion(
          class = "edit-accordion", open = FALSE,
          accordion_panel(
            title = tx("edit_head"), value = "edit",
            textInput("ed_xt", L0$ed_xt, value = ""),
            textInput("ed_yt", L0$ed_yt, value = ""),
            layout_columns(col_widths = c(6, 6), gap = "0.4rem",
                           textInput("ed_xmin", L0$ed_xmin, value = ""),
                           textInput("ed_xmax", L0$ed_xmax, value = "")),
            layout_columns(col_widths = c(6, 6), gap = "0.4rem",
                           textInput("ed_ymin", L0$ed_ymin, value = ""),
                           textInput("ed_ymax", L0$ed_ymax, value = "")),
            actionButton("ed_reset", L0$ed_reset, class = "btn-outline-secondary btn-sm"),
            div(class = "param-note", style = "margin-top: 0.4rem;", tx("note_edit"))
          )
        )
      ),
      card(
        card_header(html_out("t_vis_head", L0$pt[["distribution"]])),
        plotOutput("vis_plot", height = "auto"),
        conditionalPanel(
          "input.plot_type == 'scatter'",
          uiOutput("sc_stats"),
          accordion(
            id = "sc_explain_acc", open = FALSE,
            accordion_panel(title = tx("sc_explain"), value = "sc_explain",
                            uiOutput("sc_explain_opts"), div(class = "explain", uiOutput("sc_explain_text")))
          )
        ),
        conditionalPanel(js_in(c("heatmap", "stacked")), uiOutput("ct_stats")),
        # histogram: only once the normal curve is switched on (look first, then compare);
        # Q-Q plot: always, because that graph itself compares with a normal distribution
        conditionalPanel("input.plot_type == 'qq' || (input.plot_type == 'distribution' && input.show_norm)",
          uiOutput("norm_table"),
          div(style = "margin: 0.8rem 0;",
              accordion(
                id = "norm_acc", open = FALSE,
                accordion_panel(title = tx("norm_explain"), value = "norm_explain",
                                div(class = "explain", uiOutput("norm_explain_text")))
              ))
        ),
        uiOutput("vis_notes"),
        uiOutput("download_png_ui")
      )
    )
  ),

  nav_panel(
    title = tx("tab_desc"),
    value = "desc",
    layout_columns(
      col_widths = c(3, 9),
      card(class = "opt-card", card_header(html_out("t_opts_desc", L0$card_options)), uiOutput("desc_opts")),
      div(
        card(card_header(tx("card_table")),
             uiOutput("desc_table"),
             div(uiOutput("download_table_ui"))),
        card(card_header(html_out("t_card_centre", sprintf(L0$card_centre, ""))),
             plotOutput("centre_plot", height = "auto"),
             div(class = "param-note", tx("note_centre"))),
        accordion(
          id = "explain_acc", open = FALSE,
          accordion_panel(title = tx("card_explain"), value = "explain",
                          uiOutput("explain_opts"), div(class = "explain", uiOutput("explain_text")))
        ),
        br(),
        card(card_header(tx("card_freq")), uiOutput("freq_tables"))
      )
    )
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

  static_texts <- c("title", "tab_start", "tab_data", "tab_desc", "tab_vis", "h_data", "file", "browse",
                    "note_type", "note_missing", "h_settings", "note_est", "example", "card_vars",
                    "card_order", "card_table", "card_freq", "card_explain", "note_centre", "edit_head",
                    "note_edit", "sc_explain", "norm_explain")
  lapply(static_texts, function(k) {
    output[[paste0("t_", k)]] <- renderUI(L()[[k]])
  })
  output$start_page <- renderUI(start_page(L()))
  observeEvent(input$go_tab, nav_select("nav", input$go_tab))
  output$t_opts_desc <- renderUI(L()$card_options)
  output$t_opts_vis <- renderUI(L()$card_options)
  output$note_upload <- renderUI({
    div(class = "param-note", lapply(L()$note_upload, p))
  })

  observeEvent(L(), {
    l <- L()
    session$sendCustomMessage("set-title", l$window_title)
    updateRadioButtons(session, "source", label = l$source,
                       choiceNames = c(l$src_upload, l$src_type, l$src_example),
                       choiceValues = c("upload", "type", "example"), selected = input$source)
    updateTextInput(session, "missing_code", label = l$missing_code)
    updateSelectInput(session, "example",
                      choices = setNames(example_ids, l$ex_title[example_ids]), selected = input$example)
    updateTextInput(session, "type_name", label = l$type_name)
    updateTextAreaInput(session, "typed", label = l$type_values)
    updateNumericInput(session, "decimals", label = l$decimals)
    update_switch("show_est", label = l$show_est, session = session)
    for (k in c("ed_xt", "ed_yt", "ed_xmin", "ed_xmax", "ed_ymin", "ed_ymax"))
      updateTextInput(session, k, label = l[[k]])
    updateActionButton(session, "ed_reset", label = l$ed_reset)
  }, ignoreInit = TRUE)

  dec_n <- reactive({
    d <- input$decimals
    if (is.null(d) || is.na(d)) 3 else max(0, min(6, round(d)))
  })
  qmethod <- reactive("type7")   # quartiles: interpolation (as in most statistics software)
  show_est <- reactive(isTRUE(input$show_est))

  # ---- Data ----

  upload <- reactiveVal(NULL)
  observe({
    f <- input$file
    req(f)
    upload(read_data_file(f$datapath))
  })
  typed <- debounce(reactive(input$typed), 500)
  missing_codes <- debounce(reactive(parse_codes(input$missing_code)), 700)

  example_id <- reactive({
    e <- input$example
    if (is.null(e) || !e %in% example_ids) "course" else e
  })

  # The data as read (before codes for missing values are applied)
  raw <- reactive({
    src <- input$source %||% "upload"
    if (src == "example") {
      e <- make_example(example_id(), L())
      return(c(list(ok = TRUE), e))
    }
    if (src == "type") {
      p <- parse_typed(typed())
      if (length(p$bad) > 0) return(list(ok = FALSE, code = "err_type", detail = paste(utils::head(p$bad, 5), collapse = "  ")))
      if (length(p$values) < 2) return(list(ok = FALSE, code = "err_type_few"))
      nm <- trimws(input$type_name %||% "x"); if (!nzchar(nm)) nm <- "x"
      d <- data.frame(p$values); names(d) <- nm
      return(list(ok = TRUE, data = d, levels = setNames("scale", nm)))
    }
    u <- upload()
    if (is.null(u)) list(ok = FALSE, code = "msg_no_data") else u
  })

  data_msg <- function(r, l) {
    if (isTRUE(r$ok)) return(NULL)
    if (identical(r$code, "err_type")) sprintf(l$err_type, r$detail) else l[[r$code]]
  }

  # New data: the choices of the user (levels, orders, labels, codes) start again.
  # The same example in another language is not new data: then the choices are translated
  # (names of variables and categories), so that they are kept. This runs before the outputs
  # are drawn (priority), so that they use the translated choices.
  ver <- reactiveVal(0)
  prev_raw <- reactiveVal(NULL)
  observeEvent(raw(), {
    r <- raw()
    old <- isolate(prev_raw())
    key <- if (identical(isolate(input$source), "example")) isolate(example_id()) else NA
    prev_raw(c(r, list(key = key)))
    same_example <- isTRUE(r$ok) && !is.null(old) && isTRUE(old$ok) && !is.na(key) &&
      identical(old$key, key) && ncol(old$data) == ncol(r$data)
    if (same_example) translate_choices(old, r) else ver(isolate(ver()) + 1)
  }, priority = 100)

  translate_choices <- function(old, new) {
    nmap <- setNames(names(new$data), names(old$data))          # variable names, by position
    vmaps <- list()                                             # categories, per variable
    for (k in names(old$orders)) {
      nk <- nmap[[k]]; o <- old$orders[[k]]; nn <- new$orders[[nk]]
      if (!is.null(nn) && length(nn) == length(o)) vmaps[[nk]] <- setNames(nn, o)
    }
    tr <- function(v, map) {
      if (!is.character(v)) return(v)
      hit <- v %in% names(map)
      v[hit] <- unname(map[v[hit]])
      v
    }
    allmap <- c(nmap, unlist(unname(vmaps)))
    # dummies: the source variable and the category with code 1 (before the labels are translated)
    labs_now <- isolate(labels_rv())
    dummies(lapply(isolate(dummies()), function(s) {
      nk <- if (s$src %in% names(nmap)) nmap[[s$src]] else s$src
      ct <- s$cat
      if (!is.null(vmaps[[nk]]) && ct %in% names(vmaps[[nk]])) {
        ct <- vmaps[[nk]][[ct]]
      } else if (!is.null(old$labels[[s$src]]) && identical(labs_now[[s$src]], old$labels[[s$src]]) &&
                 !is.null(new$labels[[nk]])) {
        m <- match(ct, old$labels[[s$src]])
        if (!is.na(m) && names(old$labels[[s$src]])[m] %in% names(new$labels[[nk]]))
          ct <- new$labels[[nk]][[names(old$labels[[s$src]])[m]]]
      }
      list(src = nk, cat = ct)
    }))
    for (id in mem_ids) {
      v <- isolate(mem[[id]])
      if (!is.null(v)) mem[[id]] <- tr(v, allmap)
    }
    o <- isolate(orders()); new_o <- list()
    for (k in names(o)) {
      nk <- if (k %in% names(nmap)) nmap[[k]] else k
      new_o[[nk]] <- if (!is.null(vmaps[[nk]])) tr(o[[k]], vmaps[[nk]]) else o[[k]]
    }
    orders(new_o)
    l <- isolate(labels_rv()); new_l <- list()
    for (k in names(l)) {
      nk <- if (k %in% names(nmap)) nmap[[k]] else k
      val <- l[[k]]
      # labels as they came with the example are translated; labels typed by the user are kept
      if (!is.null(old$labels[[k]]) && identical(val, old$labels[[k]]) && !is.null(new$labels[[nk]]))
        val <- new$labels[[nk]]
      new_l[[nk]] <- val
    }
    labels_rv(new_l)
    to_codes(tr(isolate(to_codes()), nmap))
  }

  # The data with the codes for missing values replaced by NA
  data0 <- reactive({
    r <- raw()
    req(isTRUE(r$ok))
    apply_missing(r$data, missing_codes())
  })

  detected <- reactive({
    r <- raw(); d <- data0()
    lv <- vapply(d, detect_level, character(1))
    if (!is.null(r$levels)) lv[names(r$levels)] <- r$levels
    lv
  })

  cur_levels <- reactive({
    d <- data0()
    lv <- detected(); v <- ver()
    for (i in seq_along(lv)) {
      x <- input[[paste0("lvl_", v, "_", i)]]
      if (!is.null(x) && x %in% names(L0$lev)) lv[i] <- x
    }
    # text cannot be on a scale level
    txt <- !vapply(d, is.numeric, logical(1))
    lv[txt & lv == "scale"] <- "nominal"
    lv
  })

  orders <- reactiveVal(list())      # order of text categories, per variable
  labels_rv <- reactiveVal(list())   # labels of numeric codes, per variable (names = codes)
  to_codes <- reactiveVal(character(0))   # text variables treated as codes 1 to k
  dummies <- reactiveVal(list())          # dummies: list(src = variable, cat = category with code 1)
  observeEvent(ver(), {
    r <- isolate(raw())
    ok <- isTRUE(r$ok)
    orders(if (ok && !is.null(r$orders)) r$orders else list())
    labels_rv(if (ok && !is.null(r$labels)) r$labels else list())
    to_codes(character(0))
    dummies(list())
  }, priority = 95)

  # The data for the analyses: categories as factors (with labels), text treated as codes made numeric
  dat <- reactive({
    r <- raw()
    validate(need(isTRUE(r$ok), data_msg(r, L())))
    d <- data0(); lv <- cur_levels(); ord <- orders(); labs <- labels_rv(); tc <- to_codes()
    cats <- list(); codes <- list(); vlab <- list(); converted <- character(0)
    for (nm in names(d)) {
      if (!lv[[nm]] %in% c("nominal", "ordinal")) next
      x <- d[[nm]]
      if (!is.numeric(x)) {
        nat <- natural_levels(x)
        o <- ord[[nm]]
        if (is.null(o) || !setequal(o, nat)) o <- nat
        if (!nm %in% tc) {
          cats[[nm]] <- factor(as.character(x), levels = o)
          next
        }
        # text treated as codes 1 to k, in the order of the categories
        x <- match(as.character(x), o)
        d[[nm]] <- x
        converted <- c(converted, nm)
        lab <- if (is.null(labs[[nm]])) setNames(o, seq_along(o)) else labs[[nm]]
        cd <- seq_along(o)
      } else {
        lab <- labs[[nm]]
        cd <- sort(unique(c(x[!is.na(x)], suppressWarnings(as.numeric(names(lab))))))
        cd <- cd[!is.na(cd)]
      }
      disp <- as.character(cd)
      if (length(lab)) {
        m <- match(as.character(cd), names(lab))
        disp[!is.na(m)] <- lab[m[!is.na(m)]]
      }
      cats[[nm]] <- factor(match(x, cd), levels = seq_along(cd), labels = make.unique(disp))
      codes[[nm]] <- cd
      if (length(lab)) vlab[[nm]] <- lab
    }
    # dummies (0/1): 1 for one category, 0 for all other categories; missing stays missing
    dn <- character(0)
    for (s in dummies()) {
      f <- cats[[s$src]]
      if (is.null(f) || !s$cat %in% levels(f)) next
      nm1 <- sprintf(L()$dummy_name, s$src, s$cat)
      if (nm1 %in% names(d)) next
      x <- ifelse(is.na(f), NA_integer_, as.integer(as.character(f) == s$cat))
      lab0 <- if (nlevels(f) == 2) setdiff(levels(f), s$cat) else L()$dummy_rest
      d[[nm1]] <- x
      lv[[nm1]] <- "dummy"
      cats[[nm1]] <- factor(x, levels = c(0, 1), labels = make.unique(c(lab0, s$cat)))
      codes[[nm1]] <- c(0, 1)
      vlab[[nm1]] <- c("0" = lab0, "1" = s$cat)
      dn <- c(dn, nm1)
    }
    list(data = d, levels = lv, cats = cats, codes = codes, labels = vlab, converted = converted,
         dummies = dn)
  })

  last_dummies <- reactiveVal(character(0))
  observe({
    dn <- tryCatch(dat()$dummies, error = function(e) NULL)
    if (is.null(dn)) return()
    old <- isolate(last_dummies())
    last_dummies(dn)
    if (length(old) == length(dn) && length(dn) > 0 && !identical(old, dn)) {
      map <- setNames(dn, old)
      for (id in mem_ids) {
        v <- isolate(mem[[id]])
        if (is.character(v) && any(v %in% names(map))) {
          hit <- v %in% names(map); v[hit] <- unname(map[v[hit]]); mem[[id]] <- v
        }
      }
    }
  }, priority = 90)

  num_vars <- function(dd) names(dd$data)[dd$levels %in% c("scale", "ordinal", "dummy") &
                                            vapply(dd$data, is.numeric, logical(1))]
  cat_vars <- function(dd) names(dd$cats)
  group_vars <- function(dd) {
    if (length(dd$cats) == 0) return(character(0))
    names(dd$cats)[vapply(dd$cats, nlevels, integer(1)) <= max_groups]
  }
  id_vars <- function(dd) names(dd$data)[dd$levels == "identifier"]

  suspects <- reactive({
    r <- raw()
    if (!isTRUE(r$ok)) return(NULL)
    suspect_values(data0())
  })
  # Text variables that are dates (for the line chart)
  date_vars <- reactive({
    r <- raw()
    if (!isTRUE(r$ok)) return(character(0))
    d <- data0()
    names(d)[vapply(d, function(x) !is.numeric(x) && !is.null(parse_dates(x)), logical(1))]
  })

  suspect_msgs <- function(sv, l, vars = NULL) {
    if (is.null(sv)) return(character(0))
    if (!is.null(vars)) sv <- sv[sv$var %in% vars, , drop = FALSE]
    if (nrow(sv) == 0) return(character(0))
    sprintf(l$warn_suspect, sv$var, fmt_short(sv$value, l$dec), sv$n)
  }

  output$data_status <- renderUI({
    r <- raw()
    if (!isTRUE(r$ok)) {
      if (identical(r$code, "msg_no_data")) return(NULL)
      return(div(class = "input-error", data_msg(r, L())))
    }
    div(class = "data-status", sprintf(L()$status, nrow(r$data), ncol(r$data)))
  })

  # ---- Example data: description and download ----

  output$example_info <- renderUI({
    l <- L(); id <- example_id()
    tagList(
      div(class = "example-info", p(l$ex_info[[id]]),
          p(tags$em(if (id == "anscombe") l$note_example_anscombe else l$note_example))),
      downloadButton("download_example", l$download_example, class = "btn-outline-primary btn-sm"),
      div(class = "param-note", style = "margin-top: 0.3rem;",
          paste(c(if (length(isolate(raw())$labels)) l$note_codes_ex, l$note_download_ex), collapse = " "))
    )
  })
  output$download_example <- downloadHandler(
    filename = function() sprintf(L()$file_example, L()$ex_slug[[example_id()]]),
    content = function(file) {
      d <- make_example(example_id(), L())$data
      if (L()$dec == ",") utils::write.csv2(d, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      else utils::write.csv(d, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    },
    contentType = "text/csv"
  )

  # ---- Variables and measurement levels ----

  output$var_table <- renderUI({
    l <- L(); r <- raw()
    validate(need(isTRUE(r$ok), data_msg(r, l)))
    d <- data0(); v <- ver(); lv <- isolate(cur_levels())
    rows <- lapply(seq_along(d), function(i) {
      x <- d[[i]]
      ch <- names(l$lev)
      if (!is.numeric(x)) ch <- setdiff(ch, "scale")
      first <- utils::head(x[!is.na(x)], 4)
      first <- if (is.numeric(first)) fmt_short(first, l$dec) else as.character(first)
      tags$tr(
        tags$td(tags$b(names(d)[i])),
        tags$td(selectInput(paste0("lvl_", v, "_", i), NULL, choices = setNames(ch, l$lev[ch]),
                            selected = lv[[i]], width = "230px")),
        tags$td(class = "text-end", length(unique(x[!is.na(x)]))),
        tags$td(class = "text-end", sum(is.na(x))),
        tags$td(class = "first-vals", paste(first, collapse = "; "))
      )
    })
    warn <- suspect_msgs(suspects(), l)
    tagList(
      if (length(warn)) div(class = "table-warn", lapply(warn, p)),
      div(class = "table-wrap",
          tags$table(class = "table table-sm var-table",
                     tags$thead(tags$tr(tags$th(l$col_var), tags$th(l$col_level),
                                        tags$th(class = "text-end", l$col_distinct),
                                        tags$th(class = "text-end", l$col_missing), tags$th(l$col_first))),
                     tags$tbody(rows))),
      div(class = "param-note", lapply(l$notes_levels, p))
    )
  })

  output$dummy_table <- renderUI({
    l <- L(); dd <- tryCatch(dat(), error = function(e) NULL)
    if (is.null(dd) || length(dd$dummies) == 0) return(NULL)
    rows <- lapply(dd$dummies, function(nm) {
      x <- dd$data[[nm]]
      tags$tr(tags$td(tags$b(nm)), tags$td(l$lev_dummy),
              tags$td(class = "text-end", length(unique(x[!is.na(x)]))),
              tags$td(class = "text-end", sum(is.na(x))),
              tags$td(class = "first-vals", paste(utils::head(x[!is.na(x)], 4), collapse = "; ")))
    })
    tagList(
      div(class = "freq-head", l$card_dummies),
      div(class = "table-wrap",
          tags$table(class = "table table-sm var-table",
                     tags$thead(tags$tr(tags$th(l$col_var), tags$th(l$col_level),
                                        tags$th(class = "text-end", l$col_distinct),
                                        tags$th(class = "text-end", l$col_missing), tags$th(l$col_first))),
                     tags$tbody(rows)))
    )
  })

  # ---- Categories: order, codes and labels ----

  order_msg <- reactiveVal("")
  output$order_ui <- renderUI({
    l <- L(); dd <- dat(); cv <- setdiff(cat_vars(dd), dd$dummies)
    if (length(cv) == 0) return(p(class = "param-note", l$order_none))
    sel <- keep_sel("order_var", cv, cv[1])
    tagList(
      selectInput("order_var", l$order_var, choices = cv, selected = sel),
      uiOutput("cat_editor"),
      uiOutput("order_msg_ui")
    )
  })
  output$cat_editor <- renderUI({
    l <- L(); dd <- dat(); v <- input$order_var
    req(v, v %in% names(dd$cats), !v %in% dd$dummies)
    is_text <- !is.numeric(data0()[[v]])
    conv <- v %in% dd$converted
    # dummy (0/1) for one category against the rest; default code 1: the second category
    clev <- levels(dd$cats[[v]])
    mine <- vapply(dummies(), function(s) identical(s$src, v) && s$cat %in% clev, logical(1))
    made <- dd$dummies[dd$dummies %in% vapply(dummies()[mine], function(s) sprintf(l$dummy_name, v, s$cat), character(1))]
    dummy_ui <- if (length(clev) >= 2) tagList(
      hr(),
      div(class = "form-head", tags$b(l$dummy_head)),
      selectInput("dummy_cat", l$dummy_cat, choices = clev, selected = clev[2]),
      div(actionButton("dummy_make", l$dummy_make, class = "btn-primary btn-sm"),
          if (length(made)) actionButton("dummy_remove", l$dummy_remove, class = "btn-outline-secondary btn-sm")),
      div(class = "param-note", style = "margin-top: 0.4rem;", l$dummy_note),
      if (length(made)) div(class = "param-note", sprintf(l$dummy_exists, paste(made, collapse = "; ")))
    )
    if (is_text && !conv) {
      lv <- levels(dd$cats[[v]])
      return(tagList(
        textAreaInput("order_text", l$order_text, value = paste(lv, collapse = "\n"),
                      rows = min(12, length(lv) + 1), width = "100%"),
        div(actionButton("order_apply", l$order_apply, class = "btn-primary btn-sm"),
            actionButton("order_reset", l$order_reset, class = "btn-outline-secondary btn-sm")),
        hr(),
        input_switch("codes_switch", sprintf(l$codes_switch, length(lv)), value = FALSE),
        div(class = "param-note", sprintf(l$note_codes, length(lv))),
        dummy_ui
      ))
    }
    cd <- dd$codes[[v]]; lab <- dd$labels[[v]]
    cur <- vapply(cd, function(cc) {
      k <- as.character(cc)
      paste0(fmt_short(cc, l$dec), " = ", if (length(lab) && k %in% names(lab)) lab[[k]] else "")
    }, character(1))
    tagList(
      textAreaInput("labels_text", l$labels_text, value = paste(cur, collapse = "\n"),
                    rows = min(12, length(cd) + 1), width = "100%"),
      div(actionButton("labels_apply", l$labels_apply, class = "btn-primary btn-sm"),
          actionButton("labels_reset", l$labels_reset, class = "btn-outline-secondary btn-sm")),
      div(class = "param-note", style = "margin-top: 0.4rem;", l$note_labels),
      if (conv) tagList(hr(),
                        input_switch("codes_switch", sprintf(l$codes_switch, length(cd)), value = TRUE),
                        div(class = "param-note", sprintf(l$note_codes, length(cd)))),
      dummy_ui
    )
  })
  output$order_msg_ui <- renderUI({
    if (nzchar(order_msg())) div(class = "input-error", order_msg())
  })
  observeEvent(input$order_var, order_msg(""), ignoreInit = TRUE)
  observeEvent(input$order_apply, {
    v <- input$order_var; d0 <- data0(); req(v %in% names(d0))
    new <- trimws(strsplit(input$order_text %||% "", "\n")[[1]]); new <- new[nzchar(new)]
    nat <- natural_levels(d0[[v]])
    if (length(new) == length(nat) && setequal(new, nat) && !anyDuplicated(new)) {
      o <- orders(); o[[v]] <- new; orders(o); order_msg("")
    } else order_msg(L()$err_order)
  })
  observeEvent(input$order_reset, {
    v <- input$order_var; d0 <- data0(); req(v %in% names(d0))
    o <- orders(); o[[v]] <- natural_levels(d0[[v]]); orders(o); order_msg("")
  })
  # Switch "Treat as codes": on adds the variable, off removes it (the same value twice does nothing)
  observeEvent(input$codes_switch, {
    v <- input$order_var; d0 <- data0()
    req(v %in% names(d0), !is.numeric(d0[[v]]))
    tc <- to_codes()
    if (isTRUE(input$codes_switch) && !v %in% tc) {
      to_codes(c(tc, v))
      labs <- labels_rv(); labs[[v]] <- NULL; labels_rv(labs)
    } else if (!isTRUE(input$codes_switch) && v %in% tc) {
      to_codes(setdiff(tc, v))
    }
  }, ignoreInit = TRUE)
  observeEvent(input$labels_apply, {
    v <- input$order_var; dd <- dat(); req(v %in% names(dd$codes))
    lines <- trimws(strsplit(input$labels_text %||% "", "\n")[[1]]); lines <- lines[nzchar(lines)]
    lab <- character(0)
    for (ln in lines) {
      m <- regexpr("[=:]", ln)
      code <- if (m > 0) parse_num(substr(ln, 1, m - 1)) else NA
      if (is.na(code)) { order_msg(sprintf(L()$err_label_line, ln)); return() }
      txt <- trimws(substring(ln, m + 1))
      if (nzchar(txt)) lab[as.character(code)] <- txt
    }
    labs <- labels_rv(); labs[[v]] <- lab; labels_rv(labs); order_msg("")
  })
  observeEvent(input$dummy_make, {
    v <- input$order_var; dd <- dat(); ct <- input$dummy_cat
    req(v %in% names(dd$cats), ct %in% levels(dd$cats[[v]]))
    ds <- dummies()
    if (any(vapply(ds, function(s) identical(s$src, v) && identical(s$cat, ct), logical(1)))) {
      order_msg(L()$dummy_dup); return()
    }
    dummies(c(ds, list(list(src = v, cat = ct)))); order_msg("")
  })
  observeEvent(input$dummy_remove, {
    v <- input$order_var; req(v)
    dummies(Filter(function(s) !identical(s$src, v), dummies())); order_msg("")
  })
  observeEvent(input$labels_reset, {
    v <- input$order_var; req(v)
    labs <- labels_rv(); labs[[v]] <- character(0); labels_rv(labs); order_msg("")
  })

  output$t_card_preview <- renderUI({
    l <- L(); r <- raw()
    if (!isTRUE(r$ok)) return(l$tab_data)
    sprintf(l$card_preview, min(max_preview, nrow(r$data)), nrow(r$data))
  })
  output$preview <- renderUI({
    l <- L(); r <- raw()
    validate(need(isTRUE(r$ok), data_msg(r, l)))
    d <- utils::head(data0(), max_preview)
    dd <- tryCatch(dat(), error = function(e) NULL)
    if (!is.null(dd)) for (nm in dd$dummies) d[[nm]] <- utils::head(dd$data[[nm]], max_preview)
    num <- which(vapply(d, is.numeric, logical(1)))
    out <- as.data.frame(lapply(d, function(x) {
      s <- if (is.numeric(x)) fmt_short(x, l$dec, 8) else as.character(x)
      s[is.na(x)] <- ""
      s
    }), stringsAsFactors = FALSE, check.names = FALSE)
    out <- cbind(setNames(data.frame(seq_len(nrow(out))), "#"), out)
    div(class = "table-wrap", html_table(out, right = c(1, num + 1), class = "table table-sm table-striped stat-table"))
  })

  # ---- Descriptive statistics: options ----

  # Keep the choices of the user when the options are drawn again (e.g. after a change of
  # language), but start with the standard choices for new data.
  # The choices are remembered on the server (mem), because the options can be drawn twice
  # before the browser has sent the new values.
  opts_ver <- reactiveValues(desc = -1, vis = -1)
  fresh <- FALSE
  mem <- reactiveValues()
  mem_ids <- c("desc_vars", "desc_split", "pcts", "freq_vars", "ex_stat", "ex_var", "ex_group",
               "vis_var", "vis_split", "time_var", "bins_auto", "bins", "show_dens", "show_norm", "box_box",
               "box_violin", "box_points", "box_label", "box_label_by", "rain_horizontal", "sc_x", "sc_y",
               "sc_group", "sc_line", "sc_marg", "cat_var", "bar_show", "likert_items", "hm_row", "hm_col",
               "hm_cells", "order_var", "sc_corr", "sc_band", "sc_ex_group")
  for (id in mem_ids) local({
    id <- id
    observeEvent(input[[id]], { mem[[id]] <- input[[id]] }, ignoreNULL = FALSE, ignoreInit = TRUE)
  })
  keep_sel <- function(id, choices, default) {
    if (fresh) { mem[[id]] <- default; return(default) }
    v <- intersect(isolate(mem[[id]]), choices)
    if (length(v) == 0) default else v
  }
  keep_val <- function(id, default) {
    if (fresh) { mem[[id]] <- default; return(default) }
    v <- isolate(mem[[id]])
    if (is.null(v)) default else v
  }

  output$desc_opts <- renderUI({
    l <- L(); dd <- dat(); nv <- num_vars(dd); gv <- group_vars(dd); cv <- cat_vars(dd)
    est <- show_est()
    fresh <<- isolate(ver()) != isolate(opts_ver$desc)
    opts_ver$desc <- isolate(ver())
    on.exit(fresh <<- FALSE)
    if (length(nv) == 0 && length(cv) == 0) return(p(l$msg_no_numeric))
    blk <- function(b) {
      keys <- stat_blocks[[b]]
      sel <- isolate(input[[paste0("st_", b)]])
      if (is.null(sel)) sel <- stat_default[[b]]
      checkboxGroupInput(paste0("st_", b), l$blk[[b]], choiceNames = unname(l$st[keys]),
                         choiceValues = keys, selected = sel)
    }
    tagList(
      selectizeInput("desc_vars", l$vars, choices = nv,
                     selected = keep_sel("desc_vars", nv, utils::head(nv, 3)), multiple = TRUE),
      selectInput("desc_split", l$split, choices = c(setNames(".none", l$none), setNames(gv, gv)),
                  selected = keep_sel("desc_split", c(".none", gv), ".none")),
      blk("centre"), blk("spread"), blk("position"),
      textInput("pcts", l$pcts, value = keep_val("pcts", "")),
      blk("shape"),
      if (est) blk("est"),
      input_switch("desc_transpose", l$transpose, value = isTRUE(isolate(input$desc_transpose))),
      hr(),
      selectizeInput("freq_vars", l$freq_vars, choices = cv,
                     selected = keep_sel("freq_vars", cv, utils::head(cv, 2)), multiple = TRUE)
    )
  })

  desc_split <- reactive({
    s <- input$desc_split
    dd <- dat()
    if (is.null(s) || !s %in% group_vars(dd)) NULL else s
  })
  desc_vars <- reactive(intersect(input$desc_vars, num_vars(dat())))

  pcts <- debounce(reactive(parse_pcts(input$pcts)), 600)

  desc_tab <- reactive({
    l <- L(); dd <- dat()
    validate(need(length(num_vars(dd)) > 0, l$msg_no_numeric))
    vars <- desc_vars()
    validate(need(length(vars) > 0, l$msg_choose_var))
    keys <- c(input$st_centre, input$st_spread, input$st_position, input$st_shape,
              if (show_est()) input$st_est)
    tb <- build_desc_table(dd, vars, desc_split(), keys, qmethod(), pcts(), dec_n(), l,
                           isTRUE(input$desc_transpose))
    tb$warns <- c(suspect_msgs(suspects(), l, vars), tb$warns)
    tb
  })

  output$desc_table <- renderUI({
    tb <- desc_tab()
    df <- tb$df
    tagList(
      div(class = "table-wrap", html_table(df, right = seq_len(ncol(df))[-1])),
      if (length(tb$warns)) div(class = "table-warn", lapply(tb$warns, p)),
      if (length(tb$notes)) div(class = "table-notes", lapply(tb$notes, p))
    )
  })

  output$download_table_ui <- renderUI({
    req(length(desc_vars()) > 0)
    downloadButton("download_table", L()$download_table, class = "btn-outline-primary btn-sm download-btn")
  })
  output$download_table <- downloadHandler(
    filename = function() L()$file_table,
    content = function(file) {
      df <- desc_tab()$df
      names(df)[1] <- if (isTRUE(input$desc_transpose)) L()$col_var else L()$ex_stat
      if (L()$dec == ",") utils::write.csv2(df, file, row.names = FALSE, fileEncoding = "UTF-8")
      else utils::write.csv(df, file, row.names = FALSE, fileEncoding = "UTF-8")
    },
    contentType = "text/csv"
  )

  # ---- Frequency tables ----

  output$freq_tables <- renderUI({
    l <- L(); dd <- dat(); cv <- cat_vars(dd)
    validate(need(length(cv) > 0, l$msg_no_cat))
    fv <- intersect(input$freq_vars, cv)
    req(length(fv) > 0)
    lapply(fv, function(v) {
      ft <- freq_table(dd$cats[[v]], l, dd$codes[[v]], dd$labels[[v]])
      k <- ncol(ft)
      tagList(div(class = "freq-head", v),
              div(class = "table-wrap", html_table(ft, right = c(if (k == 6) 1, (k - 3):k))))
    })
  })

  # ---- Mean, median and middle 50% ----

  centre_pd <- reactive({
    dd <- dat(); vars <- desc_vars()
    validate(need(length(vars) > 0, L()$msg_choose_var))
    pd <- prep_num(dd, vars[1], desc_split(), L())
    validate(need(nrow(pd) > 0, L()$msg_too_few))
    pd
  })
  output$t_card_centre <- renderUI({
    vars <- desc_vars()
    sprintf(L()$card_centre, if (length(vars)) vars[1] else "")
  })
  output$centre_plot <- renderPlot({
    print(plot_centre(centre_pd(), qmethod(), L()))
  }, res = 96, height = function() {
    k <- tryCatch(nlevels(centre_pd()$group), error = function(e) 1)
    110 + 115 * max(1, k)
  })

  # ---- How is this computed? ----

  output$explain_opts <- renderUI({
    l <- L(); vars <- desc_vars()
    validate(need(length(vars) > 0, l$msg_choose_var))
    st <- c("mean", "median", "mode", "sd", "cv", "mad", "mad_robust", "quartiles", "range", "skew", "kurt",
            if (show_est()) c("se_mean", "ci"))
    labels <- l$st[st]
    labels[["sd"]] <- paste0(l$st[["variance"]], ", ", tolower(l$st[["sd"]]))
    labels[["quartiles"]] <- paste0(l$st[["quartiles"]], ", ", l$st[["iqr"]])
    split <- desc_split()
    gl <- if (!is.null(split)) levels(dat()$cats[[split]]) else NULL
    layout_columns(
      col_widths = if (is.null(gl)) c(6, 6) else c(4, 4, 4),
      selectInput("ex_stat", l$ex_stat, choices = setNames(st, labels), selected = keep_sel("ex_stat", st, "mean")),
      selectInput("ex_var", l$ex_var, choices = vars, selected = keep_sel("ex_var", vars, vars[1])),
      if (!is.null(gl)) selectInput("ex_group", l$ex_group, choices = gl, selected = keep_sel("ex_group", gl, gl[1]))
    )
  })
  output$explain_text <- renderUI({
    l <- L(); dd <- dat()
    v <- input$ex_var; s <- input$ex_stat
    req(v, s, v %in% names(dd$data))
    x <- dd$data[[v]]
    split <- desc_split()
    if (!is.null(split)) {
      g <- input$ex_group; req(g)
      x <- x[!is.na(dd$cats[[split]]) & dd$cats[[split]] == g]
    }
    lines <- explain_stat(s, x, qmethod(), l, dec_n(), dd$labels[[v]])
    lapply(lines, function(e) {
      if (e$type == "html") e$tag else div(class = paste0("ex-", e$type), e$txt)
    })
  })

  # ---- Visualisation: options ----

  output$vis_opts <- renderUI({
    l <- L(); dd <- dat(); est <- show_est()
    fresh <<- isolate(ver()) != isolate(opts_ver$vis)
    opts_ver$vis <- isolate(ver())
    on.exit(fresh <<- FALSE)
    nv <- num_vars(dd); gv <- group_vars(dd); iv <- id_vars(dd)
    cv <- cat_vars(dd)
    cv <- cv[vapply(cv, function(v) nlevels(dd$cats[[v]]) <= max_categories, logical(1))]
    ov <- names(dd$cats)[dd$levels[names(dd$cats)] == "ordinal"]
    one_num <- c("distribution", "dot", "qq", "box", "rain", if (est) "interval")
    one <- c(one_num, "line")
    tv <- c(setNames(".row", l$row_number),
            setNames(nm = setdiff(names(dd$data)[vapply(dd$data, is.numeric, logical(1))], nv)),
            setNames(nm = date_vars()), setNames(nm = nv))
    cat1 <- c("barpie", "pareto"); cat2 <- c("heatmap", "stacked")
    # a group with a single choice gets a name, so that selectize shows it as a group
    grp <- function(v) setNames(as.list(v), l$pt[v])
    choices <- setNames(list(grp(one_num), grp("scatter"), grp("line"), grp(cat1), grp(cat2), grp("likert")),
                        c(l$grp_one, l$grp_two, l$grp_time, l$grp_cat1, l$grp_cat2, l$grp_items))
    all_t <- c(one, "scatter", cat1, cat2, "likert")
    none <- setNames(".none", l$none)
    tagList(
      selectInput("plot_type", l$plot_type, choices = choices,
                  selected = { pt <- isolate(input$plot_type)       # the type of graph is kept
                               if (!is.null(pt) && pt %in% all_t) pt else "distribution" }),
      conditionalPanel(js_in(one),
        selectInput("vis_var", l$vis_var, choices = nv, selected = keep_sel("vis_var", nv, utils::head(nv, 1))),
        selectInput("vis_split", l$split, choices = c(none, setNames(gv, gv)),
                    selected = keep_sel("vis_split", c(".none", gv), ".none"))
      ),
      conditionalPanel("input.plot_type == 'line'",
        selectInput("time_var", l$time_var, choices = tv, selected = keep_sel("time_var", tv, ".row"))
      ),
      conditionalPanel("input.plot_type == 'distribution'",
        input_switch("bins_auto", l$bins_auto, value = keep_val("bins_auto", TRUE)),
        conditionalPanel("!input.bins_auto",
          sliderInput("bins", l$bins, min = 3, max = 60, value = keep_val("bins", 15), step = 1, ticks = FALSE)),
        input_switch("show_dens", l$show_dens, value = keep_val("show_dens", FALSE)),
        input_switch("show_norm", l$show_norm, value = keep_val("show_norm", FALSE))
      ),
      conditionalPanel("input.plot_type == 'box'",
        input_switch("box_box", l$show_box, value = keep_val("box_box", TRUE)),
        input_switch("box_violin", l$show_violin, value = keep_val("box_violin", FALSE)),
        input_switch("box_points", l$show_points, value = keep_val("box_points", FALSE)),
        input_switch("box_label", l$label_out, value = keep_val("box_label", FALSE)),
        conditionalPanel("input.box_label",
          selectInput("box_label_by", l$label_by, choices = c(setNames(".row", l$row_number), setNames(iv, iv)),
                      selected = keep_sel("box_label_by", c(".row", iv), ".row")))
      ),
      conditionalPanel("input.plot_type == 'rain'",
        input_switch("rain_horizontal", l$horizontal, value = keep_val("rain_horizontal", TRUE))
      ),
      conditionalPanel("input.plot_type == 'scatter'",
        selectInput("sc_x", l$sc_x, choices = nv, selected = keep_sel("sc_x", nv, utils::head(nv, 1))),
        selectInput("sc_y", l$sc_y, choices = nv, selected = keep_sel("sc_y", nv, nv[min(2, length(nv))])),
        selectInput("sc_group", l$sc_group, choices = c(none, setNames(gv, gv)),
                    selected = keep_sel("sc_group", c(".none", gv), ".none")),
        radioButtons("sc_corr", l$sc_corr, choiceNames = unname(l$corr_ch), choiceValues = names(l$corr_ch),
                     selected = keep_sel("sc_corr", names(l$corr_ch), "pearson")),
        radioButtons("sc_line", l$sc_line, choiceNames = unname(l$line_ch), choiceValues = names(l$line_ch),
                     selected = keep_sel("sc_line", names(l$line_ch), "none")),
        conditionalPanel("input.sc_line == 'lm' && input.show_est",
          input_switch("sc_band", l$sc_band, value = isTRUE(keep_val("sc_band", FALSE)))),
        radioButtons("sc_marg", l$sc_marg, choiceNames = unname(l$marg_ch), choiceValues = names(l$marg_ch),
                     selected = keep_sel("sc_marg", names(l$marg_ch), "none"))
      ),
      conditionalPanel(js_in(c("barpie", "pareto")),
        selectInput("cat_var", l$cat_var, choices = cv, selected = keep_sel("cat_var", cv, utils::head(cv, 1)))
      ),
      conditionalPanel("input.plot_type == 'barpie'",
        radioButtons("bar_show", l$bar_show, choiceNames = unname(l$bar_ch), choiceValues = names(l$bar_ch),
                     selected = keep_sel("bar_show", names(l$bar_ch), "count"), inline = TRUE)
      ),
      conditionalPanel("input.plot_type == 'likert'",
        selectizeInput("likert_items", l$items, choices = ov,
                       selected = keep_sel("likert_items", ov, ov), multiple = TRUE)
      ),
      conditionalPanel(js_in(c("heatmap", "stacked")),
        selectInput("hm_row", l$hm_row, choices = cv, selected = keep_sel("hm_row", cv, utils::head(cv, 1))),
        selectInput("hm_col", l$hm_col, choices = cv, selected = keep_sel("hm_col", cv, cv[min(2, length(cv))]))
      ),
      conditionalPanel("input.plot_type == 'heatmap'",
        radioButtons("hm_cells", l$hm_cells, choiceNames = unname(l$cells_ch), choiceValues = names(l$cells_ch),
                     selected = keep_sel("hm_cells", names(l$cells_ch), "count"))
      )
    )
  })

  # Edits of the graph; cleared for a new type of graph
  observeEvent(input$ed_reset, {
    for (k in c("ed_xt", "ed_yt", "ed_xmin", "ed_xmax", "ed_ymin", "ed_ymax")) updateTextInput(session, k, value = "")
  })
  observeEvent(input$plot_type, {
    for (k in c("ed_xt", "ed_yt", "ed_xmin", "ed_xmax", "ed_ymin", "ed_ymax")) updateTextInput(session, k, value = "")
  }, ignoreInit = TRUE)
  edits <- debounce(reactive(list(
    xt = trimws(input$ed_xt %||% ""), yt = trimws(input$ed_yt %||% ""),
    xlim = c(parse_num(input$ed_xmin), parse_num(input$ed_xmax)),
    ylim = c(parse_num(input$ed_ymin), parse_num(input$ed_ymax))
  )), 600)

  output$t_vis_head <- renderUI({
    t <- input$plot_type
    if (is.null(t) || !t %in% names(L()$pt)) L()$tab_vis else L()$pt[[t]]
  })

  vis_obj <- reactive({
    l <- L(); dd <- dat(); type <- input$plot_type
    req(type)
    ed <- edits()
    if (type == "line") {
      v <- input$vis_var
      validate(need(!is.null(v) && v %in% num_vars(dd), l$msg_need_num))
      tv <- input$time_var %||% ".row"
      tdates <- if (tv %in% date_vars()) parse_dates(data0()[[tv]]) else NULL
      validate(need(tv == ".row" || !is.null(tdates) || (tv %in% names(dd$data) && is.numeric(dd$data[[tv]])),
                    l$msg_need_time))
      split <- input$vis_split
      split <- if (is.null(split) || !split %in% group_vars(dd) || identical(split, v)) NULL else split
      return(plot_line(dd, v, tv, tdates, split, l, ed))
    }
    if (type %in% one_var_types) {
      if (type == "interval") validate(need(show_est(), l$msg_need_est))
      v <- input$vis_var
      validate(need(!is.null(v) && v %in% num_vars(dd), l$msg_need_num))
      split <- input$vis_split
      split <- if (is.null(split) || !split %in% group_vars(dd) || identical(split, v)) NULL else split
      lab_var <- if (isTRUE(input$box_label) && !is.null(input$box_label_by) &&
                     input$box_label_by %in% id_vars(dd)) input$box_label_by else NULL
      pd <- prep_num(dd, v, split, l, lab_var)
      validate(need(nrow(pd) >= 2, l$msg_too_few))
      return(switch(type,
        distribution = plot_distribution(pd, v, isTRUE(input$bins_auto), input$bins %||% 15,
                                         isTRUE(input$show_dens), l, ed, isTRUE(input$show_norm)),
        dot = plot_dot(pd, v, l, ed),
        qq = plot_qq(pd, v, l, ed),
        box = plot_box(pd, v, isTRUE(input$box_box), isTRUE(input$box_violin), isTRUE(input$box_points),
                       isTRUE(input$box_label), qmethod(), l, ed),
        rain = plot_rain(pd, v, isTRUE(input$rain_horizontal), qmethod(), l, ed),
        interval = plot_interval(pd, v, l, ed)))
    }
    if (type == "scatter") {
      xv <- input$sc_x; yv <- input$sc_y; nv <- num_vars(dd)
      validate(need(!is.null(xv) && !is.null(yv) && xv %in% nv && yv %in% nv && xv != yv, l$msg_need_two))
      split <- input$sc_group
      split <- if (is.null(split) || !split %in% group_vars(dd)) NULL else split
      return(plot_scatter(dd, xv, yv, split, input$sc_line %||% "none", input$sc_marg %||% "none", l, ed,
                          band = show_est() && isTRUE(input$sc_band), d = dec_n()))
    }
    cv <- cat_vars(dd)
    if (type %in% c("barpie", "pareto")) {
      v <- input$cat_var
      validate(need(!is.null(v) && v %in% cv, l$msg_need_cat))
      if (type == "barpie") return(plot_barpie(dd$cats[[v]], v, input$bar_show %||% "count", l, ed))
      return(plot_pareto(dd$cats[[v]], v, l, ed))
    }
    if (type == "likert") {
      ov <- names(dd$cats)[dd$levels[names(dd$cats)] == "ordinal"]
      it <- intersect(input$likert_items, ov)
      validate(need(length(it) > 0, l$msg_need_items))
      same <- all(vapply(it, function(i) identical(levels(dd$cats[[i]]), levels(dd$cats[[it[1]]])), logical(1)))
      validate(need(same, l$msg_items_differ))
      validate(need(nlevels(dd$cats[[it[1]]]) >= 2 && nlevels(dd$cats[[it[1]]]) <= 11,
                    sprintf(l$msg_too_many, 11)))
      return(plot_likert(dd, it, l, ed))
    }
    if (type == "heatmap") {
      rv <- input$hm_row; cvv <- input$hm_col
      validate(need(!is.null(rv) && !is.null(cvv) && rv %in% cv && cvv %in% cv && rv != cvv, l$msg_need_two_cat))
      return(plot_heatmap(dd$cats[[rv]], dd$cats[[cvv]], rv, cvv, input$hm_cells %||% "count", l, ed))
    }
    if (type == "stacked") {
      rv <- input$hm_row; cvv <- input$hm_col
      validate(need(!is.null(rv) && !is.null(cvv) && rv %in% cv && cvv %in% cv && rv != cvv, l$msg_need_two_cat))
      return(plot_stacked(dd$cats[[rv]], dd$cats[[cvv]], rv, cvv, dd$levels[[cvv]] == "ordinal", l, ed))
    }
    NULL
  })

  vis_height <- reactive({
    t <- input$plot_type %||% "distribution"
    if (t == "likert") return(170 + 70 * max(1, length(input$likert_items)))
    if (t %in% c("distribution", "dot") && !is.null(input$vis_split) && input$vis_split != ".none") {
      k <- tryCatch(nlevels(dat()$cats[[input$vis_split]]), error = function(e) 1)
      return(max(480, 150 + 190 * k))
    }
    if (t == "scatter") return(600)
    if (t == "heatmap") return(520)
    if (t == "stacked") {
      k <- tryCatch(nlevels(dat()$cats[[input$hm_row]]), error = function(e) 3)
      return(max(320, 200 + 55 * k))
    }
    500
  })

  output$vis_plot <- renderPlot({
    draw_any(vis_obj())
  }, res = 96, height = function() vis_height())

  output$vis_notes <- renderUI({
    t <- input$plot_type
    req(t, t %in% names(L()$notes))
    div(class = "plot-notes", lapply(L()$notes[[t]], p))
  })

  # ---- Scatter plot: correlation and regression line ----

  sc_vars <- reactive({
    dd <- dat(); l <- L(); nv <- num_vars(dd)
    xv <- input$sc_x; yv <- input$sc_y
    validate(need(!is.null(xv) && !is.null(yv) && xv %in% nv && yv %in% nv && xv != yv, l$msg_need_two))
    split <- input$sc_group
    split <- if (is.null(split) || !split %in% group_vars(dd)) NULL else split
    list(dd = dd, xv = xv, yv = yv, split = split,
         sd = scatter_data(dd, xv, yv, split, l),
         method = if (identical(input$sc_corr, "spearman")) "spearman" else "pearson")
  })

  output$sc_stats <- renderUI({
    req(identical(input$plot_type, "scatter"))
    v <- sc_vars(); l <- L(); d <- dec_n(); est <- show_est()
    sd <- v$sd; lev <- levels(sd$group); spear <- v$method == "spearman"
    rows <- lapply(lev, function(g) {
      st <- corr_stats(sd$x[sd$group == g], sd$y[sd$group == g], v$method)
      num <- function(a) sub("^-", "\u2212", fmt_fixed(a, d, l$dec))   # a real minus sign
      ci <- function(a) if (any(is.na(a))) "\u2013" else paste0("[", num(a[1]), "; ", num(a[2]), "]")
      c(if (!is.null(v$split)) g, fmt_int(st$n), num(st$r), num(st$r2),
        eq_text(st$b0, st$b1, d, l$dec),
        if (est) c(ci(st$ci_r), ci(st$ci_b0), ci(st$ci_b1)))
    })
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    names(df) <- c(if (!is.null(v$split)) l$sc_tab[["group"]], l$sc_tab[["n"]],
                   l$sc_tab[[if (spear) "rho" else "r"]], l$sc_tab[["r2"]], l$sc_tab[["eq"]],
                   if (est) unname(l$sc_tab[c(if (spear) "ci_rho" else "ci_r", "ci_b0", "ci_b1")]))
    first_num <- if (is.null(v$split)) 1 else 2
    notes <- c(l$sc_notes, if (spear) l$sc_note_rho, if (est) l$sc_note_ci, if (est && spear) l$sc_note_ci_rho,
               if (est && identical(input$sc_line, "lm") && isTRUE(input$sc_band)) l$sc_note_band)
    xd <- isTRUE(v$dd$levels[v$xv] == "dummy"); yd <- isTRUE(v$dd$levels[v$yv] == "dummy")
    if (xd) {
      if (is.null(v$split)) {
        lab <- v$dd$labels[[v$xv]]; num <- function(a) sub("^-", "\u2212", fmt_fixed(a, d, l$dec))
        m0 <- mean(sd$y[sd$x == 0]); m1 <- mean(sd$y[sd$x == 1])
        notes <- c(notes, sprintf(l$sc_note_dummy, v$yv, num(m0), lab[["0"]], num(m1), lab[["1"]], num(m1 - m0)))
      } else notes <- c(notes, l$sc_note_dummy_split)
    }
    if (yd) notes <- c(notes, l$sc_note_dummy_y)
    if (xd || yd) notes <- c(notes, l$sc_note_dummy_jitter)
    ordv <- intersect(c(v$xv, v$yv), names(v$dd$levels)[v$dd$levels == "ordinal"])
    warn <- if (length(ordv) && !spear) sprintf(l$sc_note_ordinal, paste(ordv, collapse = ", "))
    tagList(
      div(class = "table-wrap", style = "margin-top: 0.6rem;",
          html_table(df, right = first_num:(first_num + 2))),
      if (length(warn)) div(class = "table-warn", p(warn)),
      div(class = "table-notes", lapply(notes, p))
    )
  })

  # ---- Two categorical variables: cross table and Cramer's V ----

  output$ct_stats <- renderUI({
    t <- input$plot_type
    req(t %in% c("heatmap", "stacked"))
    l <- L(); dd <- dat(); d <- dec_n()
    cv <- cat_vars(dd); rv <- input$hm_row; cvv <- input$hm_col
    req(rv %in% cv, cvv %in% cv, rv != cvv)
    rf <- dd$cats[[rv]]; cf <- dd$cats[[cvv]]
    keep <- !is.na(rf) & !is.na(cf)
    req(sum(keep) > 0)
    tb <- table(rf[keep], cf[keep])
    mode <- if (t == "stacked") "row" else (input$hm_cells %||% "count")
    n <- sum(tb); rs <- rowSums(tb); cs <- colSums(tb)
    pc <- function(x) paste0(fmt_fixed(x, 1, l$dec), "%")
    cell <- function(i, j) {
      v <- tb[i, j]
      switch(mode, count = fmt_int(v),
             row = paste0(fmt_int(v), " (", pc(if (rs[i] > 0) 100 * v / rs[i] else 0), ")"),
             col = paste0(fmt_int(v), " (", pc(if (cs[j] > 0) 100 * v / cs[j] else 0), ")"))
    }
    rows <- lapply(seq_len(nrow(tb)), function(i) {
      tot <- switch(mode, row = paste0(fmt_int(rs[i]), " (", pc(100), ")"),
                    col = paste0(fmt_int(rs[i]), " (", pc(100 * rs[i] / n), ")"), fmt_int(rs[i]))
      tags$tr(tags$td(rownames(tb)[i]), lapply(seq_len(ncol(tb)), function(j) tags$td(class = "text-end", cell(i, j))),
              tags$td(class = "text-end ct-total", tot))
    })
    tot_row <- tags$tr(class = "ct-total-row", tags$td(l$ct_total),
      lapply(seq_len(ncol(tb)), function(j) tags$td(class = "text-end", switch(mode,
        row = paste0(fmt_int(cs[j]), " (", pc(100 * cs[j] / n), ")"),
        col = paste0(fmt_int(cs[j]), " (", pc(100), ")"), fmt_int(cs[j])))),
      tags$td(class = "text-end ct-total", fmt_int(n)))
    tab <- tags$table(class = "table table-sm stat-table ct-table",
      tags$thead(tags$tr(tags$th(paste0(rv, " \u00d7 ", cvv)),
                         lapply(colnames(tb), function(cn) tags$th(class = "text-end", cn)),
                         tags$th(class = "text-end", l$ct_total))),
      tags$tbody(rows, tot_row))
    nmiss <- sum(!keep)
    cvv_stats <- cramers_v(tb)
    vtext <- if (!is.null(cvv_stats)) {
      v <- cvv_stats$v
      list(p(tags$b(sprintf(l$cv_line, fmt_fixed(v, d, l$dec), l$cv_class[cv_class(v, cvv_stats$k)]))),
           p(class = "ct-calc", sprintf(l$cv_calc, fmt_fixed(cvv_stats$chi2, d, l$dec), fmt_fixed(cvv_stats$chi2, d, l$dec),
                                        cvv_stats$n, cvv_stats$k - 1, fmt_fixed(v, d, l$dec), cvv_stats$k)))
    }
    tagList(
      div(class = "freq-head", style = "margin-top: 0.6rem;", l$ct_head),
      div(class = "table-wrap", tab),
      div(class = "table-notes",
          p(l$ct_note[[mode]]),
          if (nmiss > 0) p(sprintf(l$p_missing_left, nmiss)),
          vtext,
          p(l$cv_note))
    )
  })

  output$sc_explain_opts <- renderUI({
    req(identical(input$plot_type, "scatter"))
    v <- sc_vars(); l <- L()
    if (is.null(v$split)) return(NULL)
    gl <- levels(v$sd$group)
    selectInput("sc_ex_group", l$ex_group, choices = gl, selected = keep_sel("sc_ex_group", gl, gl[1]))
  })
  output$sc_explain_text <- renderUI({
    req(identical(input$plot_type, "scatter"))
    v <- sc_vars(); l <- L(); sd <- v$sd
    if (!is.null(v$split)) {
      g <- input$sc_ex_group
      req(g, g %in% levels(sd$group))
      sd <- sd[sd$group == g, ]
    }
    lines <- explain_corr(sd$x, sd$y, v$method, show_est(), l, dec_n())
    lapply(lines, function(e) if (e$type == "html") e$tag else div(class = paste0("ex-", e$type), e$txt))
  })

  # ---- Compared with a normal distribution: the 68-95-99.7 rule ----

  output$norm_table <- renderUI({
    t <- input$plot_type
    req(t %in% c("distribution", "qq"))
    if (t == "distribution") req(isTRUE(input$show_norm))
    l <- L(); dd <- dat(); v <- input$vis_var
    req(v, v %in% num_vars(dd))
    split <- input$vis_split
    split <- if (is.null(split) || !split %in% group_vars(dd) || identical(split, v)) NULL else split
    pd <- prep_num(dd, v, split, l)
    groups <- Filter(function(x) length(x) >= 3 && stats::sd(x) > 0, split(pd$value, pd$group))
    req(length(groups) > 0)
    pc <- function(x) paste0(fmt_fixed(100 * x, 1, l$dec), "%")
    obs <- lapply(groups, function(x) {
      m <- mean(x); s <- stats::sd(x); z <- (x - m) / s
      c(pc(mean(abs(z) <= 1)), pc(mean(abs(z) <= 2)), pc(mean(abs(z) <= 3)), pc(mean(z < -2)), pc(mean(z > 2)))
    })
    expct <- c(pc(stats::pnorm(1) - stats::pnorm(-1)), pc(stats::pnorm(2) - stats::pnorm(-2)),
               pc(stats::pnorm(3) - stats::pnorm(-3)), pc(stats::pnorm(-2)), pc(stats::pnorm(-2)))
    df <- data.frame(unname(l$norm_rows), expct, check.names = FALSE, stringsAsFactors = FALSE)
    names(df) <- c("", l$norm_expected)
    for (g in names(obs)) df[[if (length(obs) == 1) l$norm_observed else g]] <- obs[[g]]
    tagList(
      div(class = "freq-head", style = "margin-top: 0.6rem;", l$norm_head),
      div(class = "table-wrap", html_table(df, right = seq_len(ncol(df))[-1])),
      div(class = "table-notes", lapply(l$norm_notes, p))
    )
  })
  output$norm_explain_text <- renderUI(lapply(L()$norm_explain_text, function(t) div(class = "ex-text", t)))

  output$download_png_ui <- renderUI({
    downloadButton("download_png", L()$download_png, class = "btn-outline-primary btn-sm download-btn")
  })
  output$download_png <- downloadHandler(
    filename = function() paste0(input$plot_type %||% "graph", ".png"),
    content = function(file) {
      obj <- vis_obj()
      h <- vis_height()
      grDevices::png(file, width = 1500, height = round(1500 * h / 900), res = 150)
      on.exit(grDevices::dev.off())
      draw_any(obj)
    },
    contentType = "image/png"
  )

  # Also update texts that Shiny regards as hidden, such as the tab names and the titles of
  # closed panels (as in regression-app-design.R and sampling-regression-app-design.R)
  for (id in c("t_sc_explain", "t_norm_explain", "t_browse", "t_card_centre", "t_card_explain", "t_card_freq", "t_card_order",
               "t_card_preview", "t_card_table", "t_card_vars", "t_edit_head", "t_example",
               "t_file", "t_h_data", "t_h_settings", "t_note_centre", "t_note_edit",
               "t_note_est", "t_note_missing", "t_note_type", "t_opts_desc", "t_opts_vis",
               "t_tab_start", "t_tab_data", "t_tab_desc", "t_tab_vis", "t_title", "t_vis_head")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

shinyApp(ui, server)
