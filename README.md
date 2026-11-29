# R-Code-Quantative
Quantitative Methods in Accounting and Finance Group Assignment R code 

# =====================================================================
# QMAF 662080 - Financial data analysis and regression  (R script)
# Model:  Y = b1 + b2*PE + b3*DY + b4*ROA + u
#   Y   = Annual Share Return (year t)
#   PE  = Previous-year Price/Earnings ratio        (X2)
#   DY  = Previous-year Dividend Yield (%)          (X3)
#   ROA = Previous-year Return on Total Assets (%)  (X4)
# Data: 35 UK listed companies x 6 years = 210 pooled observations
#
# HOW TO RUN (Windows, Mac or Linux - no editing needed):
#   1. Keep the Excel workbook (the one with a sheet called "Pooled Data")
#      anywhere on your computer. Putting it in the same folder as this
#      script is quickest, but it is not required.
#   2. Open the script in RStudio and click Source (Ctrl+Shift+S),
#      or run:  Rscript QMAF_R_analysis.R
#   The script looks for the workbook by its CONTENTS (a sheet called
#   "Pooled Data"), not by its file name, so renaming or re-downloading the
#   file does not matter. It searches this script's folder, the working
#   folder, Documents, Downloads, Desktop and OneDrive. If it still cannot
#   find it, RStudio opens a file chooser: just click the workbook.
#   Other ways to point at the workbook (any one of these works):
#     - type its full path in xlsx_path_override below, or
#     - Rscript QMAF_R_analysis.R "C:/path/to/workbook.xlsx"
#   Output: a folder called R_output next to the workbook containing
#   every chart (PNG), table (CSV) and R_console_output.txt (all printed
#   results). First run installs any missing packages (needs internet).
#   CHARTS: at the end the charts appear ONE AT A TIME in the Plots pane -
#   press Enter in the console for the next one. all_charts.pdf in R_output
#   holds every chart, one per page, and each chart is also a separate PNG.
# =====================================================================

## 0. SETUP ----------------------------------------------------------
while (sink.number() > 0) sink()          # close any log left open by an earlier failed run

xlsx_path_override <- ""                  # optional, e.g. "C:/Users/me/Documents/workbook.xlsx"
step_through <- TRUE                      # TRUE = at the end, show the charts one at a time (press Enter for next)

need <- c("readxl",    # read_excel(): import .xlsx
          "lmtest",    # bptest, dwtest, bgtest, resettest, coeftest
          "car",       # vif(): multicollinearity
          "sandwich",  # vcovHC / vcovCL: robust standard errors
          "tseries",   # jarque.bera.test(): normality
          "ggplot2",   # charts
          "patchwork", # combines charts into panels
          "scales")    # axis label formatting
missing_pkgs <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
for (p in setdiff(need, "scales")) suppressPackageStartupMessages(library(p, character.only = TRUE))

# --- locate this script's folder (works in RStudio, source() and Rscript) ---
script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grep("^--file=", args)])
  if (length(f) == 1 && nzchar(f)) return(dirname(normalizePath(f)))
  if (requireNamespace("rstudioapi", quietly = TRUE)) {
    p <- tryCatch(if (rstudioapi::isAvailable()) rstudioapi::getSourceEditorContext()$path else "",
                  error = function(e) "")
    if (nzchar(p)) return(dirname(normalizePath(p)))
  }
  of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(of) && nzchar(of)) return(dirname(normalizePath(of)))
  getwd()
}

# --- find the workbook: any .xlsx containing a "Pooled Data" sheet (file name does not matter) ---
has_pooled <- function(x) {
  sh <- tryCatch(readxl::excel_sheets(x), error = function(e) character(0))
  any(tolower(trimws(sh)) == "pooled data")
}

find_workbook <- function() {
  # 1) a path typed above, or given on the command line: Rscript script.R "workbook.xlsx"
  arg <- commandArgs(trailingOnly = TRUE)
  cand <- c(xlsx_path_override, if (length(arg) >= 1) arg[1])
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand) > 0 && has_pooled(cand[1])) return(normalizePath(cand[1]))

  # 2) search the usual places (this script's folder first)
  home <- path.expand("~")
  up   <- Sys.getenv("USERPROFILE")
  cloud <- c(Sys.glob(file.path(home, "OneDrive*")),                       # OneDrive (Windows / Mac)
             Sys.glob(file.path(home, "Library", "CloudStorage", "OneDrive*")),
             if (nzchar(up)) Sys.glob(file.path(up, "OneDrive*")))
  base <- unique(c(script_dir(), getwd()))
  subs <- unlist(lapply(base, function(d) list.dirs(d, recursive = FALSE, full.names = TRUE)))  # one level down
  dirs <- unique(c(base, subs, home,
                   file.path(home, c("Documents", "Downloads", "Desktop")),
                   if (nzchar(up)) file.path(up, c("Documents", "Downloads", "Desktop")),
                   cloud, file.path(cloud, "Documents"), file.path(cloud, "Desktop")))
  dirs <- dirs[dir.exists(dirs)]
  for (d in dirs) {
    f <- list.files(d, pattern = "\\.xlsx$", ignore.case = TRUE, full.names = TRUE)
    f <- f[!grepl("^~\\$", basename(f))]                      # skip Excel lock files
    for (x in head(f, 60)) if (has_pooled(x)) return(normalizePath(x))
  }

  # 3) ask the user to click on the file (RStudio / interactive R)
  if (interactive()) {
    message("Workbook not found automatically - please select the Excel workbook.")
    repeat {
      x <- tryCatch(normalizePath(file.choose()), error = function(e) "")
      if (!nzchar(x)) stop("No file selected.")
      if (has_pooled(x)) return(x)
      message("That file has no sheet called 'Pooled Data' - please choose the group workbook.")
    }
  }
  stop("Workbook not found. Put the .xlsx next to this script, set xlsx_path_override, ",
       "or run: Rscript QMAF_R_analysis.R \"path/to/workbook.xlsx\"")
}
xlsx_file <- find_workbook()

# --- output folder next to the workbook (falls back to a temp folder if not writable) ---
out_dir <- file.path(dirname(xlsx_file), "R_output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(out_dir) || file.access(out_dir, 2) != 0) {
  out_dir <- file.path(tempdir(), "R_output")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
}
out_file <- function(f) file.path(out_dir, f)
cat("Workbook :", xlsx_file, "\n")
cat("Outputs  :", out_dir, "\n")
sink(out_file("R_console_output.txt"), split = TRUE)   # copy console output to a text file

## 1. IMPORT AND CHECK THE DATA ---------------------------------------
# Work on a temporary copy so the import still works if the workbook is open in Excel
xlsx_read <- tempfile(fileext = ".xlsx")
if (!isTRUE(file.copy(xlsx_file, xlsx_read, overwrite = TRUE))) xlsx_read <- xlsx_file
sheet_nm <- readxl::excel_sheets(xlsx_read)
sheet_nm <- sheet_nm[tolower(trimws(sheet_nm)) == "pooled data"][1]
# Columns A:F of 'Pooled Data'. The sheet also holds Excel summary tables below the
# data, so keep only genuine observation rows (Period looks like "2025/2024").
raw <- as.data.frame(suppressWarnings(
  read_excel(xlsx_read, sheet = sheet_nm, range = cell_cols("A:F"),
             col_types = c("text", "text", "numeric", "numeric", "numeric", "numeric"))))
dat <- raw[grepl("^\\s*[0-9]{4}\\s*/\\s*[0-9]{4}\\s*$", raw[[2]]), ]
rownames(dat) <- NULL
if (nrow(dat) < 100) stop("Fewer than 100 observations found in the 'Pooled Data' sheet - check the workbook.")
names(dat) <- c("Company", "Period", "Y", "PE", "DY", "ROA")  # short names
dat$Company <- trimws(dat$Company)                  # strip stray spaces
dat$Period  <- trimws(dat$Period)
dat$Year    <- as.numeric(substr(dat$Period, 1, 4)) # "2025/2024" -> 2025

str(dat)                    # structure: variable types
print(head(dat))             # first six rows
print(nrow(dat))            # should be 210
print(length(unique(dat$Company))) # should be 35 companies
print(table(dat$Year))      # should be 35 per year (2020-2025)
print(colSums(is.na(dat))) # missing values per column (should be 0)

vars <- dat[, c("Y", "PE", "DY", "ROA")]
lab  <- c(Y   = "Annual Share Return (Y)",
          PE  = "Previous-year P/E ratio (X2)",
          DY  = "Previous-year dividend yield % (X3)",
          ROA = "Previous-year ROA % (X4)")
short_lab <- c(PE = "P/E ratio", DY = "dividend yield (%)", ROA = "ROA (%)")

## 1b. CHART STYLE (colours, theme, helper to save figures) ------------
pal <- c(navy = "#1F3B57", teal = "#2A9D8F", orange = "#E76F51",
         gold = "#E9A03B", red = "#C0392B", green = "#1B7F3B")
var_col <- c(Y = pal[["navy"]], PE = pal[["teal"]], DY = pal[["gold"]], ROA = pal[["orange"]])

theme_qmaf <- function(base = 12) {
  theme_minimal(base_size = base) +
    theme(plot.title    = element_text(face = "bold", size = base + 2, colour = pal[["navy"]]),
          plot.subtitle = element_text(colour = "grey35", size = base - 1),
          plot.caption  = element_text(colour = "grey45", size = base - 3, hjust = 0),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey88"),
          strip.text    = element_text(face = "bold", colour = pal[["navy"]]),
          legend.position = "bottom")
}
ann_theme <- theme(plot.title    = element_text(face = "bold", size = 18, colour = pal[["navy"]]),
                   plot.subtitle = element_text(size = 11.5, colour = "grey35"),
                   plot.caption  = element_text(size = 9, colour = "grey45", hjust = 0))
src_note <- "Source: pooled sample of 35 UK listed companies, 2020-2025 (N = 210)."

save_fig <- function(p, file, w = 12, h = 8) {          # saves a combined panel as a 300-dpi PNG (for the report)
  ggsave(out_file(file), plot = p, width = w, height = h, dpi = 300, bg = "white")
  invisible(p)
}
gallery <- list()                                       # every individual chart, in order of creation
add_chart <- function(p, name, w = 9.5, h = 6.5) {      # saves ONE chart as a PNG and adds it to the gallery
  gallery[[name]] <<- p
  ggsave(out_file(paste0("chart_", name, ".png")), plot = p, width = w, height = h, dpi = 300, bg = "white")
  invisible(p)
}
fmt_p <- function(p) format.pval(p, digits = 3, eps = 1e-4)
short_name <- function(x) tools::toTitleCase(tolower(sub("\\s+(GROUP\\s+)?PLC$", "", x, ignore.case = TRUE)))

## 2. DESCRIPTIVE STATISTICS (assignment part: mean, variance, quartiles,
##    correlations - to be done in R) ----------------------------------
qfun <- function(p) sapply(vars, function(x) quantile(x, probs = p, names = FALSE))

desc <- data.frame(
  Mean     = sapply(vars, mean),     # arithmetic mean
  Variance = sapply(vars, var),      # sample variance (divides by n-1, as Excel VAR.S)
  Q1_25th  = qfun(0.25),             # 1st quartile (type 7 = Excel QUARTILE.INC)
  Q2_50th  = qfun(0.50),             # median
  Q3_75th  = qfun(0.75)              # 3rd quartile
)
print(round(desc, 4))
write.csv(round(desc, 4), out_file("descriptive_statistics.csv"))

# Extra measures that help the interpretation (skewness / kurtosis by hand)
skew <- function(x) mean((x - mean(x))^3) / (mean((x - mean(x))^2))^1.5
kurt <- function(x) mean((x - mean(x))^4) / (mean((x - mean(x))^2))^2
print(round(data.frame(Min = sapply(vars, min), Max = sapply(vars, max),
                       Skewness = sapply(vars, skew),
                       Kurtosis = sapply(vars, kurt)), 3))

# Correlation matrix (Pearson) and rank-based check (Spearman, robust to outliers)
cor_p <- cor(vars)
cor_s <- cor(vars, method = "spearman")
cat("\nPearson correlation matrix\n");  print(round(cor_p, 4))
cat("\nSpearman correlation matrix\n"); print(round(cor_s, 4))
write.csv(round(cor_p, 4), out_file("correlation_pearson.csv"))
write.csv(round(cor_s, 4), out_file("correlation_spearman.csv"))

# Significance of each correlation with Y (H0: correlation = 0)
for (v in c("PE", "DY", "ROA")) {
  ct <- cor.test(dat$Y, dat[[v]])
  cat(sprintf("cor(Y,%s) = %.4f | t = %.3f | p-value = %.5f\n",
              v, ct$estimate, ct$statistic, ct$p.value))
}

## 3. FREQUENCY TABLES -------------------------------------------------
# Sturges' rule gives the number of classes: k = ceiling(log2(n) + 1) = 9
freq_table <- function(x) {
  k  <- nclass.Sturges(x)
  br <- seq(min(x), max(x), length.out = k + 1)     # equal-width class limits
  f  <- as.integer(table(cut(x, breaks = br, include.lowest = TRUE, dig.lab = 6)))
  tab <- data.frame(
    Class        = levels(cut(x, breaks = br, include.lowest = TRUE, dig.lab = 6)),
    Frequency    = f,
    Rel_Freq_Pct = round(100 * f / length(x), 2),
    Cum_Freq     = cumsum(f),
    Cum_Rel_Pct  = round(100 * cumsum(f) / length(x), 2))
  list(table = tab, breaks = br)
}
ft <- lapply(vars, freq_table)        # one table per variable
for (v in names(ft)) {
  cat("\nFrequency table:", lab[v], "\n")
  print(ft[[v]]$table, row.names = FALSE)
  write.csv(ft[[v]]$table, out_file(paste0("freq_table_", v, ".csv")), row.names = FALSE)
}

## 4. FREQUENCY POLYGONS ----------------------------------------------
# Class mid-points are plotted against frequency and joined by lines; an empty
# class is added at each end so the polygon touches the x-axis. Columns show the
# class frequencies; dashed / dotted lines mark the mean and the median.
k_classes <- length(ft[[1]]$table$Frequency)
poly_plot <- function(v) {
  x   <- vars[[v]]
  br  <- ft[[v]]$breaks
  f   <- ft[[v]]$table$Frequency
  k   <- length(f)
  w   <- br[2] - br[1]
  mid <- (br[-1] + br[-(k + 1)]) / 2
  bars <- data.frame(mid = mid, freq = f)
  poly <- data.frame(mid = c(mid[1] - w, mid, mid[k] + w), freq = c(0, f, 0))
  ggplot() +
    geom_col(data = bars, aes(x = mid, y = freq), width = w,
             fill = var_col[[v]], alpha = 0.18, colour = "white") +
    geom_line(data = poly, aes(x = mid, y = freq), colour = var_col[[v]], linewidth = 1.1) +
    geom_point(data = poly, aes(x = mid, y = freq), colour = var_col[[v]],
               fill = "white", shape = 21, size = 3, stroke = 1.2) +
    geom_text(data = bars[bars$freq > 0, ], aes(x = mid, y = freq, label = freq),
              vjust = -1.1, size = 3.4, fontface = "bold", colour = "grey20") +
    geom_vline(xintercept = mean(x),   linetype = "dashed", colour = pal[["red"]],   linewidth = 0.7) +
    geom_vline(xintercept = median(x), linetype = "dotted", colour = pal[["green"]], linewidth = 0.9) +
    annotate("text", x = mean(x),   y = Inf, label = "Mean",   colour = pal[["red"]],
             hjust = -0.15, vjust = 1.6, size = 3.4) +
    annotate("text", x = median(x), y = Inf, label = "Median", colour = pal[["green"]],
             hjust = 1.15, vjust = 1.6, size = 3.4) +
    scale_x_continuous(labels = scales::comma) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
    labs(title = paste("Frequency polygon:", lab[[v]]),
         subtitle = sprintf("n = %d | mean = %s | median = %s | skewness = %.2f", length(x),
                            format(round(mean(x), 2), big.mark = ","),
                            format(round(median(x), 2), big.mark = ","), skew(x)),
         x = lab[[v]], y = "Frequency") +
    theme_qmaf(11)
}
poly_plots <- lapply(names(vars), poly_plot); names(poly_plots) <- names(vars)
for (v in names(vars)) add_chart(poly_plots[[v]] + labs(caption = src_note), paste0("polygon_", v))
fig_poly <- wrap_plots(poly_plots, ncol = 2) +
  plot_annotation(title = "Frequency polygons of the model variables",
                  subtitle = sprintf(paste0("Equal-width classes from Sturges' rule (k = %d). Columns = class frequencies; ",
                                            "line joins class mid-points; dashed = mean, dotted = median."), k_classes),
                  caption = src_note, theme = ann_theme)
save_fig(fig_poly, "panel_frequency_polygons.png", w = 14, h = 10)

# Cumulative relative frequency polygons (ogives) - shows quartiles visually
ogive_plot <- function(v) {
  br  <- ft[[v]]$breaks
  cum <- ft[[v]]$table$Cum_Rel_Pct
  d   <- data.frame(upper = br, cum = c(0, cum))
  ggplot(d, aes(x = upper, y = cum)) +
    geom_area(fill = var_col[[v]], alpha = 0.12) +
    geom_hline(yintercept = c(25, 50, 75), linetype = "dotted", colour = "grey55") +
    geom_line(colour = var_col[[v]], linewidth = 1.1) +
    geom_point(colour = var_col[[v]], fill = "white", shape = 21, size = 2.6, stroke = 1.1) +
    scale_x_continuous(labels = scales::comma) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       labels = function(z) paste0(z, "%")) +
    labs(title = paste("Cumulative polygon:", lab[[v]]), subtitle = "Cumulative relative frequency (dotted lines = quartiles)",
         x = lab[[v]], y = "Cumulative %") +
    theme_qmaf(11)
}
ogive_plots <- lapply(names(vars), ogive_plot); names(ogive_plots) <- names(vars)
for (v in names(vars)) add_chart(ogive_plots[[v]] + labs(caption = src_note), paste0("cumulative_", v))
fig_ogive <- wrap_plots(ogive_plots, ncol = 2) +
  plot_annotation(title = "Cumulative frequency polygons (ogives)", caption = src_note, theme = ann_theme)
save_fig(fig_ogive, "panel_cumulative_polygons.png", w = 14, h = 10)

## 5. SCATTER PLOTS WITH TRENDLINES -----------------------------------
# Red line = OLS trendline with 95% confidence band; grey dashed = LOESS
# (flexible) curve; points coloured by year; largest values labelled.
scatter_plot <- function(v) {
  d <- data.frame(x = dat[[v]], Y = dat$Y, Year = factor(dat$Year),
                  Company = short_name(dat$Company))
  fit <- lm(Y ~ x, data = d)
  sm  <- summary(fit)
  b0  <- unname(coef(fit)[1]); b1 <- unname(coef(fit)[2])
  eq  <- sprintf("Trendline: Y = %.1f %s %.2f x\nR-squared = %.4f  |  r = %.3f  |  slope p-value = %s",
                 b0, ifelse(b1 < 0, "-", "+"), abs(b1), sm$r.squared,
                 cor(d$x, d$Y), fmt_p(sm$coefficients[2, 4]))
  idx    <- unique(c(order(-d$Y)[1:3], order(-d$x)[1:2]))
  lab_df <- d[idx, ]
  ggplot(d, aes(x = x, y = Y)) +
    geom_point(aes(colour = Year), size = 2.4, alpha = 0.8) +
    geom_smooth(method = "lm", formula = y ~ x, colour = pal[["red"]], fill = pal[["red"]],
                alpha = 0.15, linewidth = 1.2) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "grey30",
                linetype = "dashed", linewidth = 0.8) +
    geom_text(data = lab_df, aes(label = Company), size = 3, colour = "grey20",
              hjust = "inward", vjust = -0.6, check_overlap = TRUE) +
    scale_colour_viridis_d(option = "D", end = 0.92, name = "Return year") +
    scale_x_continuous(labels = scales::comma) +
    scale_y_continuous(labels = scales::comma) +
    labs(title = paste("Annual Share Return vs previous-year", short_lab[[v]]),
         subtitle = eq, x = lab[[v]], y = lab[["Y"]]) +
    theme_qmaf(11) +
    theme(plot.subtitle = element_text(size = 9.5, colour = "grey30"))
}
scatter_plots <- lapply(c("PE", "DY", "ROA"), scatter_plot); names(scatter_plots) <- c("PE", "DY", "ROA")
for (v in names(scatter_plots)) add_chart(scatter_plots[[v]] + labs(caption = src_note), paste0("scatter_", v), w = 10, h = 7)
fig_scatter <- wrap_plots(scatter_plots, nrow = 1, guides = "collect") +
  plot_annotation(title = "Scatter plots with trendlines: Annual Share Return against each regressor",
                  subtitle = "Red = OLS trendline with 95% confidence band; grey dashed = LOESS curve; largest observations labelled.",
                  caption = src_note, theme = ann_theme) &
  theme(legend.position = "bottom")
save_fig(fig_scatter, "panel_scatter_trendlines.png", w = 20, h = 8)

# Trend in each series over time (yearly cross-sectional mean + linear trend)
ym <- aggregate(cbind(Y, PE, DY, ROA) ~ Year, data = dat, FUN = mean)
print(round(ym, 3))
write.csv(round(ym, 3), out_file("yearly_means.csv"), row.names = FALSE)
ym_long <- do.call(rbind, lapply(names(vars), function(v)
  data.frame(Year = ym$Year, Mean = ym[[v]], key = v,
             Variable = factor(lab[[v]], levels = unname(lab)))))
fig_trend <- ggplot(ym_long, aes(x = Year, y = Mean)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = pal[["red"]],
              linetype = "dashed", linewidth = 0.9) +
  geom_line(aes(colour = key), linewidth = 1.2, show.legend = FALSE) +
  geom_point(aes(colour = key), size = 3.2, show.legend = FALSE) +
  geom_text(aes(label = scales::comma(Mean, accuracy = 0.1)), vjust = -1.1, size = 3.3) +
  scale_colour_manual(values = var_col) +
  scale_x_continuous(breaks = ym$Year) +
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.2))) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 2) +
  labs(title = "Yearly cross-sectional mean of each series with linear trendline",
       subtitle = "Solid = yearly mean across the 35 companies; red dashed = fitted linear trend over 2020-2025.",
       caption = src_note, x = "Year", y = "Mean") +
  theme_qmaf(11) + theme(plot.title = element_text(size = 16))
add_chart(fig_trend, "yearly_trends", w = 12, h = 8)

## 5b. DISTRIBUTIONS AND CORRELATIONS (visual summaries) ---------------
long <- do.call(rbind, lapply(names(vars), function(v)
  data.frame(key = v, Value = vars[[v]], Variable = factor(lab[[v]], levels = unname(lab)))))
fig_box <- ggplot(long, aes(x = key, y = Value, fill = key, colour = key)) +
  geom_boxplot(width = 0.45, alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.4, size = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5, fill = "white", colour = "black") +
  scale_fill_manual(values = var_col) + scale_colour_manual(values = var_col) +
  scale_y_continuous(labels = scales::comma) +
  facet_wrap(~ Variable, scales = "free_y", nrow = 1, labeller = label_wrap_gen(20)) +
  labs(title = "Distribution and outliers of each variable",
       subtitle = "Box = quartiles and median; diamond = mean; points = individual company-year observations.",
       caption = src_note, x = NULL, y = NULL) +
  theme_qmaf(11) +
  theme(legend.position = "none", axis.text.x = element_blank(), plot.title = element_text(size = 16))
add_chart(fig_box, "boxplots", w = 15, h = 6.5)

heat <- function(m, ttl) {
  d <- as.data.frame(as.table(m))
  names(d) <- c("V1", "V2", "r")
  d$V1  <- factor(d$V1, levels = colnames(m))
  d$V2  <- factor(d$V2, levels = rev(colnames(m)))
  d$txt <- ifelse(abs(d$r) > 0.6, "white", "grey15")
  ggplot(d, aes(x = V1, y = V2, fill = r)) +
    geom_tile(colour = "white", linewidth = 1.2) +
    geom_text(aes(label = sprintf("%.2f", r), colour = txt), size = 5, fontface = "bold") +
    scale_colour_identity() +
    scale_fill_gradient2(low = "#2C7BB6", mid = "white", high = "#D7191C",
                         midpoint = 0, limits = c(-1, 1), name = "Correlation") +
    coord_fixed() +
    labs(title = ttl, x = NULL, y = NULL) +
    theme_qmaf(12) + theme(panel.grid = element_blank())
}
fig_heat <- wrap_plots(list(heat(cor_p, "Pearson correlation"),
                            heat(cor_s, "Spearman (rank) correlation")), ncol = 2, guides = "collect") +
  plot_annotation(title = "Correlation matrices of the model variables",
                  subtitle = "Spearman is less affected by outliers, so differences from Pearson indicate extreme values.",
                  caption = src_note, theme = ann_theme)
add_chart(heat(cor_p, "Pearson correlation") + labs(caption = src_note), "heatmap_pearson", w = 8, h = 7)
add_chart(heat(cor_s, "Spearman (rank) correlation") + labs(caption = src_note), "heatmap_spearman", w = 8, h = 7)
save_fig(fig_heat, "panel_correlation_heatmaps.png", w = 13, h = 6.5)

## 6. MULTIPLE LINEAR REGRESSION ---------------------------------------
# Sort by company then year so that "lagging" means the same firm's previous
# year. OLS coefficients do not depend on row order; the autocorrelation
# tests in section 7 do.
dat <- dat[order(dat$Company, dat$Year), ]

model <- lm(Y ~ PE + DY + ROA, data = dat)   # OLS estimation
print(summary(model)) # coefficients, std errors, t-values, p-values, R2, adj R2, F-test
print(confint(model)) # 95% confidence intervals for the coefficients
print(anova(model))   # sequential sums of squares

n <- nobs(model);  k <- length(coef(model))                 # n = 210, k = 4
R2 <- summary(model)$r.squared
cat(sprintf("\nR2 = %.4f | adj R2 = %.4f | sigma = %.2f\n",
            R2, summary(model)$adj.r.squared, summary(model)$sigma))
F_manual <- (R2 / (k - 1)) / ((1 - R2) / (n - k))           # F = [R2/(k-1)] / [(1-R2)/(n-k)]
cat(sprintf("F (by hand) = %.3f on %d and %d df | critical F(5%%) = %.3f\n",
            F_manual, k - 1, n - k, qf(0.95, k - 1, n - k)))
cat(sprintf("critical t (5%%, two-tailed, %d df) = %.4f\n", n - k, qt(0.975, n - k)))
b <- coef(model)
cat(sprintf("Fitted model: Y-hat = %.2f + %.3f*PE + %.3f*DY + %.3f*ROA\n",
            b[1], b[2], b[3], b[4]))

reg_tab <- data.frame(Term = names(b), summary(model)$coefficients, confint(model), row.names = NULL)
names(reg_tab) <- c("Term", "Estimate", "Std_Error", "t_value", "p_value", "CI_2.5", "CI_97.5")
write.csv(reg_tab, out_file("regression_results.csv"), row.names = FALSE)

## 7. DIAGNOSTIC TESTS ---------------------------------------------------
# 7a. HETEROSCEDASTICITY  (H0: constant error variance)
cat("\n--- Breusch-Pagan ---\n");  bp_res <- bptest(model);  print(bp_res)
cat("\n--- White test ---\n")      # squares + cross-products of regressors
white_res <- bptest(model, ~ PE + DY + ROA + I(PE^2) + I(DY^2) + I(ROA^2) +
                      PE:DY + PE:ROA + DY:ROA, data = dat)
print(white_res)

# 7b. AUTOCORRELATION  (H0: no serial correlation; data ordered firm -> year)
cat("\n--- Durbin-Watson ---\n");              dw_res <- dwtest(model);            print(dw_res)
cat("\n--- Breusch-Godfrey, order 1 ---\n");   bg1 <- bgtest(model, order = 1);     print(bg1)
cat("\n--- Breusch-Godfrey, order 2 ---\n");   bg2 <- bgtest(model, order = 2);     print(bg2)
cat(sprintf("Lag-1 residual correlation = %.3f\n",
            cor(resid(model)[-1], resid(model)[-n])))
# OPTIONAL panel-aware version (needs install.packages("plm")):
# library(plm); pdat <- pdata.frame(dat, index = c("Company", "Year"))
# pbgtest(plm(Y ~ PE + DY + ROA, data = pdat, model = "pooling"), order = 1)

# 7c. MULTICOLLINEARITY
cat("\n--- Correlations between regressors ---\n")
print(round(cor(dat[, c("PE", "DY", "ROA")]), 4))
cat("\n--- Variance Inflation Factors (rule of thumb: >5 or >10 is a problem) ---\n")
vif_res <- vif(model); print(vif_res)
cat("\n--- Tolerance (1/VIF) ---\n"); print(1 / vif_res)

# 7d. OTHER ASSUMPTIONS (normality of errors, functional form, outliers)
cat("\n--- Shapiro-Wilk normality test ---\n");       sw_res <- shapiro.test(resid(model));        print(sw_res)
cat("\n--- Jarque-Bera normality test ---\n");        jb_res <- jarque.bera.test(resid(model));    print(jb_res)
cat("\n--- Ramsey RESET (functional form) ---\n");    reset_res <- resettest(model, power = 2:3, type = "fitted"); print(reset_res)
cd <- cooks.distance(model)
cat("\nObservations with Cook's D > 4/n:", sum(cd > 4 / n), "\n")
print(dat[names(sort(cd, decreasing = TRUE)[1:5]), c("Company", "Period", "Y", "PE", "DY", "ROA")])

diag_tab <- data.frame(
  Test = c("Breusch-Pagan", "White", "Durbin-Watson", "Breusch-Godfrey (order 1)",
           "Breusch-Godfrey (order 2)", "Shapiro-Wilk", "Jarque-Bera", "RESET (powers 2-3)"),
  Statistic = round(c(unname(bp_res$statistic), unname(white_res$statistic), unname(dw_res$statistic),
                      unname(bg1$statistic), unname(bg2$statistic), unname(sw_res$statistic),
                      unname(jb_res$statistic), unname(reset_res$statistic)), 4),
  p_value = signif(c(bp_res$p.value, white_res$p.value, dw_res$p.value, bg1$p.value,
                     bg2$p.value, sw_res$p.value, jb_res$p.value, reset_res$p.value), 4))
print(diag_tab, row.names = FALSE)
write.csv(diag_tab, out_file("diagnostic_tests.csv"), row.names = FALSE)

# 7e. DIAGNOSTIC CHARTS (each panel is annotated with its test result)
dd <- data.frame(idx = seq_len(n), fitted = as.numeric(fitted(model)), resid = as.numeric(resid(model)),
                 stdres = as.numeric(rstandard(model)), cooks = as.numeric(cd), Y = dat$Y,
                 Company = short_name(dat$Company), Year = dat$Year)

p_rf <- ggplot(dd, aes(x = fitted, y = resid)) +
  geom_hline(yintercept = 0, colour = pal[["red"]], linewidth = 0.8) +
  geom_point(colour = pal[["navy"]], alpha = 0.55, size = 2) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = pal[["orange"]], linewidth = 1) +
  scale_x_continuous(labels = scales::comma) + scale_y_continuous(labels = scales::comma) +
  labs(title = "A. Residuals vs fitted values (heteroscedasticity)",
       subtitle = sprintf("Breusch-Pagan p = %s | White p = %s -> reject constant variance",
                          fmt_p(bp_res$p.value), fmt_p(white_res$p.value)),
       x = "Fitted values", y = "Residuals") + theme_qmaf(11)

p_qq <- ggplot(dd, aes(sample = stdres)) +
  stat_qq(colour = pal[["navy"]], alpha = 0.55, size = 2) +
  stat_qq_line(colour = pal[["red"]], linewidth = 0.9) +
  labs(title = "B. Normal Q-Q plot (normality)",
       subtitle = sprintf("Shapiro-Wilk p = %s | Jarque-Bera p = %s -> reject normality",
                          fmt_p(sw_res$p.value), fmt_p(jb_res$p.value)),
       x = "Theoretical quantiles", y = "Standardised residuals") + theme_qmaf(11)

p_hist <- ggplot(dd, aes(x = resid)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = pal[["teal"]], colour = "white", alpha = 0.8) +
  stat_function(fun = dnorm, args = list(mean = mean(dd$resid), sd = sd(dd$resid)),
                colour = pal[["red"]], linewidth = 1) +
  scale_x_continuous(labels = scales::comma) +
  labs(title = "C. Residual distribution vs normal curve",
       subtitle = "Red = normal density with the same mean and standard deviation",
       x = "Residuals", y = "Density") + theme_qmaf(11)

cd_thr <- 4 / n
cd_top <- dd[order(-dd$cooks), ][1:3, ]
p_cd <- ggplot(dd, aes(x = idx, y = cooks)) +
  geom_col(aes(fill = cooks > cd_thr), width = 0.9, show.legend = FALSE) +
  scale_fill_manual(values = c("FALSE" = "grey70", "TRUE" = pal[["red"]])) +
  geom_hline(yintercept = cd_thr, linetype = "dashed", colour = "grey25") +
  geom_text(data = cd_top, aes(label = paste(Company, Year)), size = 3, vjust = -0.4,
            hjust = "inward", check_overlap = TRUE) +
  labs(title = "D. Cook's distance (influential observations)",
       subtitle = sprintf("%d observations exceed the 4/n threshold of %.3f (dashed)", sum(dd$cooks > cd_thr), cd_thr),
       x = "Observation (ordered by company, then year)", y = "Cook's distance") + theme_qmaf(11)

ac <- acf(resid(model), lag.max = 12, plot = FALSE)
acf_df <- data.frame(lag = as.numeric(ac$lag)[-1], acf = as.numeric(ac$acf)[-1])
acf_ci <- qnorm(0.975) / sqrt(n)
p_acf <- ggplot(acf_df, aes(x = lag, y = acf)) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_hline(yintercept = c(-acf_ci, acf_ci), linetype = "dashed", colour = pal[["red"]]) +
  geom_segment(aes(xend = lag, yend = 0), colour = pal[["navy"]], linewidth = 1.6) +
  geom_point(colour = pal[["navy"]], size = 2.8) +
  scale_x_continuous(breaks = 1:12) +
  labs(title = "E. Residual autocorrelation (ACF)",
       subtitle = sprintf("Durbin-Watson = %.3f | Breusch-Godfrey (order 1) p = %s -> reject no autocorrelation",
                          unname(dw_res$statistic), fmt_p(bg1$p.value)),
       x = "Lag (observations ordered by company, then year)", y = "Autocorrelation") + theme_qmaf(11)

vif_df <- data.frame(Variable = names(vif_res), VIF = as.numeric(vif_res))
p_vif <- ggplot(vif_df, aes(x = Variable, y = VIF)) +
  geom_col(fill = pal[["gold"]], width = 0.5) +
  geom_text(aes(label = sprintf("%.3f", VIF)), vjust = -0.6, fontface = "bold") +
  geom_hline(yintercept = 5,  linetype = "dashed", colour = pal[["orange"]]) +
  geom_hline(yintercept = 10, linetype = "dashed", colour = pal[["red"]]) +
  annotate("text", x = 0.55, y = 5.4,  label = "VIF = 5",  hjust = 0, size = 3.2, colour = pal[["orange"]]) +
  annotate("text", x = 0.55, y = 10.4, label = "VIF = 10", hjust = 0, size = 3.2, colour = pal[["red"]]) +
  coord_cartesian(ylim = c(0, 11)) +
  labs(title = "F. Variance inflation factors (multicollinearity)",
       subtitle = "All VIFs are close to 1 -> no multicollinearity problem", x = NULL, y = "VIF") + theme_qmaf(11)

fig_diag <- wrap_plots(list(p_rf, p_qq, p_hist, p_cd, p_acf, p_vif), ncol = 3) +
  plot_annotation(title = "Regression diagnostics: heteroscedasticity, autocorrelation, multicollinearity and other assumptions",
                  subtitle = "Model: Annual Share Return = b1 + b2 P/E + b3 Dividend yield + b4 ROA + error (OLS, N = 210)",
                  caption = src_note, theme = ann_theme)
diag_list <- list(diag_A_residuals_vs_fitted = p_rf, diag_B_normal_qq = p_qq, diag_C_residual_histogram = p_hist,
                  diag_D_cooks_distance = p_cd, diag_E_residual_acf = p_acf, diag_F_vif = p_vif)
for (nm in names(diag_list)) add_chart(diag_list[[nm]] + labs(caption = src_note), nm, w = 10, h = 7)
save_fig(fig_diag, "panel_regression_diagnostics.png", w = 19, h = 10.5)

p_af <- ggplot(dd, aes(x = fitted, y = Y)) +
  geom_abline(slope = 1, intercept = 0, colour = pal[["red"]], linetype = "dashed", linewidth = 0.9) +
  geom_point(colour = pal[["navy"]], alpha = 0.6, size = 2.4) +
  geom_text(data = dd[order(-dd$Y), ][1:3, ], aes(label = paste(Company, Year)), size = 3,
            hjust = "inward", vjust = -0.6, check_overlap = TRUE) +
  scale_x_continuous(labels = scales::comma) + scale_y_continuous(labels = scales::comma) +
  labs(title = "Actual vs fitted Annual Share Return",
       subtitle = sprintf("R-squared = %.4f | adjusted R-squared = %.4f | dashed = perfect fit",
                          R2, summary(model)$adj.r.squared),
       caption = src_note, x = "Fitted values", y = "Actual values") + theme_qmaf(12)
add_chart(p_af, "actual_vs_fitted", w = 9, h = 7.5)

## 8. REMEDIES: ROBUST STANDARD ERRORS ---------------------------------
# Coefficients stay the same; only the standard errors / t / p change.
cat("\n--- Original OLS ---\n");                          print(coeftest(model))
cat("\n--- Heteroscedasticity-robust (HC3) ---\n");       print(coeftest(model, vcov = vcovHC(model, type = "HC3")))
cat("\n--- Cluster-robust by company (handles heterosc. + autocorrelation) ---\n")
print(coeftest(model, vcov = vcovCL(model, cluster = dat$Company)))

make_ci <- function(m, V, label) {
  est <- coef(m); se <- sqrt(diag(V)); tc <- qt(0.975, df.residual(m))
  data.frame(Term = names(est), Est = as.numeric(est), Lo = as.numeric(est - tc * se),
             Hi = as.numeric(est + tc * se), Method = label)
}
ci_df <- rbind(make_ci(model, vcov(model), "OLS"),
               make_ci(model, vcovHC(model, type = "HC3"), "HC3 robust"),
               make_ci(model, vcovCL(model, cluster = dat$Company), "Company-clustered"))
ci_df$Term   <- factor(ci_df$Term, levels = names(coef(model)))
ci_df$Method <- factor(ci_df$Method, levels = rev(c("OLS", "HC3 robust", "Company-clustered")))
fig_coef <- ggplot(ci_df, aes(x = Est, y = Method, colour = Method)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey35") +
  geom_pointrange(aes(xmin = Lo, xmax = Hi), size = 0.8, linewidth = 1) +
  scale_colour_manual(values = c("OLS" = pal[["navy"]], "HC3 robust" = pal[["teal"]],
                                 "Company-clustered" = pal[["orange"]])) +
  facet_wrap(~ Term, scales = "free_x", ncol = 2) +
  labs(title = "Coefficient estimates with 95% confidence intervals under three standard-error methods",
       subtitle = "An interval that excludes the dashed zero line indicates a significant coefficient at 5%. Only ROA is significant under every method.",
       caption = src_note, x = "Coefficient estimate", y = NULL) +
  theme_qmaf(11) + theme(legend.position = "none", plot.title = element_text(size = 15))
add_chart(fig_coef, "coefficient_intervals", w = 13, h = 8)

# Optional robustness: log-transformed dependent variable
cat("\n--- Robustness: log(Y) model ---\n")
model_log <- lm(log(Y) ~ PE + DY + ROA, data = dat)
print(summary(model_log))

## 9. SAVE SESSION INFO (cite R/package versions in your report) -------
print(sessionInfo())
cat("\nAll figures and tables were saved to:", out_dir, "\n")
sink()   # close the console log file

## 10. VIEW THE CHARTS ---------------------------------------------------
# (a) all_charts.pdf has ONE chart per page - open it in any PDF viewer and scroll.
pdf(out_file("all_charts.pdf"), width = 11, height = 7.5, onefile = TRUE)
for (nm in names(gallery)) print(gallery[[nm]])
invisible(dev.off())
cat("\nall_charts.pdf (one chart per page) saved in:", out_dir, "\n")
# (b) in RStudio / R: show the charts one at a time (type q + Enter to stop early)
if (interactive() && step_through) {
  for (i in seq_along(gallery)) {
    print(gallery[[i]])
    ans <- readline(sprintf("Chart %d of %d (%s) - press Enter for the next chart, or q to stop: ",
                            i, length(gallery), names(gallery)[i]))
    if (tolower(trimws(ans)) == "q") break
  }
}

# =====================================================================
# FILES CREATED IN R_output
#   all_charts.pdf                  one chart per page (easiest way to browse)
#   chart_*.png                     every individual chart (23 files)
#   panel_*.png                     combined panels, sized for the Word report
#   CSV tables and R_console_output.txt
#
# EXPECTED KEY RESULTS (use to check your console output)
# N = 210 | Mean: Y 3201.93, PE 28.82, DY 3.65, ROA 9.45
# cor(Y,PE) = -0.0034, cor(Y,DY) = -0.0399, cor(Y,ROA) = 0.5347
# OLS: Intercept 1368.28 (t 3.31) | PE 5.48 (t 1.05, p 0.293)
#      DY -58.81 (t -0.99, p 0.325) | ROA 200.13 (t 9.25, p < 2e-16)
# R2 = 0.2948 | adj R2 = 0.2846 | F(3,206) = 28.71, p = 1.49e-15
# Breusch-Pagan BP = 14.09 (p 0.0028) | White 25.28 (p 0.0027)
# Durbin-Watson (company, then year) = 0.651 | BG order 1 LM = 98.08
# VIF: PE 1.066, DY 1.047, ROA 1.022
# Shapiro-Wilk W = 0.864 | RESET F = 5.65 (p 0.0041)
# Robust SE (HC3): 1118.13, 29.32, 72.76, 41.61 -> only ROA significant
# =====================================================================
