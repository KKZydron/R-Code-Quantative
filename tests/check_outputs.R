# Run after the analysis: Rscript tests/check_outputs.R R_output_demo 210
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- args[[1L]]
n <- as.integer(args[[2L]])
read_output <- function(name) read.csv(file.path(out, name))
for (v in c("Y", "PE", "DY", "ROA")) {
  tab <- read_output(paste0("freq_table_", v, ".csv"))
  stopifnot(identical(names(tab), c("Interval", "Frequency", "Class_Midpoint",
                                  "Rel_Freq_Pct", "Cum_Freq")),
            nrow(tab) == nclass.Sturges(seq_len(n)),
            all(tab$Frequency >= 0L),
            sum(tab$Frequency) == n,
            identical(tab$Cum_Freq, cumsum(tab$Frequency)),
            all(diff(tab$Class_Midpoint) > 0),
            max(abs(tab$Rel_Freq_Pct - 100 * tab$Frequency / n)) <= 0.005001)
}
reg <- read_output("regression_results.csv")
stopifnot(identical(reg$Term, c("(Intercept)", "PE", "DY", "ROA")),
          all(is.finite(reg$Estimate)),
          all(reg$p_value >= 0 & reg$p_value <= 1))
diag <- read_output("diagnostic_tests.csv")
stopifnot(nrow(diag) == 8L, all(is.finite(diag$Statistic)),
          all(diag$p_value >= 0 & diag$p_value <= 1))
files <- c("all_charts.pdf", "panel_frequency_polygons.png", "R_console_output.txt")
stopifnot(all(file.info(file.path(out, files))$size > 0))
cat(sprintf("Checked four frequency tables, regression, eight diagnostics and chart outputs (%d observations).\n", n))
