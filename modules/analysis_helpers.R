# ---- RStone helpers ----------------------------------------------------------
# The app uses these exact functions to draw its charts, tables and tests, and
# copies them into every script and report it exports.

rs_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
rs_other   <- "#9e9e9e"
rs_shapes  <- c(16, 17, 15, 18, 1, 2, 0, 5)

# Answers are stored as codes. Show their labels, in the schema's order.
# Values that aren't options (from an earlier schema, say) are kept as they are.
as_labels <- function(x, labels = NULL) {
  x <- as.character(x)
  x[!is.na(x) & !nzchar(trimws(x))] <- NA
  if (is.null(labels)) {
    lv <- unique(x[!is.na(x)])
    num <- suppressWarnings(as.numeric(lv))
    lv <- if (length(lv) && !anyNA(num)) lv[order(num)] else sort(lv)
    return(factor(x, levels = lv))
  }
  shown <- ifelse(x %in% names(labels), unname(labels[x]), x)
  extra <- sort(setdiff(shown[!is.na(shown)], labels))
  factor(shown, levels = c(unname(labels), extra))
}

# Numbers, with a decimal comma read as a point.
as_number <- function(x) {
  suppressWarnings(as.numeric(sub(",", ".", as.character(x), fixed = TRUE)))
}

# Up to eight groups each get their own colour. With more, the seven most
# frequent keep theirs and the rest are counted together as "Other".
fold_groups <- function(x, keep = 7) {
  present <- levels(droplevels(x))
  if (length(present) <= 8) return(x)
  top <- names(sort(table(droplevels(x)), decreasing = TRUE))[seq_len(keep)]
  kept <- levels(x)[levels(x) %in% top]
  factor(ifelse(as.character(x) %in% top, as.character(x), "Other"), levels = c(kept, "Other"))
}

# A colour for each group. It follows the group's place in the schema, so a
# group keeps its colour when a filter hides others.
group_colours <- function(x) {
  lv <- levels(x)
  if (length(lv) > length(rs_palette)) lv <- levels(droplevels(x))
  cols <- setNames(rs_palette[seq_along(lv)], lv)
  cols[names(cols) == "Other"] <- rs_other
  cols
}

# Counts are whole numbers: no axis ticks at 2.5 pieces.
whole_breaks <- function(lims) {
  b <- pretty(lims)
  b[b == round(b)]
}

rs_theme <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.1)),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(colour = "grey35", size = ggplot2::rel(0.8), hjust = 0),
      plot.caption.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(colour = "grey25"),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0))
}

# ---- tables ------------------------------------------------------------------

count_table <- function(x, name) {
  ct <- table(x)
  out <- data.frame(names(ct), as.integer(ct), round(100 * as.integer(ct) / sum(ct), 1),
                    check.names = FALSE)
  names(out) <- c(name, "Count", "Percent")
  out
}

cross_table <- function(a, b, name) {
  ct <- table(a, b)
  out <- data.frame(rownames(ct), as.data.frame.matrix(ct), Total = as.integer(rowSums(ct)),
                    check.names = FALSE, row.names = NULL)
  names(out)[1] <- name
  total <- data.frame("Total", t(as.integer(colSums(ct))), as.integer(sum(ct)), check.names = FALSE)
  names(total) <- names(out)
  rbind(out, total)
}

# n, mean, SD, median, quartiles and range of a measurement, by group if asked.
# Groups come in the order of their answers, with unanswered (NA) groups last.
describe <- function(d, value, by = character()) {
  d <- d[!is.na(d[[value]]), , drop = FALSE]
  if (length(by) && nrow(d)) d <- d[do.call(order, unname(as.list(d[by]))), , drop = FALSE]
  id <- if (length(by)) do.call(paste, c(lapply(d[by], function(k)
          ifelse(is.na(k), "\r", as.character(k))), sep = "\t")) else rep("", nrow(d))
  groups <- split(d[[value]], factor(id, levels = unique(id)))
  if (!length(by) && !length(groups)) groups <- list(numeric(0))
  one <- function(x) {
    if (!length(x)) return(c(Mean = NA, SD = NA, Median = NA, Q1 = NA, Q3 = NA, Min = NA, Max = NA))
    c(Mean = mean(x), SD = stats::sd(x), Median = stats::median(x),
      Q1 = stats::quantile(x, 0.25, names = FALSE), Q3 = stats::quantile(x, 0.75, names = FALSE),
      Min = min(x), Max = max(x))
  }
  st <- matrix(vapply(groups, one, numeric(7)), ncol = 7, byrow = TRUE,
               dimnames = list(NULL, c("Mean", "SD", "Median", "Q1", "Q3", "Min", "Max")))
  out <- data.frame(n = lengths(groups, use.names = FALSE), round(st, 2), check.names = FALSE)
  if (length(by)) out <- cbind(d[!duplicated(id), by, drop = FALSE], out)
  rownames(out) <- NULL
  out
}

# A table for a report: decimals to two places, counts as whole numbers.
report_table <- function(tab) {
  num <- vapply(tab, is.numeric, logical(1))
  out <- tab
  for (j in seq_along(tab)) {
    col <- tab[[j]]
    out[[j]] <- if (is.double(col))
      ifelse(is.na(col), "", formatC(col, format = "f", digits = if (names(tab)[j] == "Percent") 1 else 2))
    else ifelse(is.na(col), "", as.character(col))
  }
  knitr::kable(out, row.names = FALSE, align = ifelse(num, "r", "l"))
}

# Column names shown as question names.
label_columns <- function(tab, labels) {
  hit <- names(tab) %in% names(labels)
  names(tab)[hit] <- unname(labels[names(tab)[hit]])
  tab
}

# ---- exploratory tests -------------------------------------------------------
# Quick checks to look at, not a substitute for a planned analysis.

fmt_p <- function(p) if (p < 0.001) "< 0.001" else paste("=", formatC(p, format = "f", digits = 3))

# Two categorical variables: chi-square test, or Fisher's exact test when
# some expected counts are below 5. Effect size: Cramér's V.
test_independence <- function(a, b) {
  tab <- table(a, b)
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  n <- sum(tab)
  if (nrow(tab) < 2 || ncol(tab) < 2) return("Not enough categories for a test.")
  chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  v <- sqrt(unname(chi$statistic) / (n * (min(dim(tab)) - 1)))
  if (any(chi$expected < 5)) {
    set.seed(1)
    fi <- stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)
    sprintf("Fisher's exact test (Monte Carlo p, 10,000 replicates): p %s. Cramér's V = %.2f, n = %d.",
            fmt_p(fi$p.value), v, n)
  } else {
    sprintf("Chi-square test: chi-square = %.2f, df = %d, p %s. Cramér's V = %.2f, n = %d.",
            unname(chi$statistic), as.integer(chi$parameter), fmt_p(chi$p.value), v, n)
  }
}

# A measurement across groups: Kruskal-Wallis test. Effect size: epsilon-squared.
test_groups <- function(value, group) {
  ok <- !is.na(value) & !is.na(group)
  value <- value[ok]; group <- droplevels(as.factor(group[ok]))
  k <- nlevels(group); n <- length(value)
  if (k < 2 || n <= k) return("Not enough groups or values for a test.")
  kw <- stats::kruskal.test(value, group)
  sprintf("Kruskal-Wallis test: H = %.2f, df = %d, p %s. Epsilon-squared = %.2f, n = %d.",
          unname(kw$statistic), as.integer(kw$parameter), fmt_p(kw$p.value),
          unname(kw$statistic) / (n - 1), n)
}

# Two measurements: Spearman's rank correlation, with Pearson's r for comparison.
test_correlation <- function(x, y) {
  ok <- !is.na(x) & !is.na(y); n <- sum(ok)
  if (n < 4) return("Not enough pairs of values for a test.")
  s <- suppressWarnings(stats::cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
  sprintf("Spearman's rho = %.2f, p %s. Pearson's r = %.2f, n = %d.",
          unname(s$estimate), fmt_p(s$p.value), stats::cor(x[ok], y[ok]), n)
}
