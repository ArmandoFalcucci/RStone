# ---- RStone helpers for bag counts --------------------------------------------
# Bag counts are kept in a CSV file with one row per bag: the bag fields (bag
# number, square, layer...), one column per raw material and category, named
# N__<raw material>__<category>, the bag's WEIGHT in grams and, when raw
# materials are weighed separately, W__<raw material>. The folder "setup" next
# to the file says what the codes mean. These functions read them and make the
# tables of totals, for the counted pieces alone or with the recorded ones.

# The counts file and its setup.
read_counts <- function(counts_file, setup_dir = file.path(dirname(counts_file), "setup")) {
  read <- function(path, keep_na = FALSE) {
    if (!file.exists(path)) stop("Can't find ", path, ". Run this from the RStone folder, or write the full path.", call. = FALSE)
    x <- utils::read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE, fileEncoding = "UTF-8")
    if (!keep_na) x[] <- lapply(x, function(v) trimws(ifelse(is.na(v), "", v)))
    x
  }
  pr <- read(file.path(setup_dir, "project.csv"))
  ctx <- read(file.path(setup_dir, "context.csv"))
  raw <- read(file.path(setup_dir, "rawmaterials.csv"))
  cats <- read(file.path(setup_dir, "categories.csv"))
  bags <- if (file.exists(counts_file)) read(counts_file, keep_na = TRUE) else data.frame()
  counts_data(bags, ctx, raw, cats, weigh_raw = pr$value[tolower(pr$key) == "weight_by_rawmaterial"])
}

# The same, from tables already read: bags, bag fields, raw materials, categories.
counts_data <- function(bags, ctx, raw, cats, weigh_raw = "no") {
  for (c in c("field", "label", "key")) if (!c %in% names(ctx)) ctx[[c]] <- rep("", nrow(ctx))
  if (!"group" %in% names(cats)) cats$group <- rep("", nrow(cats))
  fields <- toupper(ctx$field)
  yes <- function(x) tolower(trimws(as.character(x))) %in% c("yes", "y", "true", "1")
  list(bags = bags, fields = fields,
       field_labels = stats::setNames(ifelse(nzchar(ctx$label), ctx$label, fields), fields),
       key = c(fields[yes(ctx$key)], fields)[1],
       raw = stats::setNames(ifelse(nzchar(raw$label), raw$label, raw$code), raw$code),
       cats = cats, attrs = setdiff(names(cats), c("code", "label", "group")),
       weigh_raw = any(yes(weigh_raw)))
}

# One row per bag, raw material and category with pieces: the bag fields,
# RAWMATERIAL, CATEGORY, the category's attributes and COUNT.
counts_long <- function(cn, bags = cn$bags) {
  n_of <- function(col) { v <- suppressWarnings(as.integer(if (col %in% names(bags)) bags[[col]] else NA)); v[is.na(v)] <- 0L; rep_len(v, nrow(bags)) }
  parts <- list()
  for (r in names(cn$raw)) for (k in seq_len(nrow(cn$cats))) {
    n <- n_of(paste0("N__", r, "__", cn$cats$code[k]))
    keep <- n > 0
    if (!any(keep)) next
    d <- bags[keep, intersect(cn$fields, names(bags)), drop = FALSE]
    d$RAWMATERIAL <- r; d$CATEGORY <- cn$cats$code[k]
    for (a in cn$attrs) d[[a]] <- cn$cats[[a]][k]
    d$COUNT <- n[keep]; d$.bag <- which(keep); d$.r <- match(r, names(cn$raw)); d$.c <- k
    parts[[length(parts) + 1]] <- d
  }
  cols <- c(cn$fields, "RAWMATERIAL", "CATEGORY", cn$attrs, "COUNT")
  if (!length(parts)) return(as.data.frame(stats::setNames(replicate(length(cols), character(0), simplify = FALSE), cols), check.names = FALSE))
  out <- do.call(rbind, parts)
  out <- out[order(out$.bag, out$.r, out$.c), , drop = FALSE]
  out$.bag <- NULL; out$.r <- NULL; out$.c <- NULL; rownames(out) <- NULL
  out
}

# Totals of the counted pieces by the columns in `by` (bag fields, RAWMATERIAL,
# CATEGORY, category attributes), and of the recorded pieces too when
# `records` (the records file, one row per piece) is given: then by can use
# what the two share, and RECORDING ("Counted" or "Recorded").
#   filters  list(LAYER = c("II", "III")): only bags (and records) with these values
#   layout   "long": one row per group, with Pieces, Percent and, where weights
#            can honestly be added up, Weight (g);
#            "cross": the last column of `by` across, with a Total column
#   labels   names to show for columns, e.g. c(ARTIFACTCLASS = "Artifact class")
#   value_labels  labels for codes, e.g. list(ARTIFACTCLASS = c(Debris = "Debris"))
counts_table <- function(cn, by = character(), records = NULL, filters = list(),
                         layout = c("long", "cross"), labels = character(),
                         value_labels = list(), total = TRUE) {
  layout <- match.arg(layout)
  if (length(by) < 2) layout <- "long"     # a cross table needs two columns or more
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  bags <- cn$bags
  keep_rows <- function(x) {
    for (f in intersect(names(filters), names(x))) {
      v <- filters[[f]]
      if (length(v)) x <- x[!blank(x[[f]]) & as.character(x[[f]]) %in% v, , drop = FALSE]
    }
    x
  }
  bags <- keep_rows(bags)
  lc <- counts_long(cn, bags)
  lc$RECORDING <- rep("Counted", nrow(lc))
  pieces <- lc
  if (!is.null(records)) {
    shared <- intersect(c(cn$fields, "RAWMATERIAL", cn$attrs), names(records))
    bad <- setdiff(by, c(shared, "RECORDING"))
    if (length(bad)) stop(paste(bad, collapse = ", "), " isn't a column of the records, so the counted and recorded pieces can't be totalled by it.", call. = FALSE)
    rec <- keep_rows(as.data.frame(records, stringsAsFactors = FALSE, check.names = FALSE))
    rec <- data.frame(lapply(stats::setNames(shared, shared), function(c) as.character(rec[[c]])),
                      COUNT = rep(1L, nrow(rec)), RECORDING = rep("Recorded", nrow(rec)),
                      check.names = FALSE, stringsAsFactors = FALSE)
    pieces <- rbind(lc[, c(shared, "COUNT", "RECORDING"), drop = FALSE], rec)
  }
  bad <- setdiff(by, names(pieces))
  if (length(bad)) stop(paste(bad, collapse = ", "), " isn't a bag field, RAWMATERIAL, CATEGORY or a category attribute.", call. = FALSE)
  for (b in by) pieces[[b]][blank(pieces[[b]])] <- "(blank)"
  tab <- if (!length(by)) data.frame(Pieces = sum(pieces$COUNT))
         else if (!nrow(pieces)) as.data.frame(c(stats::setNames(replicate(length(by), character(0), simplify = FALSE), by), list(Pieces = integer(0))), check.names = FALSE)
         else { a <- stats::aggregate(list(Pieces = pieces$COUNT), by = pieces[by], FUN = sum); a$Pieces <- as.integer(a$Pieces); a }

  # rows in a sensible order: raw materials and categories as in the grid,
  # Counted before Recorded, numbers as numbers, everything else A to Z
  rank_of <- function(col, v) {
    if (col == "RAWMATERIAL") return(rank(ifelse(v %in% names(cn$raw), sprintf("%04d", match(v, names(cn$raw))), paste0("z", v))))
    if (col == "CATEGORY") return(rank(ifelse(v %in% cn$cats$code, sprintf("%04d", match(v, cn$cats$code)), paste0("z", v))))
    if (col == "RECORDING") return(match(v, c("Counted", "Recorded")))
    num <- suppressWarnings(as.numeric(v))
    if (!anyNA(num[v != "(blank)"])) return(rank(ifelse(v == "(blank)", Inf, num)))
    rank(ifelse(v == "(blank)", "\uffff", v))
  }
  if (length(by) && nrow(tab)) tab <- tab[do.call(order, lapply(by, function(b) rank_of(b, tab[[b]]))), , drop = FALSE]

  # weights, where they mean something: bag weights for totals by bag fields,
  # raw-material weights for totals by raw material when those are weighed
  weight <- NULL
  if (layout == "long" && is.null(records) && nrow(bags) && length(by) && nrow(tab)) {
    num <- function(x) suppressWarnings(as.numeric(sub(",", ".", as.character(x), fixed = TRUE)))
    if (all(by %in% cn$fields) && "WEIGHT" %in% names(bags) && any(!is.na(num(bags$WEIGHT)))) {
      g <- bags[by]; for (b in by) g[[b]][blank(g[[b]])] <- "(blank)"
      w <- stats::aggregate(list(W = num(bags$WEIGHT)), by = g, FUN = function(x) sum(x, na.rm = TRUE))
      weight <- w$W[match(do.call(paste, c(tab[by], sep = "\r")), do.call(paste, c(w[by], sep = "\r")))]
    } else if (cn$weigh_raw && identical(setdiff(by, cn$fields), "RAWMATERIAL")) {
      bf <- setdiff(by, "RAWMATERIAL"); parts <- list()
      for (r in names(cn$raw)) {
        wc <- paste0("W__", r); if (!wc %in% names(bags)) next
        d <- data.frame(bags[bf], RAWMATERIAL = rep(r, nrow(bags)), W = num(bags[[wc]]), check.names = FALSE, stringsAsFactors = FALSE)
        parts[[length(parts) + 1]] <- d[!is.na(d$W), , drop = FALSE]
      }
      if (length(parts) && nrow(w <- do.call(rbind, parts))) {
        for (b in bf) w[[b]][blank(w[[b]])] <- "(blank)"
        w <- stats::aggregate(list(W = w$W), by = w[by], FUN = sum)
        weight <- w$W[match(do.call(paste, c(tab[by], sep = "\r")), do.call(paste, c(w[by], sep = "\r")))]
      }
    }
  }

  # which bags (and records) the table is about
  fl <- filters[lengths(filters) > 0]
  note <- if (length(fl)) paste0("Only ", if (is.null(records)) "bags" else "bags and records", " with ",
                                 paste(vapply(names(fl), function(f) paste(tolower(if (f %in% names(cn$field_labels)) cn$field_labels[[f]] else f),
                                                                          paste(fl[[f]], collapse = " or ")), ""), collapse = "; "), ".")
          else NULL

  # codes to labels, and column names to show
  show <- function(col, v) {
    out <- v
    vl <- value_labels[[col]]
    if (!is.null(vl)) out <- ifelse(v %in% names(vl), unname(vl[v]), out)
    if (col == "RAWMATERIAL") out <- ifelse(v %in% names(cn$raw), unname(cn$raw[v]), out)
    if (col == "CATEGORY") {
      k <- match(v, cn$cats$code)
      out <- ifelse(is.na(k), v, ifelse(nzchar(cn$cats$group[k]), paste0(cn$cats$group[k], ", ", cn$cats$label[k]), cn$cats$label[k]))
    }
    out
  }
  name_of <- function(col) {
    if (col %in% names(labels)) return(unname(labels[col]))
    if (col %in% names(cn$field_labels)) return(unname(cn$field_labels[col]))
    switch(col, RAWMATERIAL = "Raw material", CATEGORY = "Category", RECORDING = "Recording", col)
  }
  # each column's values in order, for charts
  levels_of <- lapply(stats::setNames(by, by), function(b) show(b, unique(tab[[b]][order(rank_of(b, tab[[b]]))])))
  if (length(by)) across_lv <- levels_of[[length(by)]]
  for (b in by) tab[[b]] <- show(b, tab[[b]])

  if (layout == "cross" && length(by) >= 2) {
    across <- by[length(by)]; down <- by[-length(by)]
    lv <- unique(across_lv)
    key <- if (nrow(tab)) do.call(paste, c(tab[down], sep = "\r")) else character(0)
    rows <- tab[!duplicated(key), down, drop = FALSE]
    out <- rows
    for (l in lv) out[[l]] <- vapply(seq_len(nrow(rows)), function(i) {
      hit <- key == do.call(paste, c(rows[i, down, drop = FALSE], sep = "\r")) & tab[[across]] == l
      as.integer(sum(tab$Pieces[hit]))
    }, integer(1))
    out$Total <- if (length(lv)) as.integer(rowSums(out[, lv, drop = FALSE])) else integer(nrow(out))
    names(out)[seq_along(down)] <- vapply(down, name_of, "")
    if (total && nrow(out)) {
      tr <- out[1, , drop = FALSE]
      tr[1, seq_along(down)] <- ""; tr[1, 1] <- "Total"
      for (l in c(lv, "Total")) tr[[l]] <- as.integer(sum(out[[l]]))
      out <- rbind(out, tr)
    }
    rownames(out) <- NULL
    attr(out, "note") <- note
    return(out)
  }

  tab$Percent <- if (nrow(tab) && sum(tab$Pieces)) round(100 * tab$Pieces / sum(tab$Pieces), 1) else numeric(nrow(tab))
  if (!is.null(weight) && any(!is.na(weight))) tab$`Weight (g)` <- round(weight, 3)
  if (total && length(by) && nrow(tab)) {
    tr <- tab[1, , drop = FALSE]
    for (b in by) tr[[b]] <- ""
    tr[[by[1]]] <- "Total"; tr$Pieces <- as.integer(sum(tab$Pieces)); tr$Percent <- 100
    if ("Weight (g)" %in% names(tab)) tr$`Weight (g)` <- round(sum(tab$`Weight (g)`, na.rm = TRUE), 3)
    tab <- rbind(tab, tr)
  }
  names(tab)[seq_along(by)] <- vapply(by, name_of, "")
  rownames(tab) <- NULL
  attr(tab, "note") <- note
  attr(tab, "levels") <- stats::setNames(unname(levels_of), names(tab)[seq_along(by)])
  tab
}

# A bar chart of a counts table made with layout = "long" and total = FALSE:
# the first column along the bottom, the others as colours. percent = TRUE
# makes every bar 100%, to compare the proportions inside each bar.
counts_chart <- function(tab, percent = FALSE) {
  k <- match("Pieces", names(tab))
  if (is.na(k) || k < 2 || !nrow(tab)) stop("The table has nothing to chart: total it by one column or more.", call. = FALSE)
  by <- names(tab)[seq_len(k - 1)]
  lv <- attr(tab, "levels")
  d <- data.frame(x = tab[[by[1]]], Pieces = tab$Pieces, stringsAsFactors = FALSE)
  xl <- if (!is.null(lv[[by[1]]])) lv[[by[1]]] else unique(d$x)
  d$x <- factor(d$x, levels = c(xl, setdiff(unique(d$x), xl)))
  # The report's group colours (rs_palette) when they're there, so one change recolours every chart.
  pal <- get0("rs_palette", ifnotfound = c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647"))
  if (length(by) > 1) {
    d$fill <- do.call(paste, c(tab[by[-1]], sep = " / "))
    if (all(by[-1] %in% names(lv))) {
      combos <- expand.grid(rev(lv[by[-1]]), stringsAsFactors = FALSE)
      fl <- do.call(paste, c(rev(as.list(combos)), sep = " / "))
    } else fl <- unique(d$fill)
    fl <- c(intersect(fl, d$fill), setdiff(unique(d$fill), fl))
    d$fill <- factor(d$fill, levels = fl)
    cols <- stats::setNames(rep(c(pal, "#9e9e9e"), length.out = length(fl)), fl)
  } else { d$fill <- factor("all"); cols <- c(all = pal[1]) }
  n <- sum(tab$Pieces)
  note <- attr(tab, "note")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = Pieces, fill = fill)) +
    ggplot2::geom_col(width = 0.7, colour = NA, position = if (percent) "fill" else "stack") +
    ggplot2::scale_fill_manual(values = cols, name = if (length(by) > 1) paste(by[-1], collapse = " / ") else NULL,
                               guide = if (length(by) > 1) "legend" else "none") +
    ggplot2::labs(x = by[1], y = if (percent) "Percent of the bar" else "Pieces",
                  caption = paste0("n = ", format(n, big.mark = ","), " pieces", if (!is.null(note)) paste0(". ", note) else "")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(),
                   plot.caption = ggplot2::element_text(colour = "grey35", hjust = 0), plot.caption.position = "plot",
                   axis.title = ggplot2::element_text(colour = "grey25"),
                   axis.text.x = ggplot2::element_text(angle = if (nlevels(d$x) > 6) 35 else 0, hjust = if (nlevels(d$x) > 6) 1 else 0.5))
  if (percent) p + ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"))
  else p + ggplot2::scale_y_continuous(breaks = function(l) { b <- pretty(l); b[b == round(b)] })
}
