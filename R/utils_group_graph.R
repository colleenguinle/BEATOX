# Graph of the groups =======================================================
# Common drawing function of the graphs of the statistical modules
# (Univariate tests, Statistical models) and of the figure composer:
# individual values, mean (or model estimate) and confidence interval, or
# boxplot, and the significant differences (letters, stars, brackets).
#
#   group_graph_spec(...)  : what is drawn (data, estimates, annotations,
#                            default texts), built by each module
#   group_graph_draw(spec) : the graph, with the appearance of the graph
#                            editor (graph_style_complete())
#
# Annotations (spec$annotation):
#   list(type = "letters", labels = c(group = "a", ...))
#   list(type = "stars", labels = c(group = "**", reference = "", ...))
#   list(type = "brackets", pairs = data.frame(Group_1, Group_2, label))
#   list(type = "none")

#   data      : data frame with the columns Sample, Condition (factor of
#               the groups, in the order of the graph) and Value
#   estimates : data frame (one row per group) with the columns estimate,
#               lower and upper (mean or model estimate and its CI)
#   estimate_label : name of the estimate in the tooltips
group_graph_spec <- function(data, estimates, annotation = list(type = "none"),
                             title = "", subtitle = "", y_label = "", x_label = "Group",
                             estimate_label = "mean") {
  data$Condition <- droplevels(factor(data$Condition))
  list(
    data = data,
    levels = levels(data$Condition),
    estimates = estimates,
    annotation = annotation,
    title = title,
    subtitle = subtitle,
    y_label = y_label,
    x_label = x_label,
    estimate_label = estimate_label
  )
}

# Groups in the order chosen in the graph editor (style$group_order). With
# the letters in the order of the groups (annotation$order "groups"), the
# letters are renamed so that the first group on the left gets "a"; with
# the letters by decreasing mean (default), they are kept.
group_graph_reorder <- function(spec, order = NULL) {
  levs <- spec$levels
  if (is.null(order) || length(order) == 0) return(spec)
  new <- c(order[order %in% levs], setdiff(levs, order))
  if (identical(new, levs)) return(spec)
  spec$data$Condition <- factor(as.character(spec$data$Condition), levels = new)
  spec$estimates <- spec$estimates[match(new, levs), , drop = FALSE]
  spec$levels <- new
  ann <- spec$annotation
  if (identical(ann$type, "letters") && !identical(ann$order, "mean")) {
    lab <- ann$labels[new]
    map <- character(0)
    for (l in lab) {
      for (ch in strsplit(l, "")[[1]]) {
        if (!ch %in% names(map)) map[ch] <- letters[length(map) + 1]
      }
    }
    ann$labels <- vapply(lab, function(l) {
      paste(sort(unname(map[strsplit(l, "")[[1]]])), collapse = "")
    }, character(1))
    names(ann$labels) <- new
    spec$annotation <- ann
  }
  spec
}

# Highest point drawn for each group, and lowest value of the graph.
group_graph_extent <- function(spec, type, show_points) {
  d <- spec$data
  levs <- spec$levels
  max_by <- as.numeric(tapply(d$Value, d$Condition, max, na.rm = TRUE))
  min_all <- min(d$Value, na.rm = TRUE)
  if (type == "box") {
    list(top = max_by, low = min_all)
  } else {
    est <- spec$estimates
    top <- if (show_points) pmax(est$upper, max_by, na.rm = TRUE) else est$upper
    low <- min(c(est$lower, if (show_points) d$Value), na.rm = TRUE)
    list(top = top, low = low)
  }
}

# Limits of the Y axis (room above the groups for the annotations).
group_graph_ylim <- function(spec, type = "mean_ci", show_points = TRUE, style = list()) {
  st <- graph_style_complete(style)
  ext <- group_graph_extent(spec, type, show_points)
  top <- max(ext$top, na.rm = TRUE)
  low <- ext$low
  span <- top - min(0, low)
  if (!is.finite(span) || span <= 0) span <- abs(top) + 1
  ann <- spec$annotation
  room <- switch(
    ann$type,
    letters = 0.14,
    stars = 0.14,
    brackets = 0.1 * (max(1, nrow(ann$pairs)) + 0.8),
    0.04
  )
  lower <- if (isTRUE(st$y_zero) && low >= 0) 0 else low - 0.06 * span
  c(lower, top + span * (room + 0.03))
}

# Bottom margin needed by the names of the groups (in lines).
group_graph_label_lines <- function(levs, st) {
  width_lines <- max(nchar(levs)) * 0.5 * st$size_axis_text
  height_lines <- st$size_axis_text
  a <- st$x_angle * pi / 180
  if (st$x_angle == 0) height_lines else width_lines * sin(a) + height_lines * cos(a)
}

#   type          : "mean_ci" (mean or model estimate and CI) or "box"
#   title, subtitle, x_label, y_label : NULL or "" for the default texts
#   show_subtitle : FALSE to hide the subtitle
#   show_x_title  : FALSE to hide the X-axis title
#   ylim          : limits of the Y axis (NULL: automatic)
#   limits_only   : TRUE to return the automatic limits without drawing
#   literal_texts : TRUE to use the texts as given ("" = no text)
#   scale         : factor of all the sizes (figures of several panels)
# Returns a beatox_plot() (ggplot2 graph and tooltips).
group_graph_draw <- function(spec, type = "mean_ci", show_points = TRUE, style = list(),
                             title = NULL, subtitle = NULL, x_label = NULL, y_label = NULL,
                             show_subtitle = TRUE, show_x_title = TRUE, ylim = NULL,
                             limits_only = FALSE, literal_texts = FALSE, scale = 1) {
  st <- graph_style_complete(style)
  if (type != "box") type <- "mean_ci"
  spec <- group_graph_reorder(spec, st$group_order)
  auto_lim <- group_graph_ylim(spec, type, show_points, st)
  if (isTRUE(limits_only)) return(auto_lim)
  y_lim <- if (is.null(ylim)) auto_lim else ylim
  f <- scale

  d <- spec$data
  levs <- spec$levels
  k <- length(levs)
  d$x <- as.integer(d$Condition)
  d$xj <- d$x + stats_with_seed(1, stats::runif(nrow(d), -st$jitter, st$jitter))
  pal <- stats_cols(levs, st$colours)
  darks <- stats::setNames(pal$dark, levs)

  # texts: default text when empty, or (literal_texts) the text given,
  # an empty text drawing nothing
  txt <- function(x, default) {
    if (isTRUE(literal_texts)) {
      if (is.null(x) || length(x) == 0 || is.na(x[1])) "" else trimws(as.character(x[1]))
    } else {
      graph_text(x, default)
    }
  }
  main_txt <- txt(title, spec$title)
  sub_txt <- if (isTRUE(show_subtitle)) txt(subtitle, spec$subtitle) else ""
  x_txt <- if (isTRUE(show_x_title)) txt(x_label, spec$x_label) else ""
  y_txt <- txt(y_label, spec$y_label)

  p <- ggplot2::ggplot()

  # boxes
  if (type == "box") {
    p <- p + ggplot2::geom_boxplot(
      data = d, ggplot2::aes(x = x, y = Value, group = Condition, fill = Condition, colour = Condition),
      width = st$box_width, linewidth = gg_lw(2, f), outlier.shape = if (show_points) NA else 19,
      outlier.size = gg_point(st$size_points, f)
    )
  }

  # individual values (biological replicates)
  if (show_points) {
    p <- p + ggplot2::geom_point(
      data = d, ggplot2::aes(x = xj, y = Value, fill = Condition, colour = Condition),
      shape = st$point_shape, size = gg_point(st$size_points, f), alpha = st$point_alpha, stroke = 0.7 * f
    )
  }

  # mean (or model estimate) and confidence interval
  est <- spec$estimates
  est$x <- seq_len(k)
  est$Condition <- factor(levs, levels = levs)
  if (type == "mean_ci") {
    p <- p +
      ggplot2::geom_errorbar(
        data = est, ggplot2::aes(x = x, ymin = lower, ymax = upper, colour = Condition),
        width = 0.34, linewidth = gg_lw(st$line_lwd, f)
      ) +
      ggplot2::geom_point(
        data = est, ggplot2::aes(x = x, y = estimate), fill = unname(darks[levs]), colour = "white",
        shape = st$point_shape, size = gg_point(st$size_mean, f) * 0.85, stroke = 1.2 * f
      )
  }

  # significant differences
  ext <- group_graph_extent(spec, type, show_points)
  span <- diff(y_lim)
  off <- 0.03 * span
  ann <- spec$annotation
  if (ann$type %in% c("letters", "stars")) {
    lab <- ann$labels[levs]
    lab[is.na(lab)] <- ""
    at <- data.frame(x = seq_len(k), y = ext$top + off, label = unname(lab))
    at <- at[nzchar(at$label), , drop = FALSE]
    if (nrow(at) > 0) {
      p <- p + ggplot2::geom_text(data = at, ggplot2::aes(x = x, y = y, label = label), vjust = 0,
                                  size = gg_geom_text(st$size_annot, f), colour = st$col_annot, family = st$font)
    }
  } else if (ann$type == "brackets" && nrow(ann$pairs) > 0) {
    pairs <- ann$pairs
    width <- abs(match(pairs$Group_2, levs) - match(pairs$Group_1, levs))
    pairs <- pairs[order(width), , drop = FALSE]
    step <- 0.085 * span
    base <- max(ext$top, na.rm = TRUE)
    br <- data.frame(
      x1 = match(pairs$Group_1, levs), x2 = match(pairs$Group_2, levs),
      y = base + step * seq_len(nrow(pairs)), label = pairs$label
    )
    tick <- step * 0.3
    p <- p +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x2, y = y, yend = y),
                            linewidth = gg_lw(2, f), colour = st$col_annot) +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x1, y = y, yend = y - tick),
                            linewidth = gg_lw(2, f), colour = st$col_annot) +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x2, xend = x2, y = y, yend = y - tick),
                            linewidth = gg_lw(2, f), colour = st$col_annot) +
      ggplot2::geom_text(data = br, ggplot2::aes(x = (x1 + x2) / 2, y = y + step * 0.12, label = label),
                         vjust = 0, size = gg_geom_text(st$size_annot, f), colour = st$col_annot, family = st$font)
  }

  p <- p +
    gg_group_scales(levs, st) +
    ggplot2::scale_x_continuous(breaks = seq_len(k), labels = levs) +
    ggplot2::coord_cartesian(xlim = c(0.4, k + 0.6), ylim = y_lim, expand = FALSE, clip = "off") +
    ggplot2::labs(title = gg_title(main_txt), subtitle = gg_title(sub_txt), x = gg_title(x_txt), y = gg_title(y_txt)) +
    beatox_theme(st, f)
  if (!nzchar(x_txt)) p <- p + ggplot2::theme(axis.title.x = ggplot2::element_blank())

  hv <- if (show_points) {
    hover_df(d$xj, d$Value, paste0(
      "Sample ", d$Sample, " (", d$Condition,
      if ("Tank" %in% names(d)) paste0(", tank ", d$Tank) else "",
      ")\nValue: ", signif(d$Value, 4)
    ))
  }
  if (type == "mean_ci") {
    hv <- rbind(hv, hover_df(est$x, est$estimate, paste0(
      levs, ": ", spec$estimate_label, " ", signif(est$estimate, 4),
      "\nCI: ", signif(est$lower, 4), " - ", signif(est$upper, 4)
    )))
  }
  beatox_plot(p, hv)
}

# Annotations from the pairwise comparisons of a module.
#   pairwise    : data frame with Group_1, Group_2, Significance (stars)
#                 and `Significant difference` ("Yes" / "No")
#   comparisons : "all" or "reference"
#   show        : FALSE when the differences are hidden (option of the
#                 module, or global test not significant)
group_graph_annotation <- function(levs, pairwise, comparisons, reference = NULL, show = TRUE,
                                   means = NULL, letter_order = "mean") {
  k <- length(levs)
  sig <- pairwise[pairwise$`Significant difference` == "Yes", , drop = FALSE]
  if (!isTRUE(show)) sig <- sig[0, , drop = FALSE]
  if (k == 2) {
    lab <- if (isTRUE(show)) pairwise$Significance[1] else "ns"
    return(list(type = "brackets", pairs = data.frame(
      Group_1 = pairwise$Group_1[1], Group_2 = pairwise$Group_2[1], label = lab, stringsAsFactors = FALSE
    )))
  }
  if (identical(comparisons, "reference")) {
    lab <- stats::setNames(rep("", k), levs)
    lab[pairwise$Group_2] <- if (isTRUE(show)) pairwise$Significance else "ns"
    # the reference may be stored as Group_2 when compared the other way
    if (!is.null(reference)) lab[reference] <- ""
    return(list(type = "stars", labels = lab, reference = reference))
  }
  list(type = "letters", labels = uni_letters(levs, sig, means = means, order = letter_order),
       order = letter_order)
}
