`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

cns_theme_base <- function(base_size = 13, preview = FALSE) {
  ggplot2::theme_minimal(base_size = base_size, base_family = sci_gg_family()) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", colour = "#153042", size = if (preview) base_size * 1.55 else base_size * 1.65, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(colour = "#667C8A", size = if (preview) base_size * 0.95 else base_size, margin = ggplot2::margin(b = 10)),
      axis.title = ggplot2::element_text(face = "bold", colour = "#18303F"),
      axis.text = ggplot2::element_text(colour = "#314A59"),
      panel.grid.major = ggplot2::element_line(colour = "#DDE7EF", linewidth = 0.55),
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.key = ggplot2::element_rect(fill = "white", colour = NA),
      legend.title = ggplot2::element_blank(),
      legend.position = "top",
      strip.background = ggplot2::element_rect(fill = "#F4F8FC", colour = "#D8E4EE"),
      strip.text = ggplot2::element_text(face = "bold", colour = "#18303F"),
      plot.margin = if (preview) ggplot2::margin(16, 18, 18, 18) else ggplot2::margin(24, 28, 22, 24)
    )
}

cns_cols <- function(style = list()) {
  st <- resolve_style(style)
  th <- sci_theme(st$theme)
  list(
    a = pick_col(st$color_a, th$teal),
    b = pick_col(st$color_b, th$coral),
    navy = th$navy,
    ink = th$ink,
    muted = th$muted,
    gold = "#E7A53B",
    lilac = "#7A77C8",
    green_fill = scales::alpha(pick_col(st$color_a, th$teal), 0.18),
    red_fill = scales::alpha(pick_col(st$color_b, th$coral), 0.18)
  )
}

safe_title <- function(style, default) if (!is.null(style$title) && nzchar(style$title)) style$title else default

extract_or_table <- function(tab) {
  ci_col <- grep("OR", names(tab), value = TRUE)[1]
  if (is.na(ci_col)) return(NULL)
  nums <- extract_or_ci(tab[[ci_col]])
  cbind(tab, nums)
}

# 1) 样本筛选流程图：全新 grid 逻辑
draw_flow_plot <- function(result, preview = FALSE, style = list()) {
  st <- resolve_style(style)
  cols <- cns_cols(style)
  d <- result$flow
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("未生成筛选流程图", c("没有可用的流程数据。"))
    return(invisible(NULL))
  }
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = sci_font())))
  on.exit(grid::popViewport(), add = TRUE)
  grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))

  # 更高的默认画布下，整体向下留白并拉宽横向流程框，避免标题/步骤/样本量重叠
  grid::grid.roundrect(
    x = 0.5, y = 0.50, width = 0.92, height = 0.86,
    r = grid::unit(16, "pt"),
    gp = grid::gpar(fill = "#FBFCFE", col = "#DCE8F0", lwd = 1.1)
  )
  grid::grid.text(
    safe_title(st, "Figure 1. NHANES participant flow"),
    x = 0.10, y = 0.905, just = "left",
    gp = grid::gpar(col = cols$ink, fontsize = if (preview) 10.8 else 13.2, fontface = "bold")
  )
  grid::grid.text(
    "Merged source files → eligibility screening → analytic cohort",
    x = 0.10, y = 0.875, just = "left",
    gp = grid::gpar(col = cols$muted, fontsize = if (preview) 6.8 else 8.2)
  )

  y_seq <- seq(0.765, 0.265, length.out = nrow(d))
  fill_seq <- c("#EFF8F5", "#F3F6FF", "#FFF6EE", "#EFF8F4")
  border_seq <- c("#68B0A1", "#9FB0E8", "#E89152", "#67B59A")
  for (i in seq_len(nrow(d))) {
    y <- y_seq[i]
    fill_i <- fill_seq[(i - 1) %% length(fill_seq) + 1]
    border_i <- border_seq[(i - 1) %% length(border_seq) + 1]

    grid::grid.roundrect(
      x = 0.50, y = y, width = 0.82, height = 0.105,
      r = grid::unit(12, "pt"),
      gp = grid::gpar(fill = fill_i, col = border_i, lwd = 1.35)
    )
    grid::grid.circle(
      x = 0.125, y = y, r = 0.018,
      gp = grid::gpar(fill = "#FFFFFF", col = border_i, lwd = 1.2)
    )
    grid::grid.text(
      sprintf("%02d", i), x = 0.125, y = y,
      gp = grid::gpar(col = "#D75E2F", fontsize = if (preview) 7.3 else 8.7, fontface = "bold")
    )

    # 左侧文字分两层：步骤标题和 N，N 下移，彻底避开黑体标题
    step_label <- short_label(d$步骤[i], if (preview) 9 else 11)
    grid::grid.text(
      step_label, x = 0.17, y = y + 0.024, just = "left",
      gp = grid::gpar(col = cols$ink, fontsize = if (preview) 7.6 else 9.1, fontface = "bold", lineheight = 0.82)
    )
    grid::grid.text(
      paste0("N = ", fmt_int(d$N[i])), x = 0.17, y = y - 0.035, just = "left",
      gp = grid::gpar(col = "#D75E2F", fontsize = if (preview) 7.3 else 8.7, fontface = "bold")
    )

    # 右侧说明与排除原因独立分区，避免压到左侧标题和样本量
    grid::grid.text(
      short_label(d$说明[i], if (preview) 22 else 30), x = 0.42, y = y + 0.018, just = "left",
      gp = grid::gpar(col = "#4D6674", fontsize = if (preview) 6.1 else 7.4, lineheight = 0.96)
    )
    if (nzchar(d$排除[i])) {
      grid::grid.roundrect(
        x = 0.70, y = y - 0.028, width = 0.28, height = 0.022,
        r = grid::unit(6, "pt"),
        gp = grid::gpar(fill = "#FFF8F1", col = "#E9CDB6", lwd = 0.7)
      )
      grid::grid.text(
        short_label(d$排除[i], if (preview) 22 else 30), x = 0.57, y = y - 0.028, just = "left",
        gp = grid::gpar(col = "#A55E2D", fontsize = if (preview) 5.4 else 6.5)
      )
    }
    if (i < nrow(d)) {
      grid::grid.segments(
        x0 = 0.50, y0 = y - 0.065, x1 = 0.50, y1 = y_seq[i + 1] + 0.065,
        arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
        gp = grid::gpar(col = "#85A79C", lwd = 1.1)
      )
    }
  }
}

draw_model_ladder_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style)
  cols <- cns_cols(style)
  d <- result$model$plot_data
  if (is.null(d) || !nrow(d)) return(invisible(NULL))
  d <- d[is.finite(d$or) & is.finite(d$low) & is.finite(d$high), ]
  if (!nrow(d)) return(invisible(NULL))
  model_names <- c("M1 未校正", "M2 人口学调整", "M3 完全调整")
  d$label <- factor(head(model_names, nrow(d)), levels = rev(head(model_names, nrow(d))))
  d$or_lab <- sprintf("%.2f (%.2f–%.2f)", d$or, d$low, d$high)
  d$shape_grp <- c("m1", "m2", "m3")[seq_len(nrow(d))]
  xr <- range(c(1, d$low, d$high), na.rm = TRUE)
  span <- max(0.02, diff(xr))
  xmin <- max(0.95, xr[1] - span * 2.8)
  xmax <- xr[2] + span * 6.5
  p <- ggplot2::ggplot(d, ggplot2::aes(y = label, x = or)) +
    ggplot2::geom_vline(xintercept = 1, colour = cols$navy, linewidth = 0.8, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = label), linewidth = 2.1 * st$line_width, colour = "#8396A8", lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(shape = shape_grp, fill = shape_grp), size = (if (preview) 4.4 else 5.2) * st$point_size, colour = "white", stroke = 1.0) +
    ggplot2::geom_text(ggplot2::aes(x = xmax, label = or_lab), hjust = 1, size = if (preview) 3.1 else 3.8, colour = cols$ink, fontface = "bold") +
    ggplot2::scale_shape_manual(values = c(m1 = 22, m2 = 21, m3 = 23)) +
    ggplot2::scale_fill_manual(values = c(m1 = cols$a, m2 = cols$b, m3 = cols$lilac)) +
    ggplot2::scale_x_continuous(limits = c(xmin, xmax), breaks = pretty(c(xmin, xr[2] + span), n = 4), labels = scales::label_number(accuracy = 0.01), expand = c(0, 0)) +
    ggplot2::labs(title = safe_title(st, if (preview) "逐步校正森林图" else "Stepwise adjusted model forest plot"), subtitle = if (preview) "三种校正模型的效应值与 95% CI。" else NULL, x = "Odds ratio (95% CI)", y = NULL) +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(legend.position = "none", axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}
 draw_rcs_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style)
  cols <- cns_cols(style)
  rcs <- result$rcs
  if (is.null(rcs) || !isTRUE(rcs$ok) || is.null(rcs$data) || !nrow(rcs$data)) {
    draw_plot_message("未生成 RCS 图", c("当前数据不满足样条分析条件。"))
    return(invisible(NULL))
  }
  d <- rcs$data
  clean <- result$clean
  refx <- rcs$reference %||% stats::median(d$x)
  ymax <- max(d$high, na.rm = TRUE) * 1.05
  xmin <- min(d$x, na.rm = TRUE)
  xmax <- max(d$x, na.rm = TRUE)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = or)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low, ymax = high), fill = scales::alpha(cols$b, 0.16), colour = NA) +
    ggplot2::geom_line(colour = cols$b, linewidth = 1.75 * st$line_width, lineend = "round") +
    ggplot2::geom_hline(yintercept = 1, linetype = "22", linewidth = 0.8, colour = cols$navy) +
    ggplot2::geom_vline(xintercept = refx, linetype = "dotted", linewidth = 0.7, colour = "#A5B4C5") +
    ggplot2::annotate("point", x = refx, y = 1, size = if (preview) 3.8 else 4.6, shape = 21, fill = cols$navy, colour = "white") +
    ggplot2::annotate("label", x = refx, y = min(ymax, 1.35), label = "Reference", fill = "#FFFFFF", colour = cols$navy, label.size = 0.25, size = if (preview) 2.6 else 3.1) +
    ggplot2::annotate("segment", x = xmin, xend = xmax * 1.01, y = 0.4, yend = 0.4, arrow = grid::arrow(type = "closed", length = grid::unit(5, "pt")), colour = "#203040", linewidth = 0.65) +
    ggplot2::annotate("segment", x = xmin, xend = xmin, y = 0.4, yend = ymax * 1.02, arrow = grid::arrow(type = "closed", length = grid::unit(5, "pt")), colour = "#203040", linewidth = 0.65) +
    ggplot2::labs(title = safe_title(st, "RCS 曲线"), subtitle = paste0(clean$exposure_label, "  |  P non-linearity = ", fmt_num(rcs$p_non_linear, 3)), x = clean$exposure_label, y = "Odds ratio (95% CI)") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.08))) +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(axis.line = ggplot2::element_blank())
  print(p)
 }
 draw_forest_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style)
  cols <- cns_cols(style)
  d <- result$forest
  if (is.null(d) || !nrow(d)) return(invisible(NULL))
  d <- d[is.finite(d$OR) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (!nrow(d)) return(invisible(NULL))
  d$grp_txt <- short_label(d$亚组, if (preview) 20 else 28)
  d$grp <- factor(d$grp_txt, levels = rev(d$grp_txt))
  d$is_overall <- grepl("Overall|总体", d$亚组, ignore.case = TRUE)
  d$lab <- sprintf("%.2f (%.2f–%.2f)", d$OR, d$low, d$high)
  xmin <- max(0.35, min(c(1, d$low), na.rm = TRUE) / 1.5)
  xmax <- max(1.8, max(d$high, na.rm = TRUE) * 2.0)
  p <- ggplot2::ggplot(d, ggplot2::aes(y = grp, x = OR)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "22", linewidth = 0.85, colour = cols$navy) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = grp), colour = "#7E93A6", linewidth = 1.35 * st$line_width) +
    ggplot2::geom_point(data = subset(d, !is_overall), shape = 22, size = (if (preview) 4.8 else 5.7) * st$point_size, fill = cols$a, colour = "white", stroke = 0.9) +
    ggplot2::geom_point(data = subset(d, is_overall), shape = 23, size = (if (preview) 5.4 else 6.3) * st$point_size, fill = cols$b, colour = "white", stroke = 0.9) +
    ggplot2::geom_text(ggplot2::aes(x = xmax * 0.97, label = lab), hjust = 1, size = if (preview) 3.0 else 3.5, colour = cols$ink, fontface = "bold") +
    ggplot2::scale_x_log10(limits = c(xmin, xmax), breaks = sci_or_breaks(c(xmin, xmax)), labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::labs(title = safe_title(st, "亚组森林图"), subtitle = NULL, x = "Odds ratio (95% CI), log scale", y = NULL) +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(legend.position = "none", axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
 }
draw_sensitivity_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style)
  cols <- cns_cols(style)
  d <- extract_or_table(result$sensitivity)
  if (is.null(d) || !nrow(d)) return(invisible(NULL))
  scheme_col <- grep("方案|敏感", names(d), value = TRUE)[1] %||% names(d)[1]
  d <- d[is.finite(d$or) & is.finite(d$low) & is.finite(d$high), ]
  if (!nrow(d)) return(invisible(NULL))
  d$scheme <- factor(short_label(d[[scheme_col]], if (preview) 18 else 24), levels = rev(short_label(d[[scheme_col]], if (preview) 18 else 24)))
  d$lab <- sprintf("%.2f (%.2f–%.2f)", d$or, d$low, d$high)
  xr <- range(c(1, d$low, d$high), na.rm = TRUE)
  span <- max(0.02, diff(xr))
  xmin <- max(0.95, xr[1] - span * 2.8)
  xmax <- xr[2] + span * 6.5
  d$is_main <- seq_len(nrow(d)) == 1
  p <- ggplot2::ggplot(d, ggplot2::aes(y = scheme, x = or)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "22", linewidth = 0.8, colour = cols$navy) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = scheme), colour = "#8396A8", linewidth = 2.0 * st$line_width, lineend = "round") +
    ggplot2::geom_point(data = subset(d, !is_main), shape = 22, size = (if (preview) 4.3 else 5.1) * st$point_size, fill = cols$a, colour = "white", stroke = 1.0) +
    ggplot2::geom_point(data = subset(d, is_main), shape = 23, size = (if (preview) 4.8 else 5.6) * st$point_size, fill = cols$b, colour = "white", stroke = 1.0) +
    ggplot2::geom_text(ggplot2::aes(x = xmax, label = lab), hjust = 1, size = if (preview) 3.0 else 3.6, colour = cols$ink, fontface = "bold") +
    ggplot2::scale_x_continuous(limits = c(xmin, xmax), breaks = pretty(c(xmin, xr[2] + span), n = 4), labels = scales::label_number(accuracy = 0.01), expand = c(0, 0)) +
    ggplot2::labs(title = safe_title(st, if (preview) "稳健性分析森林图" else "Sensitivity analysis forest plot"), subtitle = if (preview) "不同建模与数据清洗策略下的效应估计。" else NULL, x = "Odds ratio (95% CI)", y = NULL) +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(legend.position = "none", axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

# 9) 协变量平衡图：暴露高低组之间的标准化差异 Love plot
draw_balance_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style); cols <- cns_cols(style)
  d0 <- result$clean$analysis
  covars <- result$clean$model_covars %||% character(0)
  covars <- covars[covars %in% names(d0)]
  if (!length(covars) || !"exposure_group" %in% names(d0)) {
    draw_plot_message("未生成协变量平衡图", c("当前分析中没有可用协变量或暴露分组。")); return(invisible(NULL))
  }
  g <- as.character(d0$exposure_group)
  keep <- !is.na(g)
  d0 <- d0[keep, , drop = FALSE]; g <- g[keep]
  lev <- unique(g)
  if (length(lev) < 2) { draw_plot_message("未生成协变量平衡图", c("暴露分组不足两组。")); return(invisible(NULL)) }
  g1 <- lev[1]; g2 <- lev[length(lev)]
  smd_one <- function(v) {
    x <- d0[[v]]
    if (is.numeric(x)) {
      a <- x[g == g1]; b <- x[g == g2]
      m1 <- mean(a, na.rm = TRUE); m2 <- mean(b, na.rm = TRUE)
      s <- sqrt((stats::var(a, na.rm = TRUE) + stats::var(b, na.rm = TRUE))/2)
      if (!is.finite(s) || s <= 0) return(NA_real_)
      abs(m2 - m1)/s
    } else {
      tab <- table(g, x, useNA = "no")
      if (nrow(tab) < 2 || ncol(tab) < 1) return(NA_real_)
      pr <- prop.table(tab, 1)
      max(abs(pr[1,] - pr[nrow(pr),]), na.rm = TRUE)
    }
  }
  vals <- vapply(covars, smd_one, numeric(1))
  dd <- data.frame(variable = covars, smd = vals, stringsAsFactors = FALSE)
  dd <- dd[is.finite(dd$smd), , drop = FALSE]
  if (!nrow(dd)) { draw_plot_message("未生成协变量平衡图", c("协变量标准化差异无法计算。")); return(invisible(NULL)) }
  dd <- dd[order(dd$smd, decreasing = TRUE), , drop = FALSE]
  dd <- head(dd, if (preview) 12 else 18)
  lab <- short_label(dd$variable, 24)
  dd$variable <- factor(lab, levels = rev(lab))
  p <- ggplot2::ggplot(dd, ggplot2::aes(x = smd, y = variable)) +
    ggplot2::geom_vline(xintercept = 0.10, linetype = "22", linewidth = .75, colour = cols$b) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = smd, yend = variable), linewidth = 3.0, colour = scales::alpha(cols$a, .26), lineend = "round") +
    ggplot2::geom_point(size = (if (preview) 4.0 else 4.8) * st$point_size, shape = 21, fill = cols$a, colour = "white", stroke = .9) +
    ggplot2::scale_x_continuous(labels = scales::label_number(accuracy = .01), expand = ggplot2::expansion(mult = c(.02,.10))) +
    ggplot2::labs(title = safe_title(st, "协变量平衡图"), subtitle = "标准化差异；虚线为 0.10 参考阈值。", x = "Absolute standardized difference", y = NULL) +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"), legend.position = "none")
  print(p)
}

# 10) NHANES 抽样权重分布图：展示权重长尾与结局组差异
draw_weight_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style); cols <- cns_cols(style)
  d <- result$clean$analysis
  if (!"weight" %in% names(d)) { draw_plot_message("未生成权重分布图", c("当前数据没有抽样权重变量。")); return(invisible(NULL)) }
  d <- d[is.finite(d$weight) & d$weight > 0, , drop = FALSE]
  if (!nrow(d)) { draw_plot_message("未生成权重分布图", c("抽样权重没有有效数值。")); return(invisible(NULL)) }
  d$group <- if ("outcome" %in% names(d)) factor(ifelse(d$outcome == 1, "结局发生", "未发生"), levels = c("未发生","结局发生")) else factor("总体")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = weight, colour = group, fill = group)) +
    ggplot2::geom_density(alpha = pick_val(st$alpha, .25), linewidth = 1.25 * st$line_width, adjust = 1.05) +
    ggplot2::scale_x_log10(labels = scales::label_number()) +
    ggplot2::scale_colour_manual(values = c("未发生" = cols$a, "结局发生" = cols$b, "总体" = cols$a)) +
    ggplot2::scale_fill_manual(values = c("未发生" = cols$green_fill, "结局发生" = cols$red_fill, "总体" = cols$green_fill)) +
    ggplot2::labs(title = safe_title(st, "抽样权重分布图"), subtitle = "对数坐标展示 NHANES 权重分布与长尾。", x = "Survey weight, log scale", y = "Density") +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(legend.position = "top")
  print(p)
}

# 11) 暴露分层趋势图：暴露分位组与结局发生比例
draw_trend_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) return(invisible(NULL))
  st <- resolve_style(style); cols <- cns_cols(style)
  d <- result$clean$analysis
  if (!all(c("exposure_cont", "outcome") %in% names(d))) { draw_plot_message("未生成趋势图", c("需要连续暴露变量和二分类结局。")); return(invisible(NULL)) }
  d <- d[is.finite(d$exposure_cont) & !is.na(d$outcome), , drop = FALSE]
  if (nrow(d) < 30) { draw_plot_message("未生成趋势图", c("有效样本量不足。")); return(invisible(NULL)) }
  qs <- unique(stats::quantile(d$exposure_cont, probs = seq(0, 1, length.out = 6), na.rm = TRUE))
  if (length(qs) < 3) { draw_plot_message("未生成趋势图", c("暴露变量可分层取值过少。")); return(invisible(NULL)) }
  d$bin <- cut(d$exposure_cont, breaks = qs, include.lowest = TRUE, labels = paste0("Q", seq_len(length(qs)-1)))
  if (!"weight" %in% names(d) || all(!is.finite(d$weight))) d$weight <- 1
  agg <- do.call(rbind, lapply(split(d, d$bin), function(z) {
    w <- z$weight; y <- z$outcome
    pp <- sum(w*y, na.rm = TRUE)/sum(w, na.rm = TRUE)
    n <- sum(!is.na(y)); se <- sqrt(pmax(pp*(1-pp)/pmax(n,1), 0))
    data.frame(bin = as.character(z$bin[1]), x = mean(z$exposure_cont, na.rm = TRUE), p = pp, low = pmax(0, pp - 1.96*se), high = pmin(1, pp + 1.96*se), n = n)
  }))
  agg$bin <- factor(agg$bin, levels = paste0("Q", seq_len(length(qs)-1)))
  p <- ggplot2::ggplot(agg, ggplot2::aes(x = bin, y = p, group = 1)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low, ymax = high, group = 1), fill = scales::alpha(cols$a, .18), colour = NA) +
    ggplot2::geom_line(colour = cols$a, linewidth = 1.35 * st$line_width) +
    ggplot2::geom_point(size = (if (preview) 4.2 else 5.0) * st$point_size, shape = 21, fill = cols$b, colour = "white", stroke = .9) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), expand = ggplot2::expansion(mult = c(.02,.10))) +
    ggplot2::labs(title = safe_title(st, "暴露分层趋势图"), subtitle = "按暴露五分位分层的加权结局发生比例。", x = result$clean$exposure_label, y = "Weighted outcome prevalence") +
    cns_theme_base(if (preview) 11 else 13.5, preview = preview) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(face = "bold"), legend.position = "none")
  print(p)
}
