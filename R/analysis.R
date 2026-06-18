safe_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

safe_quantile <- function(x, probs = 0.75) {
  x <- safe_numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) return(rep(NA_real_, length(probs)))
  as.numeric(stats::quantile(x, probs, na.rm = TRUE, names = FALSE))
}

weighted_mean <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

weighted_sd <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (sum(ok) < 2) return(NA_real_)
  mu <- weighted_mean(x[ok], w[ok])
  sqrt(sum(w[ok] * (x[ok] - mu)^2) / sum(w[ok]))
}

weighted_prop <- function(x, w) {
  ok <- !is.na(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum((x[ok] == 1) * w[ok]) / sum(w[ok])
}

weighted_se_prop <- function(x, w) {
  ok <- !is.na(x) & is.finite(w) & w > 0
  if (sum(ok) < 2) return(NA_real_)
  p <- weighted_prop(x[ok], w[ok])
  n_eff <- (sum(w[ok])^2) / sum(w[ok]^2)
  sqrt(p * (1 - p) / n_eff)
}

as_yes_no <- function(x) {
  if (is.null(x)) return(rep(NA_integer_, 0))
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_integer_, length(raw))
  out[raw %in% c("yes", "y", "true", "是", "有", "阳性", "1") | num == 1] <- 1
  out[raw %in% c("no", "n", "false", "否", "无", "阴性", "0", "2") | num == 2] <- 0
  out[num %in% c(7, 9, 77, 99, 777, 999)] <- NA_integer_
  out
}

as_sex <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_character_, length(raw))
  out[raw %in% c("male", "m", "男", "男性") | num == 1] <- "男性"
  out[raw %in% c("female", "f", "女", "女性") | num == 2] <- "女性"
  factor(out, levels = c("男性", "女性"))
}

pull_mapped <- function(data, mapping, key) {
  col <- mapping[[key]] %||% ""
  if (!nzchar(col) || !(col %in% names(data))) return(rep(NA, nrow(data)))
  data[[col]]
}

mean_mapped_numeric <- function(data, mapping, keys) {
  mat <- lapply(keys, function(key) safe_numeric(pull_mapped(data, mapping, key)))
  mat <- do.call(cbind, mat)
  out <- rowMeans(mat, na.rm = TRUE)
  out[is.nan(out)] <- NA_real_
  out
}

exposure_definition <- function(cleaned, exposure_type) {
  if (identical(exposure_type, "uric_acid")) {
    x <- cleaned$uric_acid
    cut <- safe_quantile(x)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "血清尿酸（LBXSUA）",
      group_label = paste0("高尿酸组（>=P75，约 ", fmt_num(cut, 1), " mg/dL）"),
      ref_label = "较低尿酸组（<P75）",
      unit = "每升高 1 mg/dL",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "bmi")) {
    x <- cleaned$bmi
    cut <- safe_quantile(x)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "BMI",
      group_label = paste0("高 BMI 组（>=P75，约 ", fmt_num(cut, 1), " kg/m2）"),
      ref_label = "较低 BMI 组（<P75）",
      unit = "每升高 1 kg/m2",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "hba1c")) {
    x <- cleaned$hba1c
    cut <- safe_quantile(x)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "糖化血红蛋白（HbA1c）",
      group_label = paste0("高 HbA1c 组（>=P75，约 ", fmt_num(cut, 1), "%）"),
      ref_label = "较低 HbA1c 组（<P75）",
      unit = "每升高 1%",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "obesity")) {
    x <- ifelse(!is.na(cleaned$bmi), ifelse(cleaned$bmi >= 30, 1, 0), NA)
    return(list(
      value = x,
      group = x,
      label = "肥胖（BMI >= 30 kg/m2）",
      group_label = "肥胖组",
      ref_label = "非肥胖组",
      unit = "肥胖 vs 非肥胖",
      continuous = FALSE
    ))
  }
  if (identical(exposure_type, "smoking")) {
    x <- cleaned$smoker
    return(list(
      value = x,
      group = x,
      label = "曾吸烟（至少 100 支）",
      group_label = "曾吸烟组",
      ref_label = "未吸烟组",
      unit = "曾吸烟 vs 未吸烟",
      continuous = FALSE
    ))
  }
  x <- ifelse(!is.na(cleaned$active), ifelse(cleaned$active == 1, 0, 1), NA)
  list(
    value = x,
    group = x,
    label = "体力活动不足",
    group_label = "体力活动不足组",
    ref_label = "活动较充分组",
    unit = "活动不足 vs 参照",
    continuous = FALSE
  )
}

outcome_definition <- function(cleaned, outcome_type) {
  hypertension_140 <- ifelse(
    (!is.na(cleaned$sbp) & cleaned$sbp >= 140) |
      (!is.na(cleaned$dbp) & cleaned$dbp >= 90) |
      (!is.na(cleaned$self_hbp) & cleaned$self_hbp == 1) |
      (!is.na(cleaned$hbp_med) & cleaned$hbp_med == 1),
    1,
    ifelse(is.na(cleaned$sbp) & is.na(cleaned$dbp) & is.na(cleaned$self_hbp) & is.na(cleaned$hbp_med), NA, 0)
  )
  hypertension_130 <- ifelse(
    (!is.na(cleaned$sbp) & cleaned$sbp >= 130) |
      (!is.na(cleaned$dbp) & cleaned$dbp >= 80) |
      (!is.na(cleaned$self_hbp) & cleaned$self_hbp == 1) |
      (!is.na(cleaned$hbp_med) & cleaned$hbp_med == 1),
    1,
    ifelse(is.na(cleaned$sbp) & is.na(cleaned$dbp) & is.na(cleaned$self_hbp) & is.na(cleaned$hbp_med), NA, 0)
  )
  diabetes <- ifelse(
    (!is.na(cleaned$hba1c) & cleaned$hba1c >= 6.5) |
      (!is.na(cleaned$glucose) & cleaned$glucose >= 126) |
      (!is.na(cleaned$diabetes_self) & cleaned$diabetes_self == 1),
    1,
    ifelse(is.na(cleaned$hba1c) & is.na(cleaned$glucose) & is.na(cleaned$diabetes_self), NA, 0)
  )
  dysglycemia <- ifelse(
    (!is.na(cleaned$hba1c) & cleaned$hba1c >= 5.7) |
      (!is.na(cleaned$glucose) & cleaned$glucose >= 100) |
      (!is.na(cleaned$diabetes_self) & cleaned$diabetes_self == 1),
    1,
    ifelse(is.na(cleaned$hba1c) & is.na(cleaned$glucose) & is.na(cleaned$diabetes_self), NA, 0)
  )

  switch(
    outcome_type,
    hypertension_130 = list(value = hypertension_130, label = "高血压风险（SBP >= 130 或 DBP >= 80，含自报/服药）"),
    diabetes = list(value = diabetes, label = "糖尿病或高糖代谢"),
    dysglycemia = list(value = dysglycemia, label = "糖代谢异常（HbA1c >= 5.7% 或空腹血糖 >= 100）"),
    list(value = hypertension_140, label = "高血压（SBP >= 140 或 DBP >= 90，含自报/服药）")
  )
}

is_binary_like <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  if (length(raw) == 0) return(FALSE)
  num <- suppressWarnings(as.numeric(raw))
  uniq_raw <- unique(raw)
  uniq_num <- unique(num[is.finite(num)])
  known <- c("yes", "y", "true", "是", "有", "阳性", "no", "n", "false", "否", "无", "阴性", "0", "1", "2")
  length(uniq_raw) <= 4 && (all(uniq_raw %in% known) || all(uniq_num %in% c(0, 1, 2, 7, 9, 77, 99, 777, 999)))
}

as_binary_auto <- function(x) {
  out <- as_yes_no(x)
  if (sum(!is.na(out)) > 0) return(out)
  num <- safe_numeric(x)
  vals <- sort(unique(num[is.finite(num)]))
  out <- rep(NA_integer_, length(num))
  if (length(vals) == 2) {
    out[num == vals[[1]]] <- 0
    out[num == vals[[2]]] <- 1
    return(out)
  }
  if (length(vals) > 2) {
    cut <- safe_quantile(num)
    out[is.finite(num)] <- ifelse(num[is.finite(num)] >= cut, 1, 0)
  }
  out
}

as_multicategory <- function(x, max_levels = 8) {
  raw <- trimws(as.character(x))
  raw[raw %in% c("", "NA", "NaN")] <- NA
  num <- suppressWarnings(as.numeric(raw))
  raw[is.finite(num) & num %in% c(7, 9, 77, 99, 777, 999)] <- NA
  tab <- sort(table(raw, useNA = "no"), decreasing = TRUE)
  keep <- names(tab)[seq_len(min(length(tab), max_levels))]
  raw[!is.na(raw) & !(raw %in% keep)] <- "其他"
  factor(raw, levels = unique(c(keep, "其他")))
}

exposure_from_column <- function(x, label, mode = "auto") {
  mode <- mode %||% "auto"
  if (identical(mode, "categorical")) {
    f <- as_multicategory(x)
    ref <- levels(f)[[1]] %||% "参照"
    return(list(
      value = stats::relevel(f, ref = ref),
      group = stats::relevel(f, ref = ref),
      label = paste0(label, "（多分类）"),
      group_label = paste0(label, "：多分类"),
      ref_label = paste0(label, "：", ref),
      unit = paste0(label, " 各水平 vs ", ref),
      continuous = FALSE,
      categorical = TRUE,
      levels = levels(f)
    ))
  }
  numeric_x <- safe_numeric(x)
  binary <- identical(mode, "binary") || (identical(mode, "auto") && is_binary_like(x))
  if (binary) {
    b <- as_binary_auto(x)
    return(list(
      value = b,
      group = b,
      label = label,
      group_label = paste0(label, "：是/高"),
      ref_label = paste0(label, "：否/低"),
      unit = paste0(label, " 是/高 vs 否/低"),
      continuous = FALSE,
      categorical = FALSE
    ))
  }
  cut <- safe_quantile(numeric_x)
  list(
    value = numeric_x,
    group = ifelse(!is.na(numeric_x), ifelse(numeric_x >= cut, 1, 0), NA),
    label = label,
    group_label = paste0(label, " 高值组（>=P75）"),
    ref_label = paste0(label, " 较低值组（<P75）"),
    unit = paste0(label, " 每升高 1 单位"),
    continuous = TRUE,
    categorical = FALSE
  )
}

outcome_from_column <- function(x, label, mode = "auto") {
  mode <- mode %||% "auto"
  if (identical(mode, "categorical")) {
    f <- as_multicategory(x)
    ref <- levels(f)[[1]] %||% "参照"
    return(list(
      value = ifelse(is.na(f), NA, ifelse(as.character(f) == ref, 0, 1)),
      label = paste0(label, "（多分类结局：非 ", ref, " vs ", ref, "）")
    ))
  }
  if (identical(mode, "high_value")) {
    num <- safe_numeric(x)
    cut <- safe_quantile(num)
    return(list(value = ifelse(!is.na(num), ifelse(num >= cut, 1, 0), NA), label = paste0(label, " 高值（>=P75）")))
  }
  b <- as_binary_auto(x)
  if (sum(!is.na(b)) > 0) {
    return(list(value = b, label = label))
  }
  num <- safe_numeric(x)
  cut <- safe_quantile(num)
  list(value = ifelse(!is.na(num), ifelse(num >= cut, 1, 0), NA), label = paste0(label, " 高值（>=P75）"))
}

pull_role_col <- function(data, col) {
  col <- col %||% ""
  if (!nzchar(col) || !(col %in% names(data))) return(rep(NA, nrow(data)))
  data[[col]]
}

clean_nhanes_data_roles <- function(data, roles, min_age = 18) {
  n <- nrow(data)
  mapping <- roles$mapping %||% list()
  label_for <- function(col) {
    labels <- roles$labels %||% list()
    if (nzchar(col %||% "") && col %in% names(labels)) labels[[col]] else col
  }
  get_map <- function(key) {
    val <- roles[[key]] %||% ""
    if (nzchar(val)) val else mapping[[key]] %||% ""
  }

  cleaned <- data.frame(
    seqn = pull_role_col(data, get_map("seqn")),
    age = safe_numeric(pull_role_col(data, get_map("age"))),
    sex = as_sex(pull_role_col(data, get_map("sex"))),
    race = as.factor(pull_role_col(data, get_map("race"))),
    pir = safe_numeric(pull_role_col(data, get_map("pir"))),
    bmi = safe_numeric(pull_role_col(data, mapping$bmi %||% "")),
    uric_acid = safe_numeric(pull_role_col(data, mapping$uric_acid %||% "")),
    hba1c = safe_numeric(pull_role_col(data, mapping$hba1c %||% "")),
    glucose = safe_numeric(pull_role_col(data, mapping$glucose %||% "")),
    diabetes_self = as_yes_no(pull_role_col(data, mapping$diabetes_self %||% "")),
    self_hbp = as_yes_no(pull_role_col(data, mapping$self_hbp %||% "")),
    hbp_med = as_yes_no(pull_role_col(data, mapping$hbp_med %||% "")),
    smoker = as_yes_no(pull_role_col(data, mapping$smoker %||% "")),
    active = as_yes_no(pull_role_col(data, mapping$active %||% "")),
    weight = safe_numeric(pull_role_col(data, get_map("weight"))),
    psu = pull_role_col(data, get_map("psu")),
    strata = pull_role_col(data, get_map("strata")),
    stringsAsFactors = FALSE
  )
  if (all(is.na(cleaned$seqn))) cleaned$seqn <- seq_len(n)
  cleaned$sbp <- mean_mapped_numeric(data, mapping, c("sbp", "sbp1", "sbp2", "sbp3"))
  cleaned$dbp <- mean_mapped_numeric(data, mapping, c("dbp", "dbp1", "dbp2", "dbp3"))
  cleaned$weight[!is.finite(cleaned$weight) | cleaned$weight <= 0] <- NA
  if (all(is.na(cleaned$weight))) cleaned$weight <- rep(1, n)
  cleaned$weight[is.na(cleaned$weight)] <- stats::median(cleaned$weight, na.rm = TRUE)

  exposure_col <- roles$exposure %||% ""
  if (!nzchar(exposure_col) || !(exposure_col %in% names(data))) stop("请先选择核心变量（暴露）。")
  exp_def <- exposure_from_column(pull_role_col(data, exposure_col), label_for(exposure_col), roles$exposure_mode %||% "auto")

  outcome_choice <- roles$outcome %||% ""
  if (outcome_choice %in% c("__hypertension_140", "__hypertension_130", "__diabetes", "__dysglycemia")) {
    outcome_type <- sub("^__", "", outcome_choice)
    out_def <- outcome_definition(cleaned, outcome_type)
  } else {
    if (!nzchar(outcome_choice) || !(outcome_choice %in% names(data))) stop("请先选择结局变量。")
    out_def <- outcome_from_column(pull_role_col(data, outcome_choice), label_for(outcome_choice), roles$outcome_mode %||% "auto")
    outcome_type <- "custom"
  }

  cleaned$exposure_cont <- exp_def$value
  cleaned$exposure <- exp_def$group
  cleaned$outcome <- out_def$value

  covar_cols <- setdiff(roles$covars %||% character(0), c(exposure_col, outcome_choice, get_map("seqn")))
  covar_names <- character(0)
  covar_labels <- character(0)
  if (length(covar_cols) > 0) {
    for (i in seq_along(covar_cols)) {
      col <- covar_cols[[i]]
      if (!col %in% names(data)) next
      nm <- paste0("cov_", i)
      raw <- pull_role_col(data, col)
      num <- safe_numeric(raw)
      if (is_binary_like(raw)) {
        cleaned[[nm]] <- factor(as_binary_auto(raw), levels = c(0, 1), labels = c("否/低", "是/高"))
      } else if (sum(is.finite(num)) >= max(10, n * 0.25)) {
        cleaned[[nm]] <- num
      } else {
        cleaned[[nm]] <- as.factor(raw)
      }
      covar_names <- c(covar_names, nm)
      covar_labels <- c(covar_labels, paste0(nm, "=", label_for(col)))
    }
  }

  adult <- if (all(is.na(cleaned$age))) rep(TRUE, n) else !is.na(cleaned$age) & cleaned$age >= min_age
  key_complete <- adult & !is.na(cleaned$exposure_cont) & !is.na(cleaned$exposure) & !is.na(cleaned$outcome)
  analysis <- cleaned[key_complete, , drop = FALSE]
  if (isTRUE(exp_def$categorical)) {
    analysis$exposure_group <- factor(as.character(analysis$exposure), levels = levels(exp_def$group))
  } else {
    analysis$exposure_group <- factor(ifelse(analysis$exposure == 1, exp_def$group_label, exp_def$ref_label), levels = c(exp_def$ref_label, exp_def$group_label))
  }
  analysis$outcome_group <- factor(ifelse(analysis$outcome == 1, "结局发生", "未发生"), levels = c("未发生", "结局发生"))
  analysis$age_group <- factor(ifelse(!is.na(analysis$age) & analysis$age < 60, "Age <60 yrs", "Age >=60 yrs"), levels = c("Age <60 yrs", "Age >=60 yrs"))
  analysis$bmi_group <- factor(ifelse(!is.na(analysis$bmi) & analysis$bmi >= 25, "BMI >=25", "BMI <25"), levels = c("BMI <25", "BMI >=25"))

  base_covars <- c("age", "sex", "race")
  base_covars <- base_covars[base_covars %in% names(analysis) & vapply(base_covars, function(v) sum(!is.na(analysis[[v]])) > 0, logical(1))]
  list(
    raw_n = nrow(data),
    adult_n = sum(adult, na.rm = TRUE),
    analysis_n = nrow(analysis),
    cleaned = cleaned,
    analysis = analysis,
    min_age = min_age,
    exposure_label = exp_def$label,
    exposure_group_label = exp_def$group_label,
    exposure_ref_label = exp_def$ref_label,
    exposure_unit = exp_def$unit,
    exposure_continuous = exp_def$continuous,
    exposure_categorical = isTRUE(exp_def$categorical),
    outcome_label = out_def$label,
    exposure_type = roles$exposure_type %||% "custom",
    outcome_type = outcome_type,
    missing_n = sum(adult, na.rm = TRUE) - nrow(analysis),
    custom_roles = TRUE,
    model_covars = unique(c(base_covars, covar_names)),
    covar_labels = covar_labels,
    role_columns = roles
  )
}

clean_nhanes_data <- function(data, mapping, exposure_type, outcome_type, min_age = 18) {
  n <- nrow(data)
  seqn <- pull_mapped(data, mapping, "seqn")
  if (all(is.na(seqn))) seqn <- seq_len(n)

  cleaned <- data.frame(
    seqn = seqn,
    age = safe_numeric(pull_mapped(data, mapping, "age")),
    sex = as_sex(pull_mapped(data, mapping, "sex")),
    race = as.factor(pull_mapped(data, mapping, "race")),
    pir = safe_numeric(pull_mapped(data, mapping, "pir")),
    bmi = safe_numeric(pull_mapped(data, mapping, "bmi")),
    uric_acid = safe_numeric(pull_mapped(data, mapping, "uric_acid")),
    hba1c = safe_numeric(pull_mapped(data, mapping, "hba1c")),
    glucose = safe_numeric(pull_mapped(data, mapping, "glucose")),
    diabetes_self = as_yes_no(pull_mapped(data, mapping, "diabetes_self")),
    self_hbp = as_yes_no(pull_mapped(data, mapping, "self_hbp")),
    hbp_med = as_yes_no(pull_mapped(data, mapping, "hbp_med")),
    smoker = as_yes_no(pull_mapped(data, mapping, "smoker")),
    active = as_yes_no(pull_mapped(data, mapping, "active")),
    weight = safe_numeric(pull_mapped(data, mapping, "weight")),
    psu = pull_mapped(data, mapping, "psu"),
    strata = pull_mapped(data, mapping, "strata"),
    stringsAsFactors = FALSE
  )
  cleaned$sbp <- mean_mapped_numeric(data, mapping, c("sbp", "sbp1", "sbp2", "sbp3"))
  cleaned$dbp <- mean_mapped_numeric(data, mapping, c("dbp", "dbp1", "dbp2", "dbp3"))
  cleaned$weight[!is.finite(cleaned$weight) | cleaned$weight <= 0] <- NA
  if (all(is.na(cleaned$weight))) cleaned$weight <- rep(1, n)
  cleaned$weight[is.na(cleaned$weight)] <- stats::median(cleaned$weight, na.rm = TRUE)

  exp_def <- exposure_definition(cleaned, exposure_type)
  out_def <- outcome_definition(cleaned, outcome_type)
  cleaned$exposure_cont <- exp_def$value
  cleaned$exposure <- exp_def$group
  cleaned$outcome <- out_def$value

  adult <- !is.na(cleaned$age) & cleaned$age >= min_age
  key_complete <- adult & !is.na(cleaned$sex) & !is.na(cleaned$exposure_cont) & !is.na(cleaned$exposure) & !is.na(cleaned$outcome)
  analysis <- cleaned[key_complete, , drop = FALSE]
  analysis$exposure_group <- factor(ifelse(analysis$exposure == 1, exp_def$group_label, exp_def$ref_label), levels = c(exp_def$ref_label, exp_def$group_label))
  analysis$outcome_group <- factor(ifelse(analysis$outcome == 1, "结局发生", "未发生"), levels = c("未发生", "结局发生"))
  analysis$age_group <- factor(ifelse(analysis$age < 60, "Age <60 yrs", "Age >=60 yrs"), levels = c("Age <60 yrs", "Age >=60 yrs"))
  analysis$bmi_group <- factor(ifelse(!is.na(analysis$bmi) & analysis$bmi >= 25, "BMI >=25", "BMI <25"), levels = c("BMI <25", "BMI >=25"))

  list(
    raw_n = nrow(data),
    adult_n = sum(adult, na.rm = TRUE),
    analysis_n = nrow(analysis),
    cleaned = cleaned,
    analysis = analysis,
    min_age = min_age,
    exposure_label = exp_def$label,
    exposure_group_label = exp_def$group_label,
    exposure_ref_label = exp_def$ref_label,
    exposure_unit = exp_def$unit,
    exposure_continuous = exp_def$continuous,
    exposure_categorical = FALSE,
    outcome_label = out_def$label,
    exposure_type = exposure_type,
    outcome_type = outcome_type,
    missing_n = sum(adult, na.rm = TRUE) - nrow(analysis)
  )
}

group_stats <- function(df, group_value = NULL) {
  if (is.null(group_value)) d <- df else d <- df[df$exposure == group_value, , drop = FALSE]
  w <- d$weight
  data.frame(
    n = nrow(d),
    age = weighted_mean(d$age, w),
    age_sd = weighted_sd(d$age, w),
    female = weighted_prop(ifelse(d$sex == "女性", 1, 0), w),
    bmi = weighted_mean(d$bmi, w),
    bmi_sd = weighted_sd(d$bmi, w),
    uric_acid = weighted_mean(d$uric_acid, w),
    uric_acid_sd = weighted_sd(d$uric_acid, w),
    sbp = weighted_mean(d$sbp, w),
    sbp_sd = weighted_sd(d$sbp, w),
    smoker = weighted_prop(d$smoker, w),
    outcome = weighted_prop(d$outcome, w),
    outcome_se = weighted_se_prop(d$outcome, w),
    stringsAsFactors = FALSE
  )
}

p_value_simple <- function(df, variable, binary = FALSE) {
  ok <- !is.na(df[[variable]]) & !is.na(df$exposure)
  if (sum(ok) < 10 || length(unique(df$exposure[ok])) < 2) return("")
  ans <- tryCatch({
    if (binary) {
      fmt_p(summary(glm(as.formula(paste(variable, "~ exposure")), data = df[ok, ], family = binomial()))$coefficients[2, 4])
    } else {
      fmt_p(summary(lm(as.formula(paste(variable, "~ exposure")), data = df[ok, ], weights = weight))$coefficients[2, 4])
    }
  }, error = function(e) "")
  ans
}

build_table1 <- function(clean) {
  if (isTRUE(clean$custom_roles)) {
    df <- clean$analysis
    group_levels <- levels(df$exposure_group)
    if (is.null(group_levels)) group_levels <- unique(as.character(df$exposure_group))
    stat_one <- function(d, var, binary = FALSE) {
      if (!var %in% names(d) || nrow(d) == 0) return("")
      w <- d$weight
      x <- d[[var]]
      if (binary || is_binary_like(x)) return(fmt_pct(weighted_prop(as_binary_auto(x), w)))
      if (is.numeric(x)) return(paste0(fmt_num(weighted_mean(x, w), 1), " (", fmt_num(weighted_sd(x, w), 1), ")"))
      tab <- sort(table(x, useNA = "no"), decreasing = TRUE)
      if (length(tab) == 0) return("")
      top <- names(tab)[[1]]
      fmt_pct(weighted_prop(ifelse(x == top, 1, 0), w))
    }
    row_one <- function(label, var, binary = FALSE) {
      total <- stat_one(df, var, binary)
      out <- data.frame(指标 = label, 总体 = total, stringsAsFactors = FALSE, check.names = FALSE)
      for (g in group_levels) out[[g]] <- stat_one(df[df$exposure_group == g, , drop = FALSE], var, binary)
      out[["P 值"]] <- p_value_simple(df, var, binary)
      out
    }
    nrow_one <- data.frame(指标 = "纳入分析样本量", 总体 = as.character(nrow(df)), stringsAsFactors = FALSE, check.names = FALSE)
    for (g in group_levels) nrow_one[[g]] <- as.character(sum(df$exposure_group == g, na.rm = TRUE))
    nrow_one[["P 值"]] <- ""
    rows <- list(nrow_one)
    if ("age" %in% names(df) && sum(!is.na(df$age)) > 0) rows <- c(rows, list(row_one("年龄，均值（SD）", "age")))
    if ("sex" %in% names(df) && sum(!is.na(df$sex)) > 0) {
      df$female_custom <- ifelse(df$sex == "女性", 1, 0)
      rows <- c(rows, list(row_one("女性，权重百分比", "female_custom", TRUE)))
    }
    if (length(clean$model_covars %||% character(0)) > 0) {
      custom_covars <- grep("^cov_", clean$model_covars, value = TRUE)
      labels <- clean$covar_labels %||% character(0)
      label_map <- stats::setNames(sub("^cov_[0-9]+=*", "", labels), sub("=.*$", "", labels))
      for (cv in custom_covars) {
        rows <- c(rows, list(row_one(if (cv %in% names(label_map)) label_map[[cv]] else cv, cv, is_binary_like(df[[cv]]))))
      }
    }
    rows <- c(rows, list(row_one(paste0(clean$outcome_label, "，权重百分比"), "outcome", TRUE)))
    return(do.call(rbind, rows))
  }
  df <- clean$analysis
  total <- group_stats(df)
  ref <- group_stats(df, 0)
  exp <- group_stats(df, 1)
  data.frame(
    指标 = c("纳入分析样本量", "年龄，均值（SD）", "女性，权重百分比", "BMI，均值（SD）", "血清尿酸，均值（SD）", "收缩压，均值（SD）", "曾吸烟，权重百分比", paste0(clean$outcome_label, "，权重百分比")),
    总体 = c(
      as.character(total$n),
      paste0(fmt_num(total$age, 1), " (", fmt_num(total$age_sd, 1), ")"),
      fmt_pct(total$female),
      paste0(fmt_num(total$bmi, 1), " (", fmt_num(total$bmi_sd, 1), ")"),
      paste0(fmt_num(total$uric_acid, 1), " (", fmt_num(total$uric_acid_sd, 1), ")"),
      paste0(fmt_num(total$sbp, 1), " (", fmt_num(total$sbp_sd, 1), ")"),
      fmt_pct(total$smoker),
      fmt_pct(total$outcome)
    ),
    参照组 = c(
      as.character(ref$n),
      paste0(fmt_num(ref$age, 1), " (", fmt_num(ref$age_sd, 1), ")"),
      fmt_pct(ref$female),
      paste0(fmt_num(ref$bmi, 1), " (", fmt_num(ref$bmi_sd, 1), ")"),
      paste0(fmt_num(ref$uric_acid, 1), " (", fmt_num(ref$uric_acid_sd, 1), ")"),
      paste0(fmt_num(ref$sbp, 1), " (", fmt_num(ref$sbp_sd, 1), ")"),
      fmt_pct(ref$smoker),
      fmt_pct(ref$outcome)
    ),
    暴露组 = c(
      as.character(exp$n),
      paste0(fmt_num(exp$age, 1), " (", fmt_num(exp$age_sd, 1), ")"),
      fmt_pct(exp$female),
      paste0(fmt_num(exp$bmi, 1), " (", fmt_num(exp$bmi_sd, 1), ")"),
      paste0(fmt_num(exp$uric_acid, 1), " (", fmt_num(exp$uric_acid_sd, 1), ")"),
      paste0(fmt_num(exp$sbp, 1), " (", fmt_num(exp$sbp_sd, 1), ")"),
      fmt_pct(exp$smoker),
      fmt_pct(exp$outcome)
    ),
    `P 值` = c("", p_value_simple(df, "age"), p_value_simple(df, "sex", TRUE), p_value_simple(df, "bmi"), p_value_simple(df, "uric_acid"), p_value_simple(df, "sbp"), p_value_simple(df, "smoker", TRUE), p_value_simple(df, "outcome", TRUE)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

model_dataset <- function(df, covars) {
  vars <- unique(c("outcome", "exposure_cont", covars, "weight"))
  vars <- vars[vars %in% names(df)]
  out <- df[complete.cases(df[, vars, drop = FALSE]), vars, drop = FALSE]
  out$weight_scaled <- out$weight / mean(out$weight, na.rm = TRUE)
  out
}

fit_one_model <- function(df, covars) {
  mdf <- model_dataset(df, covars)
  if (nrow(mdf) < 30 || length(unique(mdf$outcome)) < 2 || length(unique(mdf$exposure_cont)) < 2) return(NULL)
  form <- as.formula(paste("outcome ~ exposure_cont", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  fit <- tryCatch(glm(form, data = mdf, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  coefs <- summary(fit)$coefficients
  target <- if ("exposure_cont" %in% rownames(coefs)) "exposure_cont" else grep("^exposure_cont", rownames(coefs), value = TRUE)
  if (length(target) == 0) return(NULL)
  effects <- do.call(rbind, lapply(target, function(term) {
    beta <- coefs[term, "Estimate"]
    se <- coefs[term, "Std. Error"]
    p <- coefs[term, "Pr(>|t|)"]
    label <- sub("^exposure_cont", "", term)
    label <- ifelse(nzchar(label), label, "每单位")
    data.frame(term = term, label = label, beta = beta, se = se, p = p, or = exp(beta), low = exp(beta - 1.96 * se), high = exp(beta + 1.96 * se), stringsAsFactors = FALSE)
  }))
  first <- effects[1, , drop = FALSE]
  effect_text <- paste0(effects$label, ": ", fmt_num(effects$or, 2), " (", fmt_num(effects$low, 2), " - ", fmt_num(effects$high, 2), ")", collapse = "; ")
  list(fit = fit, n = nrow(mdf), beta = first$beta, se = first$se, p = min(effects$p, na.rm = TRUE), or = first$or, low = first$low, high = first$high, effects = effects, effect_text = effect_text)
}

fit_model_ladder <- function(clean) {
  df <- clean$analysis
  cov1 <- character(0)
  if (isTRUE(clean$custom_roles)) {
    cov2 <- c("age", "sex", "race")
    cov2 <- cov2[cov2 %in% names(df)]
    cov3 <- clean$model_covars %||% cov2
    cov3 <- cov3[cov3 %in% names(df)]
  } else {
    cov2 <- c("age", "sex", "race")
    cov2 <- cov2[cov2 %in% names(df)]
    cov3 <- c("age", "sex", "race", "pir", "bmi", "smoker", "diabetes_self")
    if (clean$exposure_type %in% c("bmi", "obesity")) cov3 <- setdiff(cov3, "bmi")
    if (clean$exposure_type == "smoking") cov3 <- setdiff(cov3, "smoker")
    cov3 <- cov3[cov3 %in% names(df)]
  }
  models <- list(
    "Model 1 未校正" = cov1,
    "Model 2 人口学校正" = cov2,
    "Model 3 完全校正" = cov3
  )
  rows <- lapply(names(models), function(name) {
    res <- fit_one_model(df, models[[name]])
    if (is.null(res)) {
      return(data.frame(模型 = name, 调整变量 = ifelse(length(models[[name]]) == 0, "无", paste(models[[name]], collapse = ", ")), N = NA, OR = "", `95% CI` = "", `P 值` = "", stringsAsFactors = FALSE, check.names = FALSE))
    }
    data.frame(
      模型 = name,
      调整变量 = ifelse(length(models[[name]]) == 0, "无", paste(models[[name]], collapse = ", ")),
      N = res$n,
      OR = if (!is.null(res$effect_text) && nrow(res$effects) > 1) res$effect_text else fmt_num(res$or, 2),
      `95% CI` = if (!is.null(res$effect_text) && nrow(res$effects) > 1) "各水平见 OR 列" else paste0(fmt_num(res$low, 2), " - ", fmt_num(res$high, 2)),
      `P 值` = fmt_p(res$p),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  table <- do.call(rbind, rows)
  plot_rows <- lapply(names(models), function(name) {
    res <- fit_one_model(df, models[[name]])
    if (is.null(res) || is.null(res$effects) || nrow(res$effects) == 0) return(NULL)
    eff <- res$effects
    eff$model <- name
    eff$adjusted <- ifelse(length(models[[name]]) == 0, "无", paste(models[[name]], collapse = ", "))
    eff$n <- res$n
    eff
  })
  plot_data <- do.call(rbind, plot_rows[!vapply(plot_rows, is.null, logical(1))])
  if (is.null(plot_data)) plot_data <- data.frame()
  full <- fit_one_model(df, cov3)
  list(table = table, full = full, adjusted = ifelse(length(cov3) == 0, "无", paste(cov3, collapse = "、")), plot_data = plot_data)
}

build_plot_data <- function(clean) {
  df <- clean$analysis
  if (isTRUE(clean$exposure_categorical)) {
    groups <- levels(df$exposure_group)
    rows <- lapply(groups, function(g) {
      d <- df[df$exposure_group == g, , drop = FALSE]
      data.frame(group = g, prevalence = weighted_prop(d$outcome, d$weight), se = weighted_se_prop(d$outcome, d$weight), n = nrow(d), stringsAsFactors = FALSE)
    })
    return(do.call(rbind, rows))
  }
  ref <- group_stats(df, 0)
  exp <- group_stats(df, 1)
  data.frame(
    group = c(clean$exposure_ref_label, clean$exposure_group_label),
    prevalence = c(ref$outcome, exp$outcome),
    se = c(ref$outcome_se, exp$outcome_se),
    n = c(ref$n, exp$n),
    stringsAsFactors = FALSE
  )
}

build_flow_data <- function(clean) {
  adult_removed <- max(clean$raw_n - clean$adult_n, 0)
  key_removed <- max(clean$missing_n, 0)
  source_desc <- switch(
    clean$exposure_type %||% "",
    bmi = "合并后的 DEMO + BMX + BPXO + BPQ 数据",
    uric_acid = "合并后的 DEMO + BIOPRO + BPXO + BPQ 数据",
    smoking = "合并后的 DEMO + SMQ + BPXO + BPQ 数据",
    hba1c = "合并后的 DEMO + GHB + DIQ 数据",
    "上传文件合并后的分析数据"
  )
  data.frame(
    步骤 = c("NHANES 原始合并数据", "成人样本筛选", "关键变量完整", "最终分析集"),
    N = c(clean$raw_n, clean$adult_n, clean$analysis_n, clean$analysis_n),
    排除 = c("", paste0("排除年龄 <", clean$min_age, " 岁：", adult_removed), paste0("排除暴露/结局/性别缺失：", key_removed), "进入 Table 1 与模型分析"),
    说明 = c(source_desc, "保留目标年龄人群", "保留暴露、结局和核心协变量可用者", "用于 Table 1、回归、RCS、森林图和敏感性分析"),
    stringsAsFactors = FALSE
  )
}

build_rcs_data <- function(clean) {
  df <- clean$analysis
  if (isTRUE(clean$exposure_categorical) || !is.numeric(df$exposure_cont)) {
    return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
  }
  covars <- if (isTRUE(clean$custom_roles)) clean$model_covars %||% c("age", "sex", "race") else c("age", "sex", "race")
  covars <- covars[covars %in% names(df)]
  mdf <- model_dataset(df, covars)
  if (nrow(mdf) < 80 || length(unique(mdf$exposure_cont)) < 8) {
    return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
  }
  linear_form <- as.formula(paste("outcome ~ exposure_cont", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  spline_form <- as.formula(paste("outcome ~ splines::ns(exposure_cont, df = 4)", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  fit_linear <- tryCatch(glm(linear_form, data = mdf, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  fit_spline <- tryCatch(glm(spline_form, data = mdf, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  if (is.null(fit_linear) || is.null(fit_spline)) return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
  p_non <- tryCatch(stats::anova(fit_linear, fit_spline, test = "F")$`Pr(>F)`[2], error = function(e) NA_real_)
  xseq <- seq(stats::quantile(mdf$exposure_cont, 0.02, na.rm = TRUE), stats::quantile(mdf$exposure_cont, 0.98, na.rm = TRUE), length.out = 90)
  ref <- stats::median(mdf$exposure_cont, na.rm = TRUE)
  base <- mdf[rep(1, length(xseq)), , drop = FALSE]
  base$exposure_cont <- xseq
  for (cv in covars) {
    if (is.numeric(mdf[[cv]])) base[[cv]] <- stats::median(mdf[[cv]], na.rm = TRUE)
    if (is.factor(mdf[[cv]]) || is.character(mdf[[cv]])) base[[cv]] <- names(sort(table(mdf[[cv]]), decreasing = TRUE))[1]
  }
  refrow <- base[1, , drop = FALSE]
  refrow$exposure_cont <- ref
  pred <- predict(fit_spline, newdata = base, type = "link", se.fit = TRUE)
  pred_ref <- predict(fit_spline, newdata = refrow, type = "link", se.fit = TRUE)
  log_or <- as.numeric(pred$fit - pred_ref$fit)
  data <- data.frame(
    x = xseq,
    or = exp(log_or),
    low = exp(log_or - 1.96 * pred$se.fit),
    high = exp(log_or + 1.96 * pred$se.fit),
    stringsAsFactors = FALSE
  )
  list(ok = TRUE, data = data, p_non_linear = p_non, reference = ref)
}

subgroup_fit <- function(df, filter_expr, label) {
  d <- df[filter_expr, , drop = FALSE]
  res <- fit_one_model(d, c("age", "sex"))
  if (is.null(res)) {
    return(data.frame(亚组 = label, N = nrow(d), OR = NA_real_, low = NA_real_, high = NA_real_, `OR (95% CI)` = "无法估计", stringsAsFactors = FALSE, check.names = FALSE))
  }
  data.frame(
    亚组 = label,
    N = res$n,
    OR = res$or,
    low = res$low,
    high = res$high,
    `OR (95% CI)` = paste0(fmt_num(res$or, 2), " (", fmt_num(res$low, 2), " - ", fmt_num(res$high, 2), ")"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

build_forest_data <- function(clean) {
  df <- clean$analysis
  rows <- list(
    subgroup_fit(df, rep(TRUE, nrow(df)), "Overall"),
    subgroup_fit(df, df$sex == "男性", "Sex: Male"),
    subgroup_fit(df, df$sex == "女性", "Sex: Female"),
    subgroup_fit(df, df$age < 60, "Age: <60 yrs"),
    subgroup_fit(df, df$age >= 60, "Age: >=60 yrs"),
    subgroup_fit(df, !is.na(df$bmi) & df$bmi < 25, "BMI: <25"),
    subgroup_fit(df, !is.na(df$bmi) & df$bmi >= 25, "BMI: >=25"),
    subgroup_fit(df, !is.na(df$smoker) & df$smoker == 0, "Smoking: No"),
    subgroup_fit(df, !is.na(df$smoker) & df$smoker == 1, "Smoking: Yes")
  )
  do.call(rbind, rows)
}

build_sensitivity_table <- function(clean) {
  df <- clean$analysis
  if (isTRUE(clean$custom_roles)) {
    primary_covars <- clean$model_covars %||% character(0)
    light_covars <- intersect(c("age", "sex", "race"), primary_covars)
  } else {
    primary_covars <- c("age", "sex", "race", "bmi", "smoker")
    light_covars <- c("age", "sex", "race")
  }
  primary <- fit_one_model(df, primary_covars)
  if (is.numeric(df$exposure_cont)) {
    q <- stats::quantile(df$exposure_cont, c(0.01, 0.99), na.rm = TRUE)
    no_extreme <- fit_one_model(df[df$exposure_cont >= q[1] & df$exposure_cont <= q[2], ], primary_covars)
  } else {
    no_extreme <- NULL
  }
  complete_weight <- df[df$weight > 0 & !is.na(df$weight), , drop = FALSE]
  weighted <- fit_one_model(complete_weight, light_covars)
  no_bmi <- fit_one_model(df, setdiff(primary_covars, "bmi"))

  row_from <- function(name, res, note) {
    if (is.null(res)) return(data.frame(敏感性方案 = name, N = NA, `OR (95% CI)` = "无法估计", 结论 = note, stringsAsFactors = FALSE, check.names = FALSE))
    data.frame(敏感性方案 = name, N = res$n, `OR (95% CI)` = paste0(fmt_num(res$or, 2), " (", fmt_num(res$low, 2), " - ", fmt_num(res$high, 2), ")"), 结论 = note, stringsAsFactors = FALSE, check.names = FALSE)
  }
  do.call(rbind, list(
    row_from("主分析：完全校正", primary, "核心结果"),
    row_from("排除暴露极端 1%", no_extreme, "检验极端值影响"),
    row_from("只保留有效权重", weighted, "检验权重变量完整性"),
    row_from("不校正 BMI", no_bmi, "检验潜在过度校正")
  ))
}

build_causal_table <- function(clean) {
  df <- clean$analysis
  exp_raw <- df$exposure
  if (length(unique(na.omit(exp_raw))) != 2 || isTRUE(clean$exposure_categorical)) {
    return(data.frame(
      模块 = "倾向评分 / IPW",
      结果 = "当前暴露不是二分类，暂不做 IPW。可先在变量确认中改为二分类，或使用多分类倾向评分方法。",
      说明 = "教学模块只用于方法演示，正式论文需预先定义 DAG、协变量和权重策略。",
      stringsAsFactors = FALSE
    ))
  }
  covars <- clean$model_covars %||% c("age", "sex", "race", "bmi", "smoker")
  covars <- covars[covars %in% names(df)]
  vars <- unique(c("outcome", "exposure", covars, "weight"))
  d <- df[complete.cases(df[, vars, drop = FALSE]), vars, drop = FALSE]
  if (nrow(d) < 80 || length(unique(d$exposure)) != 2) {
    return(data.frame(模块 = "倾向评分 / IPW", 结果 = "样本量或暴露分布不足，未生成稳定 IPW。", 说明 = "建议减少协变量缺失或重新定义暴露。", stringsAsFactors = FALSE))
  }
  d$exposure_bin <- as.integer(as.factor(d$exposure)) - 1
  ps_form <- as.formula(paste("exposure_bin ~", if (length(covars) > 0) paste(covars, collapse = " + ") else "1"))
  ps_fit <- tryCatch(glm(ps_form, data = d, family = binomial()), error = function(e) NULL)
  if (is.null(ps_fit)) {
    return(data.frame(模块 = "倾向评分 / IPW", 结果 = "倾向评分模型未能收敛。", 说明 = "检查协变量共线性或稀疏分类。", stringsAsFactors = FALSE))
  }
  ps <- pmin(pmax(as.numeric(predict(ps_fit, type = "response")), 0.02), 0.98)
  ipw <- ifelse(d$exposure_bin == 1, 1 / ps, 1 / (1 - ps))
  ipw <- ipw * d$weight / mean(d$weight, na.rm = TRUE)
  fit <- tryCatch(glm(outcome ~ exposure_bin, data = d, family = quasibinomial(), weights = ipw), error = function(e) NULL)
  if (is.null(fit)) return(data.frame(模块 = "倾向评分 / IPW", 结果 = "IPW 结局模型未能估计。", 说明 = "请检查结局事件数。", stringsAsFactors = FALSE))
  cf <- summary(fit)$coefficients
  beta <- cf["exposure_bin", "Estimate"]
  se <- cf["exposure_bin", "Std. Error"]
  data.frame(
    模块 = c("倾向评分模型", "IPW 加权效应", "使用边界"),
    结果 = c(
      paste0("协变量：", ifelse(length(covars) > 0, paste(covars, collapse = ", "), "无")),
      paste0("OR=", fmt_num(exp(beta), 2), "；95% CI ", fmt_num(exp(beta - 1.96 * se), 2), " - ", fmt_num(exp(beta + 1.96 * se), 2), "；P=", fmt_p(cf["exposure_bin", "Pr(>|t|)"])),
      "横断面 NHANES 不能单独证明因果；IPW 只用于敏感性和教学展示。"
    ),
    说明 = c("估计进入暴露组的概率。", "用逆概率权重平衡协变量后估计关联。", "正式研究需报告 PS 分布、截尾、平衡诊断和抽样权重处理。"),
    stringsAsFactors = FALSE
  )
}

build_bkmr_table <- function(clean) {
  df <- clean$analysis
  candidates <- c("exposure_cont", "bmi", "uric_acid", "hba1c", "glucose")
  candidates <- candidates[candidates %in% names(df) & vapply(candidates, function(v) is.numeric(df[[v]]) && sum(is.finite(df[[v]])) > 50, logical(1))]
  custom_numeric <- grep("^cov_", names(df), value = TRUE)
  custom_numeric <- custom_numeric[vapply(custom_numeric, function(v) is.numeric(df[[v]]) && sum(is.finite(df[[v]])) > 50, logical(1))]
  candidates <- unique(c(candidates, head(custom_numeric, 4)))
  if (length(candidates) < 2) {
    return(data.frame(
      项目 = c("BKMR 预检", "正式分析"),
      结果 = c("可用连续暴露少于 2 个，暂不适合混合暴露 BKMR。", if (requireNamespace("bkmr", quietly = TRUE)) "当前环境已安装 bkmr。" else "当前环境未检测到 bkmr 包。"),
      说明 = c("BKMR 通常用于多个相关环境/代谢暴露的混合效应。", "正式投稿建议用 bkmr::kmbayes 并报告整体效应、单暴露效应和交互。"),
      stringsAsFactors = FALSE
    ))
  }
  vars <- unique(c("outcome", candidates, "age", "sex", "weight"))
  vars <- vars[vars %in% names(df)]
  d <- df[complete.cases(df[, vars, drop = FALSE]), vars, drop = FALSE]
  if (nrow(d) < 80) {
    return(data.frame(项目 = "BKMR 预检", 结果 = "完整样本不足，未生成核暴露评分。", 说明 = "建议减少候选暴露或处理缺失。", stringsAsFactors = FALSE))
  }
  z <- scale(d[, candidates, drop = FALSE])
  pc <- tryCatch(stats::prcomp(z, center = FALSE, scale. = FALSE), error = function(e) NULL)
  if (is.null(pc)) return(data.frame(项目 = "BKMR 预检", 结果 = "候选暴露无法形成稳定核评分。", 说明 = "检查变量方差和缺失。", stringsAsFactors = FALSE))
  d$kernel_score <- as.numeric(pc$x[, 1])
  d$weight_scaled <- d$weight / mean(d$weight, na.rm = TRUE)
  fit <- tryCatch(glm(outcome ~ kernel_score + age + sex, data = d, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  effect <- if (!is.null(fit) && "kernel_score" %in% rownames(summary(fit)$coefficients)) {
    cf <- summary(fit)$coefficients
    beta <- cf["kernel_score", "Estimate"]
    se <- cf["kernel_score", "Std. Error"]
    paste0("核暴露评分 OR=", fmt_num(exp(beta), 2), "；95% CI ", fmt_num(exp(beta - 1.96 * se), 2), " - ", fmt_num(exp(beta + 1.96 * se), 2), "；P=", fmt_p(cf["kernel_score", "Pr(>|t|)"]))
  } else {
    "核暴露评分模型未能稳定估计。"
  }
  data.frame(
    项目 = c("候选混合暴露", "核评分近似", "正式 BKMR"),
    结果 = c(paste(candidates, collapse = ", "), effect, if (requireNamespace("bkmr", quietly = TRUE)) "可进一步使用 bkmr::kmbayes。" else "需安装 bkmr 包后运行正式 BKMR。"),
    说明 = c("连续变量将作为混合暴露候选。", "这里用第一主成分作为教学近似，不等同于正式 BKMR。", "正式分析需设置迭代、先验、收敛诊断和变量选择。"),
    stringsAsFactors = FALSE
  )
}

build_mediation_table <- function(clean) {
  df <- clean$analysis
  if (isTRUE(clean$exposure_categorical) || !is.numeric(df$exposure_cont)) {
    return(data.frame(项目 = "中介分析提示", 结果 = "多分类暴露暂不做教学中介分析；建议先明确有序暴露或二分类暴露后再做因果中介。", stringsAsFactors = FALSE))
  }
  mediator <- if (!clean$exposure_type %in% c("bmi", "obesity") && sum(!is.na(df$bmi)) > 50) "bmi" else "smoker"
  label <- if (mediator == "bmi") "BMI" else "吸烟史"
  vars <- c("exposure_cont", "outcome", mediator, "age", "sex", "weight")
  d <- df[complete.cases(df[, vars, drop = FALSE]), vars, drop = FALSE]
  if (nrow(d) < 80 || length(unique(d[[mediator]])) < 2) {
    return(data.frame(
      项目 = c("中介分析提示"),
      结果 = c("当前数据不适合稳定估计中介效应。中介分析属于进阶内容，正式论文建议使用 mediation 包并进行 bootstrap。"),
      stringsAsFactors = FALSE
    ))
  }
  d$weight_scaled <- d$weight / mean(d$weight, na.rm = TRUE)
  med_fit <- tryCatch(lm(as.formula(paste(mediator, "~ exposure_cont + age + sex")), data = d, weights = weight_scaled), error = function(e) NULL)
  out_fit_total <- tryCatch(glm(outcome ~ exposure_cont + age + sex, data = d, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  out_fit_direct <- tryCatch(glm(as.formula(paste("outcome ~ exposure_cont +", mediator, "+ age + sex")), data = d, family = quasibinomial(), weights = weight_scaled), error = function(e) NULL)
  if (is.null(med_fit) || is.null(out_fit_total) || is.null(out_fit_direct)) {
    return(data.frame(项目 = "中介分析提示", 结果 = "模型未能稳定估计。", stringsAsFactors = FALSE))
  }
  total <- coef(out_fit_total)[["exposure_cont"]]
  direct <- coef(out_fit_direct)[["exposure_cont"]]
  prop <- if (is.finite(total) && abs(total) > 1e-8) (total - direct) / total else NA_real_
  data.frame(
    项目 = c("候选中介", "总效应 log(OR)", "直接效应 log(OR)", "近似中介比例", "使用建议"),
    结果 = c(label, fmt_num(total, 3), fmt_num(direct, 3), fmt_pct(max(min(prop, 1), -1), 1), "教学近似结果；正式研究请使用 mediation 包、bootstrap CI 和明确的因果假设。"),
    stringsAsFactors = FALSE
  )
}

method_note <- function(clean) {
  paste0(
    "本工作流按 NHANES 论文常见顺序执行：先用 SEQN 合并模块，再处理年龄、性别、权重、PSU/strata、暴露和结局变量；",
    "Table 1 使用权重描述，主模型使用近似加权 Logistic 回归，结果以 ", clean$exposure_unit, " 的 OR 报告。",
    "RCS 图用于判断暴露-结局是否非线性，森林图用于观察年龄、性别、BMI、吸烟等亚组中效应方向是否一致。正式投稿时建议用 survey 包建立复杂抽样设计对象。"
  )
}

interpret_result <- function(clean, model, rcs, forest) {
  prev <- build_plot_data(clean)
  ref_prev <- if (nrow(prev) >= 1) prev$prevalence[1] else NA_real_
  exp_prev <- if (nrow(prev) >= 2) prev$prevalence[nrow(prev)] else NA_real_
  diff <- exp_prev - ref_prev
  full <- model$full
  valid_forest <- forest[is.finite(forest$OR) & is.finite(forest$low) & is.finite(forest$high), , drop = FALSE]
  direction <- if (!is.null(full) && is.finite(full$or)) {
    if (full$or > 1) "正相关" else if (full$or < 1) "负相关" else "无明显方向"
  } else {
    "方向暂不稳定"
  }
  conclusion <- if (!is.null(full)) {
    paste0(
      "【一句话结论】", clean$exposure_unit, " 与 ", clean$outcome_label, " 呈", direction,
      "；完全校正 OR=", fmt_num(full$or, 2), "（95% CI ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2),
      "，P=", fmt_p(full$p), "）。"
    )
  } else {
    paste0("【一句话结论】完全校正模型暂不稳定。请先检查样本量、事件数、缺失比例和协变量数量。")
  }
  qc <- paste0(
    "【样本质控】原始合并数据 ", fmt_int(clean$raw_n), " 例；成人样本 ", fmt_int(clean$adult_n),
    " 例；最终分析集 ", fmt_int(clean$analysis_n), " 例。关键变量缺失排除 ", fmt_int(clean$missing_n),
    " 例，缺失比例约 ", fmt_pct(clean$missing_n / max(clean$adult_n, 1)), "。"
  )
  prevalence <- if (is.finite(ref_prev) && is.finite(exp_prev)) {
    paste0(
      "【加权比例图】最后一个暴露组的结局比例为 ", fmt_pct(exp_prev),
      "，参照组为 ", fmt_pct(ref_prev), "，差值 ", fmt_num(100 * diff, 1),
      " 个百分点。该图用于快速判断方向，正式估计仍以回归模型为准。"
    )
  } else {
    "【加权比例图】当前分组比例不足以生成稳定比较，请先检查暴露分组。"
  }
  model_read <- if (!is.null(full)) {
    paste0(
      "【模型读法】以 Model 3 作为主模型：", clean$exposure_unit, " 对应 OR=", fmt_num(full$or, 2),
      "。若 95% CI 不跨 1 且 P<0.05，可写作“独立相关”；若 CI 跨 1，则应写作“未观察到稳定关联”。"
    )
  } else {
    "【模型读法】完全校正模型未能稳定估计，建议减少协变量或扩大有效样本。"
  }
  rcs_read <- if (isTRUE(rcs$ok)) {
    paste0(
      "【RCS 曲线】非线性检验 P=", fmt_p(rcs$p_non_linear),
      "。若 P<0.05，重点描述曲线形态和潜在阈值；若 P>=0.05，优先报告线性趋势，RCS 作为补充图。"
    )
  } else {
    "【RCS 曲线】当前数据不适合绘制稳定曲线，通常见于暴露取值过少、多分类暴露或有效样本偏小。"
  }
  forest_read <- if (nrow(valid_forest) >= 2) {
    above <- sum(valid_forest$OR > 1, na.rm = TRUE)
    below <- sum(valid_forest$OR < 1, na.rm = TRUE)
    paste0(
      "【森林图】", nrow(valid_forest), " 个亚组可稳定估计，其中 OR>1 的亚组 ", above,
      " 个，OR<1 的亚组 ", below, " 个。若方向大体一致，可写作“亚组结果总体支持主分析”。"
    )
  } else {
    "【森林图】可稳定估计的亚组较少，建议作为探索性结果，不作为主结论。"
  }
  writing <- paste0(
    "【论文写法】推荐表述：After multivariable adjustment, ", clean$exposure_unit,
    " was associated with ", clean$outcome_label, " in NHANES adults. ",
    "Because this is a cross-sectional analysis, use “associated with” rather than causal wording."
  )
  boundary <- "【边界提醒】本工具用于教学和快速成稿框架。正式投稿前应使用 survey 包纳入权重、PSU 和 strata，并根据 CDC codebook 核对变量编码、缺失值和多周期权重。"
  c(conclusion, qc, prevalence, model_read, rcs_read, forest_read, writing, boundary)
}

paper_template <- function(clean, model, rcs, forest) {
  full <- model$full
  title <- paste0("Association between ", clean$exposure_label, " and ", clean$outcome_label, " in US adults: a cross-sectional analysis of NHANES")
  result_sentence <- if (!is.null(full)) {
    paste0(
      "After full adjustment, ", clean$exposure_unit, " was associated with the odds of the outcome (OR = ",
      fmt_num(full$or, 2), ", 95% CI: ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2), ", P=", fmt_p(full$p), ")."
    )
  } else {
    "The fully adjusted model should be reported after confirming model stability."
  }
  list(
    title = title,
    abstract = c(
      paste0("Background: The association between ", clean$exposure_label, " and ", clean$outcome_label, " remains clinically relevant. This study aimed to investigate their association in a nationally representative sample of US adults."),
      paste0("Methods: We conducted a cross-sectional analysis using NHANES public-use data. Adults aged at least 18 years with complete exposure, outcome and covariate information were included. Weighted descriptive statistics, multivariable logistic regression, restricted cubic spline analysis, subgroup analysis and sensitivity analysis were performed."),
      paste0("Results: A total of ", clean$analysis_n, " participants were included. ", result_sentence, if (isTRUE(rcs$ok)) paste0(" RCS suggested a non-linear pattern (P for non-linearity = ", fmt_p(rcs$p_non_linear), ").") else ""),
      "Conclusions: The selected exposure was associated with the outcome in US adults. These findings should be interpreted as cross-sectional associations and validated by prospective studies."
    ),
    methods = c(
      "2.1 Study design and population: This cross-sectional study used public-use data from NHANES. NHANES is conducted by CDC/NCHS using a complex, multistage, probability sampling design. Adults with complete exposure, outcome and covariate information were included.",
      paste0("2.2 Exposure assessment: The exposure was ", clean$exposure_label, ". The unit and grouping strategy were prespecified before model fitting."),
      paste0("2.3 Outcome definition: The outcome was ", clean$outcome_label, ". Questionnaire, examination and laboratory variables were coded according to CDC documentation."),
      "2.4 Covariates: Covariates were selected based on prior literature and clinical plausibility, including age, sex, race/ethnicity, socioeconomic status, BMI, smoking status and metabolic comorbidities where appropriate.",
      "2.5 Statistical analysis: Survey weights, strata and PSU should be incorporated in the final analysis. Weighted logistic regression, restricted cubic spline with 4 knots, subgroup analysis and sensitivity analyses were used. A two-sided P < 0.05 was considered statistically significant.",
      "2.6 Ethics: NHANES was approved by the NCHS Research Ethics Review Board, and all participants provided written informed consent."
    ),
    results = c(
      paste0("3.1 Baseline characteristics: A total of ", clean$analysis_n, " participants were included. Weighted baseline characteristics were compared across exposure groups in Table 1."),
      if (!is.null(full)) paste0("3.2 Association analysis: In the fully adjusted model, ", clean$exposure_unit, " was associated with the outcome with an OR of ", fmt_num(full$or, 2), " (95% CI ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2), ").") else "3.2 Association analysis: Model estimates should be inserted after confirming model stability.",
      if (isTRUE(rcs$ok)) paste0("3.3 Non-linear analysis: Restricted cubic spline analysis showed a P for non-linearity of ", fmt_p(rcs$p_non_linear), ".") else "3.3 Non-linear analysis: RCS analysis was not stable in the current dataset.",
      "3.4 Subgroup and sensitivity analyses: Subgroup forest plots and sensitivity analyses were used to evaluate robustness and potential effect modification."
    ),
    pitfalls = c(
      "不要把横断面关联写成因果结论。",
      "不要忽略权重、分层和 PSU；教学模型只是预演，正式论文需使用 survey 设计对象。",
      "不要只保存 XPT 而不查看 Doc/codebook。",
      "不要把 7/9/77/99 等拒答或不知道编码当成真实值。",
      "不要在看完结果后才决定协变量，协变量应来自临床知识、DAG 或既往文献。",
      "多周期合并前必须确认权重重算规则和实验室方法一致性。"
    )
  )
}

analyze_nhanes <- function(data, mapping, exposure_type, outcome_type, min_age = 18) {
  clean <- clean_nhanes_data(data, mapping, exposure_type, outcome_type, min_age)
  if (clean$analysis_n == 0) {
    stop("关键变量完整的成人样本为 0。请检查变量映射、暴露选择和结局选择。")
  }
  table1 <- build_table1(clean)
  model <- fit_model_ladder(clean)
  plot_data <- build_plot_data(clean)
  flow <- build_flow_data(clean)
  rcs <- build_rcs_data(clean)
  forest <- build_forest_data(clean)
  sensitivity <- build_sensitivity_table(clean)
  causal <- build_causal_table(clean)
  bkmr <- build_bkmr_table(clean)
  mediation <- build_mediation_table(clean)
  list(
    clean = clean,
    table1 = table1,
    model = model,
    plot_data = plot_data,
    flow = flow,
    rcs = rcs,
    forest = forest,
    sensitivity = sensitivity,
    causal = causal,
    bkmr = bkmr,
    mediation = mediation,
    method_note = method_note(clean),
    interpretation = interpret_result(clean, model, rcs, forest),
    paper = paper_template(clean, model, rcs, forest)
  )
}

analyze_nhanes_roles <- function(data, roles, min_age = 18) {
  clean <- clean_nhanes_data_roles(data, roles, min_age)
  if (clean$analysis_n == 0) {
    stop("关键变量完整的成人样本为 0。请重新确认暴露、结局和协变量。")
  }
  table1 <- build_table1(clean)
  model <- fit_model_ladder(clean)
  plot_data <- build_plot_data(clean)
  flow <- build_flow_data(clean)
  rcs <- build_rcs_data(clean)
  forest <- build_forest_data(clean)
  sensitivity <- build_sensitivity_table(clean)
  causal <- build_causal_table(clean)
  bkmr <- build_bkmr_table(clean)
  mediation <- build_mediation_table(clean)
  list(
    clean = clean,
    table1 = table1,
    model = model,
    plot_data = plot_data,
    flow = flow,
    rcs = rcs,
    forest = forest,
    sensitivity = sensitivity,
    causal = causal,
    bkmr = bkmr,
    mediation = mediation,
    method_note = method_note(clean),
    interpretation = interpret_result(clean, model, rcs, forest),
    paper = paper_template(clean, model, rcs, forest)
  )
}

sci_theme <- function(preset = NULL) {
  base <- list(
    paper = "#F7FAFC",
    panel = "#FFFFFF",
    ink = "#102A33",
    muted = "#667C83",
    soft = "#E7F0ED",
    grid = "#E3EAF3",
    teal = "#2F7775",
    teal2 = "#79B2A6",
    coral = "#D95F33",
    coral2 = "#F0A56F",
    navy = "#294B7A",
    sand = "#FFF6EA",
    red = "#B43E2E"
  )
  if (is.null(preset) || identical(preset, "") || identical(preset, "期刊蓝绿")) return(base)
  presets <- chart_theme_presets()
  ov <- presets[[preset]]
  if (is.null(ov)) return(base)
  utils::modifyList(base, ov$theme)
}

# 图表主题预设：与参考项目一致的可切换配色方案。每个预设给出
# 一组 ggplot 调色板(palette)以及覆盖 sci_theme 的关键颜色(theme)。
chart_theme_presets <- function() {
  list(
    "期刊蓝绿" = list(
      palette = c("#2F7775", "#D95F33", "#5B6FB3", "#7AA95C", "#C65D7B", "#4B8CCB", "#9A7BBE", "#D4A017"),
      theme = list()
    ),
    "学术蓝" = list(
      palette = c("#1F73FF", "#0EA5E9", "#1E3A8A", "#60A5FA", "#7C9CF5", "#2563EB", "#0F766E", "#94A3B8"),
      theme = list(teal = "#1F73FF", teal2 = "#7CA8F5", coral = "#0EA5E9", coral2 = "#9CC9F2", navy = "#1E3A8A", red = "#1D4ED8", grid = "#E6EDF7")
    ),
    "暖橙红" = list(
      palette = c("#D95F33", "#C8922A", "#B43E2E", "#E8A33D", "#A65A3C", "#D97757", "#8C5A2B", "#E0B062"),
      theme = list(teal = "#D95F33", teal2 = "#F0A56F", coral = "#B43E2E", coral2 = "#E8B58F", navy = "#8C3A1B", red = "#A02E1F", grid = "#F1E6DC")
    ),
    "森林绿" = list(
      palette = c("#2E7D5B", "#7AA95C", "#4B8C6F", "#9CC189", "#356859", "#5FA777", "#86B05A", "#C2D6A8"),
      theme = list(teal = "#2E7D5B", teal2 = "#9CC189", coral = "#C8922A", coral2 = "#E0C079", navy = "#264E3C", red = "#A8642A", grid = "#E3EEE4")
    ),
    "灰度" = list(
      palette = c("#374151", "#6B7280", "#111827", "#9CA3AF", "#4B5563", "#D1D5DB", "#1F2937", "#9AA3AF"),
      theme = list(teal = "#4B5563", teal2 = "#9CA3AF", coral = "#1F2937", coral2 = "#B6BCC4", navy = "#111827", red = "#374151", grid = "#E5E7EB")
    )
  )
}

# 解析右侧参数面板传入的样式。
# bar_width / alpha 为绝对值(滑块默认即各图原始默认，缺省回退默认)；
# point_size / line_width 为倍率(默认 1.0，保留预览/打印两套基准尺寸的差异)。
resolve_style <- function(style = list()) {
  style <- style %||% list()
  num <- function(x) {
    v <- suppressWarnings(as.numeric(x %||% NA))
    if (length(v) != 1 || !is.finite(v)) NA_real_ else v
  }
  mult <- function(x) {
    v <- suppressWarnings(as.numeric(x %||% NA))
    if (length(v) != 1 || !is.finite(v) || v <= 0) 1 else v
  }
  color_val <- function(x) {
    x <- trimws(as.character(x %||% ""))
    if (!nzchar(x)) return(NULL)
    if (!grepl('^#?[0-9A-Fa-f]{6}$', x)) return(NULL)
    if (!startsWith(x, '#')) x <- paste0('#', x)
    toupper(x)
  }
  title <- trimws(as.character(style$title %||% ""))
  list(
    theme = style$theme %||% "期刊蓝绿",
    title = if (nzchar(title)) title else NULL,
    width_px = num(style$width_px),
    height_px = num(style$height_px),
    bar_width = num(style$bar_width),
    alpha = num(style$alpha),
    point_mult = mult(style$point_size),
    line_mult = mult(style$line_width),
    color_a = color_val(style$color_a),
    color_b = color_val(style$color_b)
  )
}

# 绝对值参数：style 给出有效值就用，否则用默认。
pick_val <- function(style_val, default) if (is.na(style_val)) default else style_val
pick_col <- function(style_col, default) if (is.null(style_col) || !nzchar(style_col)) default else style_col


sci_font <- function() {
  if (.Platform$OS.type == "windows") {
    try(grDevices::windowsFonts(NHANES_CN = grDevices::windowsFont("Microsoft YaHei")), silent = TRUE)
    return("NHANES_CN")
  }
  "sans"
}

sci_cols <- function(n, palette = NULL) {
  pal <- palette %||% c("#2F7775", "#D95F33", "#5B6FB3", "#7AA95C", "#C65D7B", "#4B8CCB", "#9A7BBE", "#D4A017")
  rep(pal, length.out = n)
}

# 取得某主题预设的调色板（供 draw 函数对多系列着色）。
theme_palette <- function(preset = NULL) {
  if (is.null(preset) || identical(preset, "")) preset <- "期刊蓝绿"
  presets <- chart_theme_presets()
  pal <- presets[[preset]]$palette
  pal %||% chart_theme_presets()[["期刊蓝绿"]]$palette
}

short_label <- function(x, width = 14) {
  vapply(as.character(x), function(one) paste(strwrap(one, width = width), collapse = "\n"), character(1))
}

fmt_int <- function(x) {
  formatC(as.integer(round(x)), big.mark = ",", format = "d")
}

grid_label <- function(x, width = 20) {
  paste(strwrap(as.character(x), width = width), collapse = "\n")
}

plot_pkg_ready <- function() {
  requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("scales", quietly = TRUE)
}

sci_gg_family <- function() {
  if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans"
}

publication_theme <- function(base_size = 13, grid_y = FALSE) {
  th <- sci_theme()
  ggplot2::theme_minimal(base_family = sci_gg_family(), base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = th$grid, linewidth = 0.45),
      panel.grid.major.y = if (isTRUE(grid_y)) ggplot2::element_line(colour = th$grid, linewidth = 0.35) else ggplot2::element_blank(),
      axis.title = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size - 1),
      axis.text = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      axis.ticks = ggplot2::element_line(colour = "#B7C8C4", linewidth = 0.35),
      plot.title = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size + 5, margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(colour = th$muted, size = base_size - 1, lineheight = 1.15, margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(colour = th$muted, size = base_size - 4, hjust = 1, margin = ggplot2::margin(t = 12)),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      plot.margin = ggplot2::margin(18, 24, 18, 18)
    )
}

sci_or_breaks <- function(xlim) {
  ticks <- c(0.05, 0.1, 0.2, 0.5, 0.75, 1, 1.5, 2, 3, 5, 8, 10, 15, 20)
  ticks <- ticks[ticks >= xlim[1] & ticks <= xlim[2]]
  if (length(ticks) < 3) {
    ticks <- exp(pretty(log(xlim), n = 5))
    ticks <- ticks[ticks > 0]
  }
  unique(signif(ticks, 3))
}

draw_plot_message <- function(title, lines, accent = "#8A4A1B") {
  th <- sci_theme()
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = sci_font())))
  on.exit(grid::popViewport(), add = TRUE)
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(
    x = 0.5, y = 0.5, width = 0.84, height = 0.48,
    r = grid::unit(12, "pt"),
    gp = grid::gpar(fill = th$panel, col = th$soft, lwd = 1.4)
  )
  grid::grid.roundrect(
    x = 0.5, y = 0.66, width = 0.76, height = 0.07,
    r = grid::unit(10, "pt"),
    gp = grid::gpar(fill = "#EEF7F3", col = NA)
  )
  grid::grid.text(title, x = 0.17, y = 0.66, just = "left", gp = grid::gpar(col = th$ink, fontsize = 18, fontface = "bold"))
  y <- 0.55
  for (line in lines) {
    grid::grid.text(grid_label(line, 44), x = 0.17, y = y, just = c("left", "center"), gp = grid::gpar(col = accent, fontsize = 11.5, lineheight = 1.25))
    y <- y - 0.085
  }
  grid::grid.text("NHANES workflow output", x = 0.83, y = 0.32, just = "right", gp = grid::gpar(col = th$muted, fontsize = 9))
}

draw_prevalence_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  pdata <- result$plot_data
  clean <- result$clean
  vals <- 100 * pdata$prevalence
  se <- 100 * pdata$se
  low <- pmax(0, vals - 1.96 * se)
  high <- pmin(100, vals + 1.96 * se)
  ok <- is.finite(vals) & is.finite(low) & is.finite(high)
  if (!any(ok)) {
    draw_plot_message("未生成加权比例图", c("当前数据没有可用的分组比例。", "请检查暴露、结局和权重变量。"))
    return(invisible(NULL))
  }
  pdata <- pdata[ok, , drop = FALSE]
  vals <- vals[ok]
  low <- low[ok]
  high <- high[ok]
  th <- sci_theme(st$theme)
  primary_col <- pick_col(st$color_a, th$teal)
  accent_col <- pick_col(st$color_b, th$coral)
  d <- data.frame(
    group = as.character(pdata$group),
    prevalence = vals,
    low = low,
    high = high,
    n = pdata$n,
    stringsAsFactors = FALSE
  )
  base_size <- if (isTRUE(preview)) 11 else 14
  d$group_label <- short_label(d$group, if (isTRUE(preview)) 18 else 22)
  d$group_label <- factor(d$group_label, levels = rev(unique(d$group_label)))
  d$label <- paste0(fmt_num(d$prevalence, 1), "%")
  d$detail <- paste0("n=", fmt_int(d$n), "   95% CI ", fmt_num(d$low, 1), "-", fmt_num(d$high, 1), "%")
  xmax <- max(c(d$high, d$prevalence), na.rm = TRUE)
  xmax <- max(12, min(100, ceiling(xmax / 10) * 10))
  label_limit <- min(100, max(xmax * 1.18, xmax + 8))
  if (nrow(d) >= 2) {
    diff <- d$prevalence[nrow(d)] - d$prevalence[1]
    direction <- if (diff >= 0) "higher" else "lower"
    direction_cn <- if (identical(direction, "higher")) "更高" else "更低"
    insight <- paste0("关键读法：最后一个暴露组的结局比例比参照组", direction_cn, " ", fmt_num(abs(diff), 1), " 个百分点。")
  } else {
    insight <- "关键读法：图中展示加权结局比例和近似 95% 置信区间。"
  }
  plot_title <- if (isTRUE(preview)) "加权比例图" else "Weighted prevalence"
  if (!is.null(st$title)) plot_title <- st$title
  plot_subtitle <- paste0(clean$exposure_label, " | ", clean$outcome_label, " | N=", fmt_int(clean$analysis_n))
  if (isTRUE(preview)) plot_subtitle <- grid_label(plot_subtitle, 52)
  plot_caption <- if (isTRUE(preview)) NULL else paste0(insight, "  误差线为近似 95% CI；正式投稿请用复杂抽样设计复核。")
  bar_w <- pick_val(st$bar_width, 0.58)
  pt_sz <- 3.4 * st$point_mult
  ln_w <- 0.85 * st$line_mult
  bar_a <- pick_val(st$alpha, 0.92)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = prevalence, y = group_label)) +
    ggplot2::geom_col(width = bar_w, fill = primary_col, alpha = bar_a) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = group_label), colour = th$ink, linewidth = ln_w, lineend = "round") +
    ggplot2::geom_point(shape = 21, fill = "#FFFFFF", colour = accent_col, stroke = 1.2, size = pt_sz) +
    ggplot2::geom_text(ggplot2::aes(label = label), nudge_x = max(0.9, label_limit * 0.018), hjust = 0, colour = th$ink, size = if (isTRUE(preview)) 3.35 else 4.1, fontface = "bold", family = sci_gg_family()) +
    ggplot2::geom_text(ggplot2::aes(label = detail), nudge_x = max(0.9, label_limit * 0.018), nudge_y = -0.22, hjust = 0, colour = th$muted, size = if (isTRUE(preview)) 2.45 else 3.0, family = sci_gg_family()) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, label_limit), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Weighted prevalence",
      y = NULL,
      caption = plot_caption
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(face = "bold", size = if (isTRUE(preview)) 9.2 else 12),
      plot.caption = ggplot2::element_text(colour = "#8A3F18", size = 9.5, hjust = 0, margin = ggplot2::margin(t = 16)),
      plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 56, 16, 14) else ggplot2::margin(20, 64, 22, 22)
    ) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_model_ladder_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  d <- result$model$plot_data
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("未生成模型阶梯图", c("当前模型未能稳定估计 OR。", "请先查看模型表，确认暴露、结局和协变量是否可用。"))
    return(invisible(NULL))
  }
  d <- d[is.finite(d$or) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("未生成模型阶梯图", c("OR 或置信区间没有有效值。"))
    return(invisible(NULL))
  }
  th <- sci_theme(st$theme)
  pal <- unique(c(pick_col(st$color_a, th$teal), pick_col(st$color_b, th$coral), theme_palette(st$theme)))
  d$model_clean <- sub("^Model ", "M", d$model)
  d$model_clean <- factor(d$model_clean, levels = d$model_clean)
  d$or_label <- paste0(fmt_num(d$or, 2), " (", fmt_num(d$low, 2), "-", fmt_num(d$high, 2), ")")
  xmin <- max(0.05, min(c(1, d$low), na.rm = TRUE) / 1.3)
  xmax <- max(c(1.25, d$high), na.rm = TRUE) * 1.9
  ticks <- sci_or_breaks(c(xmin, xmax))
  base_size <- if (isTRUE(preview)) 11 else 14
  label_x <- xmax * 0.95
  p <- ggplot2::ggplot(d, ggplot2::aes(y = model_clean, x = or, colour = model_clean)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.8, linetype = "22") +
    ggplot2::geom_path(ggplot2::aes(group = 1), linewidth = 1.1, colour = "#A9BAD0", alpha = 0.95) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = model_clean), linewidth = 1.15 * st$line_mult, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(fill = model_clean), shape = 21, size = (if (isTRUE(preview)) 4.8 else 6.0) * st$point_mult, colour = "#FFFFFF", stroke = 0.95) +
    ggplot2::geom_text(ggplot2::aes(x = label_x, label = or_label), hjust = 1, colour = th$ink, fontface = "bold", size = if (isTRUE(preview)) 3.1 else 3.8, family = sci_gg_family()) +
    ggplot2::scale_colour_manual(values = rep(pal, length.out = nrow(d))) +
    ggplot2::scale_fill_manual(values = rep(pal, length.out = nrow(d))) +
    ggplot2::scale_x_log10(limits = c(xmin, xmax), breaks = ticks, labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "模型阶梯图" else "Model ladder",
      subtitle = if (isTRUE(preview)) "三层模型依次校正；横线为 95% CI。" else paste0(result$clean$exposure_label, " → ", result$clean$outcome_label),
      x = "Odds ratio (95% CI), log scale",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "M1: crude; M2: demographic adjustment; M3: fully adjusted."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(face = "bold", size = if (isTRUE(preview)) 10 else 12),
      plot.margin = if (isTRUE(preview)) ggplot2::margin(24, 44, 18, 18) else ggplot2::margin(30, 48, 24, 22)
    ) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_exposure_distribution_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  clean <- result$clean
  df <- clean$analysis
  th <- sci_theme(st$theme)
  base_size <- if (isTRUE(preview)) 11 else 14
  primary_col <- pick_col(st$color_a, th$teal)
  accent_col <- pick_col(st$color_b, th$red)
  arrow_len <- grid::unit(0.18, "cm")
  if (!isTRUE(clean$exposure_categorical) && "exposure_cont" %in% names(df) && sum(is.finite(df$exposure_cont)) >= 30 && length(unique(df$exposure_cont[is.finite(df$exposure_cont)])) >= 6) {
    d <- df[is.finite(df$exposure_cont) & !is.na(df$outcome_group), , drop = FALSE]
    q <- stats::quantile(d$exposure_cont, c(0.01, 0.99), na.rm = TRUE, names = FALSE)
    d <- d[d$exposure_cont >= q[1] & d$exposure_cont <= q[2], , drop = FALSE]
    if (nrow(d) < 20) {
      draw_plot_message("未生成暴露分布图", c("连续暴露的有效取值不足。"))
      return(invisible(NULL))
    }
    if (!"weight" %in% names(d) || all(!is.finite(d$weight))) d$weight <- 1
    d$weight <- d$weight / mean(d$weight, na.rm = TRUE)
    med <- do.call(rbind, lapply(split(d, as.character(d$outcome_group)), function(one) {
      if (nrow(one) == 0) return(NULL)
      data.frame(outcome_group = one$outcome_group[[1]], med = stats::median(one$exposure_cont, na.rm = TRUE), stringsAsFactors = FALSE)
    }))
    ymax <- 0.08
    dens_test <- try(stats::density(d$exposure_cont[is.finite(d$exposure_cont)]), silent = TRUE)
    if (!inherits(dens_test, "try-error")) ymax <- max(dens_test$y, na.rm = TRUE) * 1.22
    xmin <- min(d$exposure_cont, na.rm = TRUE)
    xmax <- max(d$exposure_cont, na.rm = TRUE)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = exposure_cont, weight = weight, colour = outcome_group, fill = outcome_group)) +
      ggplot2::geom_density(alpha = 0.28, linewidth = 1.35 * st$line_mult, adjust = 1.0) +
      ggplot2::geom_vline(data = med, ggplot2::aes(xintercept = med, colour = outcome_group), linewidth = 0.95, linetype = "22", show.legend = FALSE) +
      ggplot2::scale_colour_manual(values = c("未发生" = primary_col, "结局发生" = accent_col)) +
      ggplot2::scale_fill_manual(values = c("未发生" = scales::alpha(primary_col, 0.30), "结局发生" = scales::alpha(accent_col, 0.24))) +
      ggplot2::annotate("segment", x = xmin, xend = xmax * 1.02, y = 0, yend = 0, arrow = grid::arrow(type = "closed", length = arrow_len), linewidth = 0.65, colour = th$ink) +
      ggplot2::annotate("segment", x = xmin, xend = xmin, y = 0, yend = ymax * 1.02, arrow = grid::arrow(type = "closed", length = arrow_len), linewidth = 0.65, colour = th$ink) +
      ggplot2::labs(
        title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "暴露分布图" else "Exposure distribution by outcome",
        subtitle = if (isTRUE(preview)) "密度曲线按结局分组；虚线为组内中位数。" else NULL,
        x = clean$exposure_label,
        y = "Weighted density"
      ) +
      publication_theme(base_size = base_size, grid_y = TRUE) +
      ggplot2::theme(axis.line = ggplot2::element_blank(), legend.position = "top", plot.margin = if (isTRUE(preview)) ggplot2::margin(26, 22, 18, 18) else ggplot2::margin(30, 26, 24, 22)) +
      ggplot2::coord_cartesian(ylim = c(0, ymax), clip = "off")
    print(p)
    return(invisible(NULL))
  }
  d <- df[!is.na(df$exposure_group) & !is.na(df$outcome_group), , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("未生成暴露分布图", c("当前数据缺少暴露分组或结局分组。"))
    return(invisible(NULL))
  }
  if (!"weight" %in% names(d) || all(!is.finite(d$weight))) d$weight <- 1
  tab <- stats::aggregate(d$weight, by = list(exposure_group = d$exposure_group, outcome_group = d$outcome_group), FUN = sum, na.rm = TRUE)
  names(tab)[3] <- "w"
  total <- stats::aggregate(tab$w, by = list(exposure_group = tab$exposure_group), FUN = sum, na.rm = TRUE)
  names(total)[2] <- "total"
  tab <- merge(tab, total, by = "exposure_group", all.x = TRUE)
  tab$prop <- ifelse(tab$total > 0, tab$w / tab$total, NA_real_)
  p <- ggplot2::ggplot(tab, ggplot2::aes(x = exposure_group, y = prop, fill = outcome_group)) +
    ggplot2::geom_col(width = pick_val(st$bar_width, 0.58), colour = "#FFFFFF", linewidth = 0.55) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_pct(prop, 1)), position = ggplot2::position_stack(vjust = 0.5), colour = "#FFFFFF", fontface = "bold", size = if (isTRUE(preview)) 3.2 else 3.9, family = sci_gg_family()) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1.06), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::scale_fill_manual(values = c("未发生" = primary_col, "结局发生" = accent_col)) +
    ggplot2::annotate("segment", x = 0.55, xend = length(unique(tab$exposure_group)) + 0.42, y = 0, yend = 0, arrow = grid::arrow(type = "closed", length = arrow_len), linewidth = 0.65, colour = th$ink) +
    ggplot2::annotate("segment", x = 0.55, xend = 0.55, y = 0, yend = 1.03, arrow = grid::arrow(type = "closed", length = arrow_len), linewidth = 0.65, colour = th$ink) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "暴露分布图" else "Outcome composition by exposure group",
      subtitle = if (isTRUE(preview)) "每个暴露组内的加权结局构成。" else NULL,
      x = NULL,
      y = "Weighted proportion"
    ) +
    publication_theme(base_size = base_size, grid_y = TRUE) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(face = "bold"), axis.line = ggplot2::element_blank(), plot.margin = if (isTRUE(preview)) ggplot2::margin(26, 22, 18, 18) else ggplot2::margin(30, 26, 24, 22)) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_missingness_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  clean <- result$clean
  df <- clean$cleaned
  if (!is.null(df$age)) {
    adult <- !is.na(df$age) & df$age >= clean$min_age
    if (sum(adult, na.rm = TRUE) >= 10) df <- df[adult, , drop = FALSE]
  }
  label_map <- c(
    age = "年龄", sex = "性别", race = "种族", pir = "收入贫困比", weight = "权重",
    exposure_cont = "暴露变量", exposure = "暴露分组", outcome = "结局变量",
    bmi = "BMI", uric_acid = "尿酸", hba1c = "HbA1c", glucose = "血糖",
    sbp = "收缩压", dbp = "舒张压", smoker = "吸烟", diabetes_self = "糖尿病",
    self_hbp = "自报高血压", hbp_med = "高血压服药", psu = "PSU", strata = "Strata"
  )
  vars <- unique(c("age", "sex", "weight", "exposure_cont", "outcome", clean$model_covars, "bmi", "sbp", "dbp", "smoker", "psu", "strata"))
  vars <- vars[vars %in% names(df)]
  vars <- vars[vapply(vars, function(v) length(df[[v]]) > 0, logical(1))]
  if (length(vars) == 0) {
    draw_plot_message("未生成缺失图", c("当前数据没有可检查的字段。"))
    return(invisible(NULL))
  }
  d <- data.frame(
    variable = vars,
    label = vapply(vars, function(v) if (v %in% names(label_map)) label_map[[v]] else sub("^cov_[0-9]+_", "", v), character(1)),
    missing = vapply(vars, function(v) mean(is.na(df[[v]])), numeric(1)),
    stringsAsFactors = FALSE
  )
  d <- d[order(d$missing, decreasing = TRUE), , drop = FALSE]
  d <- head(d, if (isTRUE(preview)) 10 else 14)
  d$complete <- 1 - d$missing
  d$label <- factor(d$label, levels = rev(d$label))
  long <- rbind(
    data.frame(label = d$label, status = "完整", prop = d$complete, missing = d$missing, stringsAsFactors = FALSE),
    data.frame(label = d$label, status = "缺失", prop = d$missing, missing = d$missing, stringsAsFactors = FALSE)
  )
  long$status <- factor(long$status, levels = c("完整", "缺失"))
  th <- sci_theme(st$theme)
  base_size <- if (isTRUE(preview)) 11 else 14
  bar_w <- pick_val(st$bar_width, 0.66)
  bar_a <- pick_val(st$alpha, 0.94)
  complete_col <- pick_col(st$color_a, th$teal)
  missing_col <- pick_col(st$color_b, "#F59E0B")
  p <- ggplot2::ggplot(long, ggplot2::aes(x = prop, y = label, fill = status)) +
    ggplot2::geom_col(width = bar_w, alpha = bar_a, colour = "#FFFFFF", linewidth = 0.25) +
    ggplot2::geom_text(
      data = d,
      ggplot2::aes(x = 0.02, y = label, label = paste0("缺失 ", fmt_pct(missing, 0))),
      inherit.aes = FALSE,
      hjust = 0,
      colour = th$ink,
      fontface = "bold",
      size = if (isTRUE(preview)) 2.85 else 3.4,
      family = sci_gg_family()
    ) +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::scale_fill_manual(values = c("完整" = complete_col, "缺失" = missing_col)) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "变量完整率" else "Variable completeness profile",
      subtitle = if (isTRUE(preview)) "绿色为完整记录，橙色为缺失记录。" else paste0("Adult sample before key-variable exclusion, N=", fmt_int(nrow(df))),
      x = "Record proportion",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "High missingness should be discussed in data cleaning and limitations."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(legend.position = "top", axis.text.y = ggplot2::element_text(face = "bold")) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_flow_plot <- function(result, preview = FALSE, style = list()) {
  st <- resolve_style(style)
  d <- result$flow
  th <- sci_theme(st$theme)
  title_text <- if (!is.null(st$title)) st$title else "Figure 1. NHANES participant selection flow"
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = sci_font())))
  on.exit(grid::popViewport(), add = TRUE)
  grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))
  grid::grid.roundrect(x = 0.5, y = 0.5, width = 0.95, height = 0.92, r = grid::unit(12, "pt"), gp = grid::gpar(fill = "#F9FCFE", col = "#E5EDF5", lwd = 1.1))
  grid::grid.text(title_text, x = 0.07, y = 0.93, just = "left", gp = grid::gpar(col = th$ink, fontsize = if (isTRUE(preview)) 16 else 18, fontface = "bold"))
  grid::grid.text("Transparent sample construction from raw merged data to analysis-ready cohort", x = 0.07, y = 0.887, just = "left", gp = grid::gpar(col = th$muted, fontsize = if (isTRUE(preview)) 8.8 else 9.8))
  n <- nrow(d)
  y_positions <- if (n == 1) 0.50 else seq(0.76, 0.27, length.out = n)
  fills <- c("#F4FAF8", "#F4F6FF", "#FFF7EF", "#EFF8F4", "#F8F5FE")
  borders <- c(th$teal2, "#A7B4E8", th$coral2, "#6EB79E", "#BBA8E6")
  for (i in seq_len(n)) {
    y <- y_positions[i]
    border_col <- borders[(i - 1) %% length(borders) + 1]
    fill_col <- fills[(i - 1) %% length(fills) + 1]
    grid::grid.roundrect(x = 0.5, y = y, width = 0.78, height = 0.118, r = grid::unit(10, "pt"), gp = grid::gpar(fill = fill_col, col = border_col, lwd = 1.3))
    grid::grid.circle(x = 0.17, y = y, r = 0.026, gp = grid::gpar(fill = "#FFFFFF", col = border_col, lwd = 1.3))
    grid::grid.text(sprintf("%02d", i), x = 0.17, y = y, gp = grid::gpar(col = th$coral, fontsize = 10.8, fontface = "bold"))
    grid::grid.text(grid_label(d$步骤[[i]], 14), x = 0.225, y = y + 0.022, just = "left", gp = grid::gpar(col = th$ink, fontsize = 11.8, fontface = "bold", lineheight = 1.0))
    grid::grid.text(paste0("N = ", fmt_int(d$N[[i]])), x = 0.225, y = y - 0.028, just = "left", gp = grid::gpar(col = th$coral, fontsize = 11.8, fontface = "bold"))
    grid::grid.text(grid_label(d$说明[[i]], 26), x = 0.47, y = y + 0.016, just = "left", gp = grid::gpar(col = "#506873", fontsize = 8.6, lineheight = 1.04))
    exclusion <- d$排除[[i]]
    if (nzchar(exclusion)) {
      grid::grid.roundrect(x = 0.70, y = y - 0.028, width = 0.30, height = 0.028, r = grid::unit(6, "pt"), gp = grid::gpar(fill = "#FFF8F1", col = "#F2D7C2", lwd = 0.8))
      grid::grid.text(grid_label(exclusion, 26), x = 0.565, y = y - 0.028, just = "left", gp = grid::gpar(col = "#9B572A", fontsize = 7.8, lineheight = 1.0))
    }
    if (i < n) {
      grid::grid.segments(x0 = 0.5, y0 = y - 0.067, x1 = 0.5, y1 = y_positions[i + 1] + 0.067, arrow = grid::arrow(length = grid::unit(6, "pt"), type = "closed"), gp = grid::gpar(col = "#8BA59F", lwd = 1.4))
    }
  }
  grid::grid.roundrect(x = 0.5, y = 0.095, width = 0.82, height = 0.065, r = grid::unit(8, "pt"), gp = grid::gpar(fill = "#FFFFFF", col = "#E6EEF2"))
  grid::grid.text("Audit the exclusion counts before manuscript submission.", x = 0.10, y = 0.095, just = "left", gp = grid::gpar(col = th$muted, fontsize = 8.5))
}

sci_par <- function(mar) {
  par(mar = mar, bg = th$paper, family = sci_font(), las = 1, xaxs = "r", yaxs = "r", cex.axis = 0.95, cex.lab = 1.02)
}

draw_rcs_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  rcs <- result$rcs
  clean <- result$clean
  th <- sci_theme(st$theme)
  if (!isTRUE(rcs$ok)) {
    draw_plot_message("未生成 RCS 曲线", c("当前样本不适合绘制稳定 RCS 曲线。", "请选择连续暴露并检查模型收敛情况。"))
    return(invisible(NULL))
  }
  d <- rcs$data
  d <- d[is.finite(d$x) & is.finite(d$or) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) < 10) {
    draw_plot_message("未生成 RCS 曲线", c("有效曲线点太少，无法生成稳定图形。"))
    return(invisible(NULL))
  }
  ylim <- range(c(d$low, d$high, 1), na.rm = TRUE)
  ylim[1] <- max(0.35, ylim[1] * 0.92)
  ylim[2] <- max(1.45, ylim[2] * 1.12)
  d$low_clip <- pmax(d$low, ylim[1])
  d$high_clip <- pmin(d$high, ylim[2])
  rug_x <- if ("exposure_cont" %in% names(clean$analysis)) clean$analysis$exposure_cont else numeric(0)
  rug_x <- rug_x[is.finite(rug_x)]
  if (length(rug_x) > 180) rug_x <- rug_x[unique(round(seq(1, length(rug_x), length.out = 180)))]
  ribbon_col <- pick_col(st$color_a, "#F5D2BA")
  curve_col <- pick_col(st$color_b, "#BF4E30")
  base_size <- if (isTRUE(preview)) 11 else 14
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = or)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low_clip, ymax = high_clip), fill = ribbon_col, alpha = 0.28, colour = NA) +
    ggplot2::geom_hline(yintercept = 1, colour = th$navy, linewidth = 0.75, linetype = "22") +
    ggplot2::geom_line(colour = curve_col, linewidth = 1.45 * st$line_mult, lineend = "round") +
    ggplot2::geom_rug(data = data.frame(x = rug_x), ggplot2::aes(x = x), inherit.aes = FALSE, sides = "b", alpha = 0.14, colour = th$navy, linewidth = 0.28) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "RCS 曲线" else "Restricted cubic spline",
      subtitle = if (isTRUE(preview)) paste0(clean$exposure_label, "  |  ", clean$outcome_label, "  |  P non-linearity = ", fmt_p(rcs$p_non_linear)) else NULL,
      x = clean$exposure_label,
      y = "Odds ratio (95% CI)"
    ) +
    publication_theme(base_size = base_size, grid_y = TRUE) +
    ggplot2::theme(plot.margin = if (isTRUE(preview)) ggplot2::margin(26, 22, 18, 18) else ggplot2::margin(30, 26, 24, 22))
  if (is.finite(rcs$reference)) {
    p <- p +
      ggplot2::annotate("point", x = rcs$reference, y = 1, shape = 21, size = if (isTRUE(preview)) 3.8 else 4.6, fill = th$navy, colour = "#FFFFFF", stroke = 0.9) +
      ggplot2::annotate("label", x = rcs$reference, y = min(ylim[2], 1 + 0.16 * diff(ylim)), label = "Reference", fill = "#FFFFFF", colour = th$navy, linewidth = 0.25, size = if (isTRUE(preview)) 2.7 else 3.2, family = sci_gg_family())
  }
  print(p)
}

draw_forest_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  d <- result$forest
  d <- d[is.finite(d$OR) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  th <- sci_theme(st$theme)
  if (nrow(d) == 0) {
    draw_plot_message("未生成森林图", c("亚组模型未能稳定估计。", "请检查稀疏亚组和模型收敛。"))
    return(invisible(NULL))
  }
  d$亚组 <- as.character(d$亚组)
  labv <- short_label(d$亚组, if (isTRUE(preview)) 18 else 24)
  d$亚组2 <- factor(labv, levels = rev(labv))
  d$label <- paste0(fmt_num(d$OR, 2), " (", fmt_num(d$low, 2), "-", fmt_num(d$high, 2), ")")
  d$shape_group <- ifelse(grepl("^Overall$|总体|总计", d$亚组, ignore.case = TRUE), "overall", "subgroup")
  if (!"N" %in% names(d) || !any(is.finite(d$N))) d$N <- 1
  xmin <- max(0.05, min(c(1, d$low), na.rm = TRUE) / 1.3)
  xmax <- max(c(1.25, d$high), na.rm = TRUE) * 1.75
  ticks <- sci_or_breaks(c(xmin, xmax))
  text_x <- xmax * 0.96
  seg_col <- pick_col(st$color_a, th$teal)
  pt_fill <- pick_col(st$color_b, th$coral)
  p <- ggplot2::ggplot(d, ggplot2::aes(y = 亚组2)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.75, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = 亚组2), colour = seg_col, linewidth = 1.05 * st$line_mult, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = OR, size = sqrt(pmax(N, 1)), shape = shape_group), fill = pt_fill, colour = "#FFFFFF", stroke = 0.9) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = label), hjust = 1, colour = th$ink, size = if (isTRUE(preview)) 2.9 else 3.45, family = sci_gg_family()) +
    ggplot2::scale_shape_manual(values = c(overall = 23, subgroup = 21)) +
    ggplot2::scale_size_continuous(range = c(3.8, 6.2) * st$point_mult) +
    ggplot2::scale_x_log10(limits = c(xmin, xmax), breaks = ticks, labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "森林图" else "Subgroup forest plot",
      subtitle = if (isTRUE(preview)) "不同亚组的 OR 与 95% CI。" else NULL,
      x = "Odds ratio (95% CI), log scale",
      y = NULL
    ) +
    publication_theme(base_size = if (isTRUE(preview)) 11 else 14) +
    ggplot2::theme(legend.position = "none", panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(face = "bold"), plot.margin = if (isTRUE(preview)) ggplot2::margin(26, 28, 18, 18) else ggplot2::margin(30, 32, 24, 22)) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

extract_or_ci <- function(x) {
  nums <- regmatches(as.character(x), gregexpr("[-+]?[0-9]*\\.?[0-9]+", as.character(x)))
  out <- t(vapply(nums, function(v) {
    val <- suppressWarnings(as.numeric(v))
    if (length(val) < 3) return(c(NA_real_, NA_real_, NA_real_))
    val[1:3]
  }, numeric(3)))
  colnames(out) <- c("or", "low", "high")
  as.data.frame(out)
}

draw_sensitivity_plot <- function(result, preview = FALSE, style = list()) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  st <- resolve_style(style)
  tab <- result$sensitivity
  ci_col <- grep("OR", names(tab), value = TRUE)[1]
  if (is.na(ci_col)) {
    draw_plot_message("未生成敏感性图", c("敏感性分析表中没有 OR 结果。"))
    return(invisible(NULL))
  }
  nums <- extract_or_ci(tab[[ci_col]])
  d <- cbind(tab, nums)
  scheme_col <- grep("方案|敏感", names(tab), value = TRUE)[1] %||% names(tab)[1]
  d <- d[is.finite(d$or) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("未生成敏感性图", c("当前敏感性分析没有可用 OR/CI。"))
    return(invisible(NULL))
  }
  th <- sci_theme(st$theme)
  labv <- short_label(d[[scheme_col]], if (isTRUE(preview)) 18 else 24)
  d$scheme <- factor(labv, levels = rev(labv))
  d$label <- paste0(fmt_num(d$or, 2), " (", fmt_num(d$low, 2), "-", fmt_num(d$high, 2), ")")
  xmin <- max(0.05, min(c(1, d$low), na.rm = TRUE) / 1.3)
  xmax <- max(c(1.25, d$high), na.rm = TRUE) * 1.75
  text_x <- xmax * 0.95
  seg_col <- pick_col(st$color_a, th$teal)
  pt_fill <- pick_col(st$color_b, th$coral)
  p <- ggplot2::ggplot(d, ggplot2::aes(y = scheme)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = scheme), colour = seg_col, linewidth = 1.0 * st$line_mult, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = or), shape = 21, size = (if (isTRUE(preview)) 4.4 else 5.4) * st$point_mult, fill = pt_fill, colour = "#FFFFFF", stroke = 0.85) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = label), hjust = 1, colour = th$ink, size = if (isTRUE(preview)) 2.85 else 3.4, family = sci_gg_family()) +
    ggplot2::scale_x_log10(limits = c(xmin, xmax), breaks = sci_or_breaks(c(xmin, xmax)), labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::labs(
      title = if (!is.null(st$title)) st$title else if (isTRUE(preview)) "敏感性森林图" else "Sensitivity analysis forest plot",
      subtitle = if (isTRUE(preview)) "不同清洗/建模方案下的 OR 与 95% CI。" else NULL,
      x = "Odds ratio (95% CI), log scale",
      y = NULL
    ) +
    publication_theme(base_size = if (isTRUE(preview)) 11 else 14) +
    ggplot2::theme(legend.position = "none", panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(face = "bold"), plot.margin = if (isTRUE(preview)) ggplot2::margin(26, 28, 18, 18) else ggplot2::margin(30, 32, 24, 22)) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}
