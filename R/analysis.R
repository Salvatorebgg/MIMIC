safe_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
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
  out[raw %in% c("no", "n", "false", "否", "无", "阴性", "0", "2") | num == 0] <- 0
  out
}

is_binary_like <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  if (length(raw) == 0) return(FALSE)
  num <- suppressWarnings(as.numeric(raw))
  uniq_raw <- unique(raw)
  uniq_num <- unique(num[is.finite(num)])
  known <- c("yes", "y", "true", "是", "有", "阳性", "no", "n", "false", "否", "无", "阴性", "0", "1", "2")
  length(uniq_raw) <= 4 && (all(uniq_raw %in% known) || all(uniq_num %in% c(0, 1, 2)))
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
    cut <- stats::quantile(num, 0.75, na.rm = TRUE, names = FALSE)
    out[is.finite(num)] <- ifelse(num[is.finite(num)] >= cut, 1, 0)
  }
  out
}

pull_mapped <- function(data, mapping, key) {
  col <- mapping[[key]] %||% ""
  if (!nzchar(col) || !(col %in% names(data))) return(rep(NA, nrow(data)))
  data[[col]]
}

exposure_definition <- function(cleaned, exposure_type) {
  if (identical(exposure_type, "aki")) {
    x <- cleaned$aki_binary
    return(list(
      value = x,
      group = x,
      label = "AKI（KDIGO 肌酐标准）",
      group_label = "AKI 组",
      ref_label = "非 AKI 组",
      unit = "AKI vs 非 AKI",
      continuous = FALSE
    ))
  }
  if (identical(exposure_type, "sofa")) {
    x <- cleaned$sofa_score
    cut <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "SOFA 评分",
      group_label = paste0("高 SOFA 组（>=P75，约 ", fmt_num(cut, 1), "）"),
      ref_label = "较低 SOFA 组（<P75）",
      unit = "每升高 1 分",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "lactate")) {
    x <- cleaned$lactate
    cut <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "乳酸（mmol/L）",
      group_label = paste0("高乳酸组（>=P75，约 ", fmt_num(cut, 1), "）"),
      ref_label = "较低乳酸组（<P75）",
      unit = "每升高 1 mmol/L",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "creatinine")) {
    x <- cleaned$creatinine_max
    cut <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "最高肌酐（mg/dL）",
      group_label = paste0("高肌酐组（>=P75，约 ", fmt_num(cut, 1), "）"),
      ref_label = "较低肌酐组（<P75）",
      unit = "每升高 1 mg/dL",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "mv")) {
    x <- cleaned$mv_flag
    return(list(
      value = x,
      group = x,
      label = "机械通气",
      group_label = "机械通气组",
      ref_label = "非机械通气组",
      unit = "机械通气 vs 非机械通气",
      continuous = FALSE
    ))
  }
  if (identical(exposure_type, "vasopressor")) {
    x <- cleaned$vasopressor_flag
    return(list(
      value = x,
      group = x,
      label = "血管活性药物",
      group_label = "血管活性药物组",
      ref_label = "未使用血管活性药物组",
      unit = "血管活性药物 vs 未使用",
      continuous = FALSE
    ))
  }
  if (identical(exposure_type, "wbc")) {
    x <- cleaned$wbc
    cut <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
      label = "白细胞（K/uL）",
      group_label = paste0("高 WBC 组（>=P75，约 ", fmt_num(cut, 1), "）"),
      ref_label = "较低 WBC 组（<P75）",
      unit = "每升高 1 K/uL",
      continuous = TRUE
    ))
  }
  if (identical(exposure_type, "platelet")) {
    x <- cleaned$platelet
    cut <- stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE)
    return(list(
      value = x,
      group = ifelse(!is.na(x), ifelse(x <= cut, 1, 0), NA),
      label = "血小板（K/uL）",
      group_label = paste0("低血小板组（<=P25，约 ", fmt_num(cut, 0), "）"),
      ref_label = "较高血小板组（>P25）",
      unit = "每升高 1 K/uL",
      continuous = TRUE
    ))
  }
  # Default: use exposure column as continuous, split at P75
  x <- cleaned$exposure_cont
  if (!is.numeric(x) || all(is.na(x))) {
    x <- safe_numeric(cleaned$exposure_cont)
  }
  cut <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
  list(
    value = x,
    group = ifelse(!is.na(x), ifelse(x >= cut, 1, 0), NA),
    label = exposure_type,
    group_label = paste0("高值组（>=P75，约 ", fmt_num(cut, 1), "）"),
    ref_label = "较低值组（<P75）",
    unit = paste0(exposure_type, " 每升高 1 单位"),
    continuous = TRUE
  )
}

outcome_definition <- function(cleaned, outcome_type) {
  if (identical(outcome_type, "icu_death")) {
    return(list(value = cleaned$icu_death, label = "ICU 内死亡", binary = TRUE, time_col = cleaned$icu_los_hours))
  }
  if (identical(outcome_type, "hosp_death")) {
    return(list(value = cleaned$hosp_death, label = "院内死亡", binary = TRUE, time_col = cleaned$hosp_los_days))
  }
  if (identical(outcome_type, "death_28d")) {
    return(list(value = cleaned$death_28d, label = "28-day mortality", binary = TRUE, time_col = cleaned$icu_los_hours / 24))
  }
  if (identical(outcome_type, "death_90d")) {
    return(list(value = cleaned$death_90d, label = "90-day mortality", binary = TRUE, time_col = cleaned$icu_los_hours / 24))
  }
  if (identical(outcome_type, "aki")) {
    return(list(value = cleaned$aki_binary, label = "AKI 发生", binary = TRUE, time_col = NULL))
  }
  if (identical(outcome_type, "mv")) {
    return(list(value = cleaned$mv_flag, label = "机械通气", binary = TRUE, time_col = NULL))
  }
  list(value = cleaned$icu_death, label = "ICU 内死亡", binary = TRUE, time_col = cleaned$icu_los_hours)
}

clean_mimic_data <- function(data, mapping, exposure_type, outcome_type, min_age = 18) {
  n <- nrow(data)

  cleaned <- data.frame(
    subject_id = pull_mapped(data, mapping, "subject_id"),
    hadm_id = pull_mapped(data, mapping, "hadm_id"),
    stay_id = pull_mapped(data, mapping, "stay_id"),
    age = safe_numeric(pull_mapped(data, mapping, "age")),
    sex = as.factor(pull_mapped(data, mapping, "sex")),
    race = as.factor(pull_mapped(data, mapping, "race")),
    sofa_score = safe_numeric(pull_mapped(data, mapping, "sofa")),
    apsiii_score = safe_numeric(pull_mapped(data, mapping, "apsiii")),
    creatinine_max = safe_numeric(pull_mapped(data, mapping, "creatinine")),
    baseline_creatinine = safe_numeric(pull_mapped(data, mapping, "baseline_creatinine")),
    bun = safe_numeric(pull_mapped(data, mapping, "bun")),
    wbc = safe_numeric(pull_mapped(data, mapping, "wbc")),
    platelet = safe_numeric(pull_mapped(data, mapping, "platelet")),
    hemoglobin = safe_numeric(pull_mapped(data, mapping, "hemoglobin")),
    lactate = safe_numeric(pull_mapped(data, mapping, "lactate")),
    sodium = safe_numeric(pull_mapped(data, mapping, "sodium")),
    potassium = safe_numeric(pull_mapped(data, mapping, "potassium")),
    bilirubin = safe_numeric(pull_mapped(data, mapping, "bilirubin")),
    glucose = safe_numeric(pull_mapped(data, mapping, "glucose")),
    heart_rate = safe_numeric(pull_mapped(data, mapping, "heart_rate")),
    sbp = safe_numeric(pull_mapped(data, mapping, "sbp")),
    dbp = safe_numeric(pull_mapped(data, mapping, "dbp")),
    map = safe_numeric(pull_mapped(data, mapping, "map")),
    resp_rate = safe_numeric(pull_mapped(data, mapping, "resp_rate")),
    temperature = safe_numeric(pull_mapped(data, mapping, "temperature")),
    spo2 = safe_numeric(pull_mapped(data, mapping, "spo2")),
    fio2 = safe_numeric(pull_mapped(data, mapping, "fio2")),
    hypertension = as_binary_auto(pull_mapped(data, mapping, "hypertension")),
    diabetes = as_binary_auto(pull_mapped(data, mapping, "diabetes")),
    chf = as_binary_auto(pull_mapped(data, mapping, "chf")),
    ckd = as_binary_auto(pull_mapped(data, mapping, "ckd")),
    copd = as_binary_auto(pull_mapped(data, mapping, "copd")),
    smoking = as_binary_auto(pull_mapped(data, mapping, "smoking")),
    aki_binary = as_binary_auto(pull_mapped(data, mapping, "aki_binary")),
    aki_stage = safe_numeric(pull_mapped(data, mapping, "aki_stage")),
    icu_death = as_binary_auto(pull_mapped(data, mapping, "icu_death")),
    hosp_death = as_binary_auto(pull_mapped(data, mapping, "hosp_death")),
    death_28d = as_binary_auto(pull_mapped(data, mapping, "death_28d")),
    death_90d = as_binary_auto(pull_mapped(data, mapping, "death_90d")),
    icu_los_hours = safe_numeric(pull_mapped(data, mapping, "icu_los_hours")),
    hosp_los_days = safe_numeric(pull_mapped(data, mapping, "hosp_los_days")),
    mv_flag = as_binary_auto(pull_mapped(data, mapping, "mv_flag")),
    vasopressor_flag = as_binary_auto(pull_mapped(data, mapping, "vasopressor_flag")),
    stringsAsFactors = FALSE
  )

  cleaned$sex_f <- ifelse(toupper(as.character(cleaned$sex)) %in% c("F", "FEMALE"), 1L,
                          ifelse(toupper(as.character(cleaned$sex)) %in% c("M", "MALE"), 0L, NA_integer_))
  if (all(is.na(cleaned$death_28d))) cleaned$death_28d <- cleaned$hosp_death
  if (all(is.na(cleaned$death_90d))) cleaned$death_90d <- ifelse(!is.na(cleaned$hosp_death), cleaned$hosp_death, cleaned$icu_death)

  # Fill missing subject_id
  if (all(is.na(cleaned$subject_id))) cleaned$subject_id <- seq_len(n)

  exp_def <- exposure_definition(cleaned, exposure_type)
  out_def <- outcome_definition(cleaned, outcome_type)

  cleaned$exposure_cont <- exp_def$value
  cleaned$exposure <- exp_def$group
  cleaned$outcome <- out_def$value

  adult <- !is.na(cleaned$age) & cleaned$age >= min_age
  key_complete <- adult & !is.na(cleaned$exposure_cont) & !is.na(cleaned$exposure) & !is.na(cleaned$outcome)
  analysis <- cleaned[key_complete, , drop = FALSE]

  analysis$exposure_group <- factor(ifelse(analysis$exposure == 1, exp_def$group_label, exp_def$ref_label), levels = c(exp_def$ref_label, exp_def$group_label))
  analysis$outcome_group <- factor(ifelse(analysis$outcome == 1, "结局发生", "未发生"), levels = c("未发生", "结局发生"))
  analysis$age_group <- factor(ifelse(!is.na(analysis$age) & analysis$age < 65, "Age <65 yrs", "Age >=65 yrs"), levels = c("Age <65 yrs", "Age >=65 yrs"))
  analysis$sofa_group <- factor(ifelse(!is.na(analysis$sofa_score) & analysis$sofa_score >= 8, "SOFA >=8", "SOFA <8"), levels = c("SOFA <8", "SOFA >=8"))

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
    outcome_label = out_def$label,
    exposure_type = exposure_type,
    outcome_type = outcome_type,
    missing_n = sum(adult, na.rm = TRUE) - nrow(analysis),
    time_col = out_def$time_col
  )
}

group_stats <- function(df, group_value = NULL) {
  if (is.null(group_value)) d <- df else d <- df[df$exposure == group_value, , drop = FALSE]
  data.frame(
    n = nrow(d),
    age = mean(d$age, na.rm = TRUE),
    age_sd = sd(d$age, na.rm = TRUE),
    female = mean(ifelse(d$sex == "F", 1, 0), na.rm = TRUE),
    sofa = mean(d$sofa_score, na.rm = TRUE),
    sofa_sd = sd(d$sofa_score, na.rm = TRUE),
    creatinine = mean(d$creatinine_max, na.rm = TRUE),
    creatinine_sd = sd(d$creatinine_max, na.rm = TRUE),
    lactate = mean(d$lactate, na.rm = TRUE),
    lactate_sd = sd(d$lactate, na.rm = TRUE),
    wbc = mean(d$wbc, na.rm = TRUE),
    wbc_sd = sd(d$wbc, na.rm = TRUE),
    platelet = mean(d$platelet, na.rm = TRUE),
    platelet_sd = sd(d$platelet, na.rm = TRUE),
    heart_rate = mean(d$heart_rate, na.rm = TRUE),
    heart_rate_sd = sd(d$heart_rate, na.rm = TRUE),
    map = mean(d$map, na.rm = TRUE),
    map_sd = sd(d$map, na.rm = TRUE),
    hypertension = mean(d$hypertension, na.rm = TRUE),
    diabetes = mean(d$diabetes, na.rm = TRUE),
    chf = mean(d$chf, na.rm = TRUE),
    ckd = mean(d$ckd, na.rm = TRUE),
    copd = mean(d$copd, na.rm = TRUE),
    mv = mean(d$mv_flag, na.rm = TRUE),
    vasopressor = mean(d$vasopressor_flag, na.rm = TRUE),
    outcome = mean(d$outcome, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}

p_value_simple <- function(df, variable, binary = FALSE) {
  if (!variable %in% names(df)) return("")
  ok <- !is.na(df[[variable]]) & !is.na(df$exposure)
  if (sum(ok) < 10 || length(unique(df$exposure[ok])) < 2) return("")
  ans <- tryCatch({
    if (binary) {
      fmt_p(summary(glm(as.formula(paste(variable, "~ exposure")), data = df[ok, ], family = binomial()))$coefficients[2, 4])
    } else {
      fmt_p(summary(lm(as.formula(paste(variable, "~ exposure")), data = df[ok, ]))$coefficients[2, 4])
    }
  }, error = function(e) "")
  ans
}

build_table1 <- function(clean) {
  df <- clean$analysis
  if (!"sex_f" %in% names(df)) {
    df$sex_f <- ifelse(toupper(as.character(df$sex)) %in% c("F", "FEMALE"), 1L,
                       ifelse(toupper(as.character(df$sex)) %in% c("M", "MALE"), 0L, NA_integer_))
  }
  total <- group_stats(df)
  ref <- group_stats(df, 0)
  exp <- group_stats(df, 1)

  continuous_row <- function(label, var) {
    stat_str <- function(d) {
      if (!var %in% names(d) || nrow(d) == 0) return("")
      m <- mean(d[[var]], na.rm = TRUE)
      s <- sd(d[[var]], na.rm = TRUE)
      if (!is.finite(m)) return("")
      paste0(fmt_num(m, 1), " (", fmt_num(s, 1), ")")
    }
    data.frame(
      指标 = label,
      总体 = stat_str(df),
      参照组 = stat_str(df[df$exposure == 0, , drop = FALSE]),
      暴露组 = stat_str(df[df$exposure == 1, , drop = FALSE]),
      `P 值` = p_value_simple(df, var),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }

  binary_row <- function(label, var) {
    stat_str <- function(d) {
      if (!var %in% names(d) || nrow(d) == 0) return("")
      p <- mean(d[[var]], na.rm = TRUE)
      if (!is.finite(p)) return("")
      fmt_pct(p)
    }
    data.frame(
      指标 = label,
      总体 = stat_str(df),
      参照组 = stat_str(df[df$exposure == 0, , drop = FALSE]),
      暴露组 = stat_str(df[df$exposure == 1, , drop = FALSE]),
      `P 值` = p_value_simple(df, var, TRUE),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }

  rows <- list(
    data.frame(指标 = "纳入分析样本量", 总体 = as.character(total$n), 参照组 = as.character(ref$n), 暴露组 = as.character(exp$n), `P 值` = "", stringsAsFactors = FALSE, check.names = FALSE),
    continuous_row("年龄，均值（SD）", "age"),
    binary_row("女性，百分比", "sex_f"),
    continuous_row("SOFA 评分，均值（SD）", "sofa_score"),
    continuous_row("最高肌酐（mg/dL），均值（SD）", "creatinine_max"),
    continuous_row("乳酸（mmol/L），均值（SD）", "lactate"),
    continuous_row("白细胞（K/uL），均值（SD）", "wbc"),
    continuous_row("血小板（K/uL），均值（SD）", "platelet"),
    continuous_row("心率（bpm），均值（SD）", "heart_rate"),
    continuous_row("平均动脉压（mmHg），均值（SD）", "map"),
    binary_row("高血压，百分比", "hypertension"),
    binary_row("糖尿病，百分比", "diabetes"),
    binary_row("心衰，百分比", "chf"),
    binary_row("CKD，百分比", "ckd"),
    binary_row("COPD，百分比", "copd"),
    binary_row("机械通气，百分比", "mv_flag"),
    binary_row("血管活性药物，百分比", "vasopressor_flag"),
    binary_row(paste0(clean$outcome_label, "，百分比"), "outcome")
  )
  do.call(rbind, rows)
}

model_dataset <- function(df, covars) {
  vars <- unique(c("outcome", "exposure_cont", covars))
  vars <- vars[vars %in% names(df)]
  out <- df[complete.cases(df[, vars, drop = FALSE]), vars, drop = FALSE]
  out
}

fit_one_model <- function(df, covars, family = "quasibinomial") {
  mdf <- model_dataset(df, covars)
  if (nrow(mdf) < 30 || length(unique(mdf$outcome)) < 2 || length(unique(mdf$exposure_cont)) < 2) return(NULL)
  form <- as.formula(paste("outcome ~ exposure_cont", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  fit <- tryCatch(glm(form, data = mdf, family = family), error = function(e) NULL)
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
  cov2 <- c("age", "sex")
  cov2 <- cov2[cov2 %in% names(df)]
  cov3 <- c("age", "sex", "sofa_score", "hypertension", "diabetes", "chf", "ckd", "copd")
  if (clean$exposure_type %in% c("sofa")) cov3 <- setdiff(cov3, "sofa_score")
  cov3 <- cov3[cov3 %in% names(df)]

  models <- list(
    "Model 1 未校正" = cov1,
    "Model 2 人口学/严重程度校正" = cov2,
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
  ref <- group_stats(df, 0)
  exp <- group_stats(df, 1)
  data.frame(
    group = c(clean$exposure_ref_label, clean$exposure_group_label),
    prevalence = c(ref$outcome, exp$outcome),
    se = c(sqrt(ref$outcome * (1 - ref$outcome) / max(ref$n, 1)), sqrt(exp$outcome * (1 - exp$outcome) / max(exp$n, 1))),
    n = c(ref$n, exp$n),
    stringsAsFactors = FALSE
  )
}

build_flow_data <- function(clean) {
  adult_removed <- max(clean$raw_n - clean$adult_n, 0)
  key_removed <- max(clean$missing_n, 0)
  data.frame(
    步骤 = c("MIMIC 原始数据", "成人样本筛选", "关键变量完整", "最终分析集"),
    N = c(clean$raw_n, clean$adult_n, clean$analysis_n, clean$analysis_n),
    排除 = c("", paste0("排除年龄 <", clean$min_age, " 岁：", adult_removed), paste0("排除暴露/结局/年龄缺失：", key_removed), "进入 Table 1 与模型分析"),
    说明 = c("合并后的 patients + admissions + icustays + labevents + chartevents", "保留目标年龄人群", "保留暴露、结局和核心协变量可用者", "用于 Table 1、回归、KM、RCS、森林图和敏感性分析"),
    stringsAsFactors = FALSE
  )
}

build_rcs_data <- function(clean) {
  df <- clean$analysis
  x <- df$exposure_cont
  rcs_label <- clean$exposure_label
  rcs_note <- "primary exposure"
  if (!is.numeric(x) || length(unique(x[is.finite(x)])) < 8) {
    candidates <- switch(
      clean$exposure_type,
      aki = c("creatinine_max", "lactate", "sofa_score"),
      mv = c("fio2", "sofa_score", "lactate"),
      vasopressor = c("lactate", "map", "sofa_score"),
      c("lactate", "creatinine_max", "sofa_score", "wbc", "platelet")
    )
    picked <- ""
    for (candidate in candidates) {
      if (candidate %in% names(df)) {
        vals <- safe_numeric(df[[candidate]])
        if (length(unique(vals[is.finite(vals)])) >= 8) {
          x <- vals
          picked <- candidate
          break
        }
      }
    }
    if (!nzchar(picked)) {
      return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
    }
    surrogate_labels <- c(
      creatinine_max = "最高肌酐",
      lactate = "乳酸",
      sofa_score = "SOFA 评分",
      fio2 = "FiO2",
      map = "平均动脉压",
      wbc = "白细胞",
      platelet = "血小板"
    )
    marker_label <- if (picked %in% names(surrogate_labels)) surrogate_labels[[picked]] else mimic_var_label(picked)
    rcs_label <- paste0(marker_label, "（", clean$exposure_label, "的连续底层指标）")
    rcs_note <- paste0("surrogate continuous marker: ", picked)
  }
  if (!is.numeric(x)) {
    return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
  }
  covars <- c("age", "sex", "sofa_score")
  covars <- covars[covars %in% names(df)]
  covars <- covars[!vapply(covars, function(v) identical(safe_numeric(df[[v]]), safe_numeric(x)), logical(1))]
  df$exposure_cont <- x
  mdf <- model_dataset(df, covars)
  if (nrow(mdf) < 80 || length(unique(mdf$exposure_cont)) < 8) {
    return(list(ok = FALSE, data = data.frame(), p_non_linear = NA_real_))
  }
  linear_form <- as.formula(paste("outcome ~ exposure_cont", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  spline_form <- as.formula(paste("outcome ~ splines::ns(exposure_cont, df = 4)", if (length(covars) > 0) paste("+", paste(covars, collapse = " + ")) else ""))
  fit_linear <- tryCatch(glm(linear_form, data = mdf, family = quasibinomial()), error = function(e) NULL)
  fit_spline <- tryCatch(glm(spline_form, data = mdf, family = quasibinomial()), error = function(e) NULL)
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
  list(ok = TRUE, data = data, p_non_linear = p_non, reference = ref, label = rcs_label, note = rcs_note, rug = mdf$exposure_cont)
}

subgroup_fit <- function(df, filter_expr, label) {
  d <- df[filter_expr, , drop = FALSE]
  res <- fit_one_model(d, c("age", "sex", "sofa_score"))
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
    subgroup_fit(df, df$sex == "M", "Sex: Male"),
    subgroup_fit(df, df$sex == "F", "Sex: Female"),
    subgroup_fit(df, df$age < 65, "Age: <65 yrs"),
    subgroup_fit(df, df$age >= 65, "Age: >=65 yrs"),
    subgroup_fit(df, !is.na(df$sofa_score) & df$sofa_score < 8, "SOFA: <8"),
    subgroup_fit(df, !is.na(df$sofa_score) & df$sofa_score >= 8, "SOFA: >=8"),
    subgroup_fit(df, !is.na(df$aki_binary) & df$aki_binary == 0, "AKI: No"),
    subgroup_fit(df, !is.na(df$aki_binary) & df$aki_binary == 1, "AKI: Yes"),
    subgroup_fit(df, !is.na(df$mv_flag) & df$mv_flag == 0, "MV: No"),
    subgroup_fit(df, !is.na(df$mv_flag) & df$mv_flag == 1, "MV: Yes")
  )
  do.call(rbind, rows)
}

build_sensitivity_table <- function(clean) {
  df <- clean$analysis
  primary_covars <- c("age", "sex", "sofa_score", "hypertension", "diabetes", "chf", "ckd", "copd")
  if (clean$exposure_type %in% c("sofa")) primary_covars <- setdiff(primary_covars, "sofa_score")
  primary_covars <- primary_covars[primary_covars %in% names(df)]
  light_covars <- c("age", "sex")
  light_covars <- light_covars[light_covars %in% names(df)]
  primary <- fit_one_model(df, primary_covars)
  if (is.numeric(df$exposure_cont)) {
    q <- stats::quantile(df$exposure_cont, c(0.01, 0.99), na.rm = TRUE)
    no_extreme <- fit_one_model(df[df$exposure_cont >= q[1] & df$exposure_cont <= q[2], ], primary_covars)
  } else {
    no_extreme <- NULL
  }
  no_chf <- fit_one_model(df, setdiff(primary_covars, "chf"))
  light <- fit_one_model(df, light_covars)

  row_from <- function(name, res, note) {
    if (is.null(res)) return(data.frame(敏感性方案 = name, N = NA, `OR (95% CI)` = "无法估计", 结论 = note, stringsAsFactors = FALSE, check.names = FALSE))
    data.frame(敏感性方案 = name, N = res$n, `OR (95% CI)` = paste0(fmt_num(res$or, 2), " (", fmt_num(res$low, 2), " - ", fmt_num(res$high, 2), ")"), 结论 = note, stringsAsFactors = FALSE, check.names = FALSE)
  }
  do.call(rbind, list(
    row_from("主分析：完全校正", primary, "核心结果"),
    row_from("排除暴露极端 1%", no_extreme, "检验极端值影响"),
    row_from("不校正 CHF", no_chf, "检验潜在过度校正"),
    row_from("轻校正：仅年龄性别", light, "检验协变量驱动")
  ))
}

mimic_var_label <- function(x) {
  labels <- c(
    age = "Age", sex_f = "Female", sofa_score = "SOFA", apsiii_score = "APS-III",
    creatinine_max = "Creatinine", baseline_creatinine = "Baseline creatinine", bun = "BUN",
    wbc = "WBC", platelet = "Platelet", hemoglobin = "Hemoglobin", lactate = "Lactate",
    sodium = "Sodium", potassium = "Potassium", bilirubin = "Bilirubin", glucose = "Glucose",
    heart_rate = "Heart rate", sbp = "Systolic BP", dbp = "Diastolic BP", map = "MAP",
    resp_rate = "Respiratory rate", temperature = "Temperature", spo2 = "SpO2", fio2 = "FiO2",
    hypertension = "Hypertension", diabetes = "Diabetes", chf = "Heart failure", ckd = "CKD",
    copd = "COPD", smoking = "Smoking", aki_binary = "AKI", mv_flag = "Mechanical ventilation",
    vasopressor_flag = "Vasopressor", outcome = "Outcome"
  )
  if (x %in% names(labels)) labels[[x]] else x
}

finite_mean <- function(x) {
  x <- safe_numeric(x)
  if (!any(is.finite(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

finite_median <- function(x) {
  x <- safe_numeric(x)
  if (!any(is.finite(x))) return(NA_real_)
  stats::median(x, na.rm = TRUE)
}

scale01 <- function(x, fallback = 0.5) {
  out <- rep(fallback, length(x))
  ok <- is.finite(x)
  if (sum(ok) == 0) return(out)
  rng <- range(x[ok], na.rm = TRUE)
  if (!is.finite(rng[1]) || !is.finite(rng[2]) || rng[1] == rng[2]) {
    out[ok] <- fallback
  } else {
    out[ok] <- (x[ok] - rng[1]) / (rng[2] - rng[1])
  }
  out
}

build_clinical_profile_table <- function(clean) {
  df <- clean$analysis
  defs <- data.frame(
    variable = c("age", "sofa_score", "apsiii_score", "creatinine_max", "lactate", "bun", "wbc", "platelet", "hemoglobin", "map", "spo2", "fio2"),
    label = c("Age", "SOFA", "APS-III", "Creatinine", "Lactate", "BUN", "WBC", "Platelet", "Hemoglobin", "MAP", "SpO2", "FiO2"),
    domain = c("Demography", "Severity", "Severity", "Renal", "Perfusion", "Renal", "Inflammation", "Coagulation", "Blood", "Vital signs", "Oxygenation", "Oxygenation"),
    unit = c("years", "points", "points", "mg/dL", "mmol/L", "mg/dL", "K/uL", "K/uL", "g/dL", "mmHg", "%", "%"),
    stringsAsFactors = FALSE
  )
  defs <- defs[defs$variable %in% names(df), , drop = FALSE]
  groups <- unique(as.character(stats::na.omit(df$exposure_group)))
  if (length(groups) == 0 || nrow(defs) == 0) return(data.frame())
  rows <- list()
  for (i in seq_len(nrow(defs))) {
    var <- defs$variable[[i]]
    vals <- numeric(0)
    tmp <- list()
    for (g in groups) {
      d <- df[as.character(df$exposure_group) == g, , drop = FALSE]
      value <- finite_median(d[[var]])
      vals <- c(vals, value)
      tmp[[length(tmp) + 1]] <- data.frame(
        metric = defs$label[[i]],
        domain = defs$domain[[i]],
        unit = defs$unit[[i]],
        group = g,
        value = value,
        n = sum(is.finite(safe_numeric(d[[var]]))),
        label = ifelse(is.finite(value), fmt_num(value, 1), ""),
        stringsAsFactors = FALSE
      )
    }
    one <- do.call(rbind, tmp)
    one$scaled <- scale01(one$value, 0.55)
    rows[[length(rows) + 1]] <- one
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

build_support_profile_table <- function(clean) {
  df <- clean$analysis
  defs <- data.frame(
    variable = c("aki_binary", "mv_flag", "vasopressor_flag", "hypertension", "diabetes", "chf", "ckd", "copd", "smoking"),
    label = c("AKI", "Mechanical ventilation", "Vasopressor", "Hypertension", "Diabetes", "Heart failure", "CKD", "COPD", "Smoking"),
    domain = c("Organ support", "Organ support", "Organ support", "Comorbidity", "Comorbidity", "Comorbidity", "Comorbidity", "Comorbidity", "History"),
    stringsAsFactors = FALSE
  )
  defs <- defs[defs$variable %in% names(df), , drop = FALSE]
  groups <- unique(as.character(stats::na.omit(df$exposure_group)))
  if (length(groups) == 0 || nrow(defs) == 0) return(data.frame())
  rows <- list()
  for (i in seq_len(nrow(defs))) {
    for (g in groups) {
      d <- df[as.character(df$exposure_group) == g, , drop = FALSE]
      x <- safe_numeric(d[[defs$variable[[i]]]])
      ok <- !is.na(x)
      prop <- if (any(ok)) mean(x[ok] == 1, na.rm = TRUE) else NA_real_
      rows[[length(rows) + 1]] <- data.frame(
        variable = defs$variable[[i]],
        label = defs$label[[i]],
        domain = defs$domain[[i]],
        group = g,
        n = sum(ok),
        prop = prop,
        text = ifelse(is.finite(prop), fmt_pct(prop, 1), ""),
        stringsAsFactors = FALSE
      )
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

build_event_burden_table <- function(clean) {
  df <- clean$analysis
  rows <- list()
  add_row <- function(domain, label, keep) {
    keep <- keep & !is.na(keep)
    d <- df[keep, , drop = FALSE]
    if (nrow(d) < 10) return(NULL)
    events <- sum(d$outcome == 1, na.rm = TRUE)
    n <- sum(!is.na(d$outcome))
    rate <- if (n > 0) events / n else NA_real_
    data.frame(domain = domain, subgroup = label, n = n, events = events, rate = rate, text = fmt_pct(rate, 1), stringsAsFactors = FALSE)
  }
  rows[[length(rows) + 1]] <- add_row("Overall", "Overall", rep(TRUE, nrow(df)))
  for (g in unique(as.character(stats::na.omit(df$exposure_group)))) {
    rows[[length(rows) + 1]] <- add_row("Exposure", g, as.character(df$exposure_group) == g)
  }
  rows[[length(rows) + 1]] <- add_row("Age", "Age <65", df$age < 65)
  rows[[length(rows) + 1]] <- add_row("Age", "Age >=65", df$age >= 65)
  rows[[length(rows) + 1]] <- add_row("Severity", "SOFA <8", df$sofa_score < 8)
  rows[[length(rows) + 1]] <- add_row("Severity", "SOFA >=8", df$sofa_score >= 8)
  for (v in c("aki_binary", "mv_flag", "vasopressor_flag", "ckd", "chf")) {
    if (v %in% names(df)) {
      rows[[length(rows) + 1]] <- add_row(mimic_var_label(v), paste0(mimic_var_label(v), ": No"), safe_numeric(df[[v]]) == 0)
      rows[[length(rows) + 1]] <- add_row(mimic_var_label(v), paste0(mimic_var_label(v), ": Yes"), safe_numeric(df[[v]]) == 1)
    }
  }
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  out <- out[order(out$rate, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

build_severity_gradient_table <- function(clean) {
  df <- clean$analysis
  if (!all(c("age", "sofa_score", "outcome", "exposure_group") %in% names(df))) return(data.frame())
  df$age_band <- cut(df$age, breaks = c(-Inf, 54, 64, 74, Inf), labels = c("<55", "55-64", "65-74", "75+"))
  df$sofa_band <- cut(df$sofa_score, breaks = c(-Inf, 4, 7, 11, Inf), labels = c("0-4", "5-7", "8-11", "12+"))
  groups <- unique(as.character(stats::na.omit(df$exposure_group)))
  rows <- list()
  for (g in groups) {
    for (a in levels(df$age_band)) {
      for (s in levels(df$sofa_band)) {
        d <- df[as.character(df$exposure_group) == g & as.character(df$age_band) == a & as.character(df$sofa_band) == s, , drop = FALSE]
        n <- sum(!is.na(d$outcome))
        if (n < 5) next
        rate <- mean(d$outcome == 1, na.rm = TRUE)
        rows[[length(rows) + 1]] <- data.frame(group = g, age_band = a, sofa_band = s, n = n, rate = rate, label = paste0(fmt_pct(rate, 0), "\nN=", fmt_int(n)), stringsAsFactors = FALSE)
      }
    }
  }
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

build_biomarker_correlation_table <- function(clean) {
  df <- clean$analysis
  vars <- c("age", "sofa_score", "apsiii_score", "creatinine_max", "lactate", "bun", "wbc", "platelet", "hemoglobin", "map", "spo2", "fio2", "outcome")
  vars <- vars[vars %in% names(df)]
  vars <- vars[vapply(vars, function(v) sum(is.finite(safe_numeric(df[[v]]))) >= 20, logical(1))]
  if (length(vars) < 3) return(data.frame())
  mat <- as.data.frame(lapply(vars, function(v) safe_numeric(df[[v]])))
  names(mat) <- vars
  cor_mat <- suppressWarnings(stats::cor(mat, use = "pairwise.complete.obs"))
  idx <- expand.grid(var1 = vars, var2 = vars, stringsAsFactors = FALSE)
  idx$i <- match(idx$var1, vars)
  idx$j <- match(idx$var2, vars)
  idx <- idx[idx$i >= idx$j, , drop = FALSE]
  idx$r <- mapply(function(a, b) cor_mat[a, b], idx$var1, idx$var2)
  idx <- idx[is.finite(idx$r), , drop = FALSE]
  idx$label1 <- vapply(idx$var1, mimic_var_label, character(1))
  idx$label2 <- vapply(idx$var2, mimic_var_label, character(1))
  idx$text <- sprintf("%.2f", idx$r)
  idx
}

build_los_profile_table <- function(clean) {
  df <- clean$analysis
  rows <- list()
  if ("icu_los_hours" %in% names(df)) {
    rows[[length(rows) + 1]] <- data.frame(metric = "ICU LOS", value = safe_numeric(df$icu_los_hours) / 24, exposure_group = df$exposure_group, outcome_group = df$outcome_group, stringsAsFactors = FALSE)
  }
  if ("hosp_los_days" %in% names(df)) {
    rows[[length(rows) + 1]] <- data.frame(metric = "Hospital LOS", value = safe_numeric(df$hosp_los_days), exposure_group = df$exposure_group, outcome_group = df$outcome_group, stringsAsFactors = FALSE)
  }
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  out <- out[is.finite(out$value) & out$value > 0 & !is.na(out$exposure_group) & !is.na(out$outcome_group), , drop = FALSE]
  if (nrow(out) == 0) return(out)
  cap <- stats::quantile(out$value, 0.99, na.rm = TRUE, names = FALSE)
  out$value_plot <- pmin(out$value, cap)
  rownames(out) <- NULL
  out
}

method_note <- function(clean) {
  paste0(
    "本工作流按 MIMIC-IV ICU 研究常见顺序执行：先合并患者、入院、ICU 和实验室数据，再处理年龄、性别、SOFA、合并症、暴露和结局变量；",
    "Table 1 使用描述统计，主模型使用 Logistic 回归，结果以 ", clean$exposure_unit, " 的 OR 报告。",
    "RCS 图用于判断暴露-结局是否非线性，森林图用于观察年龄、性别、SOFA、AKI、MV 等亚组中效应方向是否一致。"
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
    "【样本质控】原始数据 ", fmt_int(clean$raw_n), " 例；成人样本 ", fmt_int(clean$adult_n),
    " 例；最终分析集 ", fmt_int(clean$analysis_n), " 例。关键变量缺失排除 ", fmt_int(clean$missing_n),
    " 例，缺失比例约 ", fmt_pct(clean$missing_n / max(clean$adult_n, 1)), "。"
  )
  prevalence <- if (is.finite(ref_prev) && is.finite(exp_prev)) {
    paste0(
      "【比例图】", clean$exposure_group_label, " 的 ", clean$outcome_label, " 比例为 ", fmt_pct(exp_prev),
      "，", clean$exposure_ref_label, " 为 ", fmt_pct(ref_prev), "，差值 ", fmt_num(100 * diff, 1),
      " 个百分点。"
    )
  } else {
    "【比例图】当前分组比例不足以生成稳定比较。"
  }
  model_read <- if (!is.null(full)) {
    paste0(
      "【模型读法】以 Model 3 作为主模型：", clean$exposure_unit, " 对应 OR=", fmt_num(full$or, 2),
      "。若 95% CI 不跨 1 且 P<0.05，可写作独立相关；若 CI 跨 1，则未观察到稳定关联。"
    )
  } else {
    "【模型读法】完全校正模型未能稳定估计。"
  }
  rcs_read <- if (isTRUE(rcs$ok)) {
    note <- if (!is.null(rcs$note) && grepl("^surrogate", rcs$note)) "（二分类暴露时使用连续底层指标绘制）" else ""
    paste0(
      "【RCS 曲线】", note, "非线性检验 P=", fmt_p(rcs$p_non_linear),
      "。若 P<0.05，重点描述曲线形态和潜在阈值；若 P>=0.05，优先报告线性趋势。"
    )
  } else {
    "【RCS 曲线】当前数据不适合绘制稳定曲线。"
  }
  forest_read <- if (nrow(valid_forest) >= 2) {
    above <- sum(valid_forest$OR > 1, na.rm = TRUE)
    below <- sum(valid_forest$OR < 1, na.rm = TRUE)
    paste0(
      "【森林图】", nrow(valid_forest), " 个亚组可稳定估计，其中 OR>1 的亚组 ", above,
      " 个，OR<1 的亚组 ", below, " 个。若方向大体一致，可写作亚组结果总体支持主分析。"
    )
  } else {
    "【森林图】可稳定估计的亚组较少。"
  }
  writing <- paste0(
    "【论文写法】After multivariable adjustment, ", clean$exposure_unit,
    " was independently associated with ", clean$outcome_label, " in ICU patients. ",
    "Use associated with rather than causal wording."
  )
  boundary <- "【边界提醒】本工具用于教学和快速成稿框架。正式投稿前应核对 MIMIC 数据字典、ICD 编码和实验室 itemid，并考虑时间依赖性分析和外部验证。"
  c(conclusion, qc, prevalence, model_read, rcs_read, forest_read, writing, boundary)
}

paper_template <- function(clean, model, rcs, forest) {
  full <- model$full
  title <- paste0("Association between ", clean$exposure_label, " and ", clean$outcome_label, " in ICU patients: a retrospective cohort study using MIMIC-IV")
  result_sentence <- if (!is.null(full)) {
    paste0(
      "After full adjustment, ", clean$exposure_unit, " was associated with the odds of ", clean$outcome_label, " (OR = ",
      fmt_num(full$or, 2), ", 95% CI: ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2), ", P=", fmt_p(full$p), ")."
    )
  } else {
    "The fully adjusted model should be reported after confirming model stability."
  }
  list(
    title = title,
    abstract = c(
      paste0("Background: The association between ", clean$exposure_label, " and ", clean$outcome_label, " remains clinically relevant in ICU settings. This study aimed to investigate their association using a large ICU database."),
      paste0("Methods: We conducted a retrospective cohort study using MIMIC-IV. Adult ICU patients with complete exposure, outcome and covariate information were included. Descriptive statistics, multivariable logistic regression, restricted cubic spline analysis, subgroup analysis and sensitivity analysis were performed."),
      paste0("Results: A total of ", clean$analysis_n, " ICU admissions were included. ", result_sentence, if (isTRUE(rcs$ok)) paste0(" RCS suggested a non-linear pattern (P for non-linearity = ", fmt_p(rcs$p_non_linear), ").") else ""),
      "Conclusions: The selected exposure was associated with the outcome in ICU patients. These findings should be interpreted as observational associations and validated by external cohorts."
    ),
    methods = c(
      "2.1 Study design and population: This retrospective cohort study used MIMIC-IV, a publicly available ICU database from Beth Israel Deaconess Medical Center. Adult patients (age >= 18) admitted to the ICU with complete exposure, outcome and covariate information were included.",
      paste0("2.2 Exposure assessment: The exposure was ", clean$exposure_label, ". The unit and grouping strategy were prespecified before model fitting."),
      paste0("2.3 Outcome definition: The outcome was ", clean$outcome_label, "."),
      "2.4 Covariates: Covariates were selected based on prior literature and clinical plausibility, including age, sex, SOFA score, hypertension, diabetes, congestive heart failure, chronic kidney disease and COPD where appropriate.",
      "2.5 Statistical analysis: Multivariable logistic regression, restricted cubic spline with 4 knots, subgroup analysis and sensitivity analyses were used. A two-sided P < 0.05 was considered statistically significant.",
      "2.6 Ethics: MIMIC-IV was approved by the institutional review boards of MIT and BIDMC. All data are de-identified."
    ),
    results = c(
      paste0("3.1 Baseline characteristics: A total of ", clean$analysis_n, " ICU admissions were included. Baseline characteristics were compared across exposure groups in Table 1."),
      if (!is.null(full)) paste0("3.2 Association analysis: In the fully adjusted model, ", clean$exposure_unit, " was associated with the outcome with an OR of ", fmt_num(full$or, 2), " (95% CI ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2), ").") else "3.2 Association analysis: Model estimates should be inserted after confirming model stability.",
      if (isTRUE(rcs$ok)) paste0("3.3 Non-linear analysis: Restricted cubic spline analysis showed a P for non-linearity of ", fmt_p(rcs$p_non_linear), ".") else "3.3 Non-linear analysis: RCS analysis was not stable in the current dataset.",
      "3.4 Subgroup and sensitivity analyses: Subgroup forest plots and sensitivity analyses were used to evaluate robustness and potential effect modification."
    ),
    discussion = c(
      "The main finding should be framed as an observational association in critically ill patients, with attention to the magnitude, direction and stability of the estimate.",
      "Potential mechanisms may include organ dysfunction, inflammation, hemodynamic instability, renal injury, oxygenation impairment and treatment intensity in the ICU.",
      "Clinical implications should focus on risk stratification, earlier recognition and hypothesis generation rather than direct treatment claims.",
      "Strengths include granular ICU physiology and laboratory data. Limitations include single-center source data, residual confounding, missingness, time-window assumptions and the need for external validation."
    ),
    pitfalls = c(
      "不要把观察性关联写成因果结论。",
      "不要忽略 ICU 时间动态和基线-暴露的时间顺序。",
      "不要只保存 CSV 而不查看数据字典（d_labitems, d_icd_diagnoses）。",
      "不要把合并症编码当作真实临床诊断，ICD 编码存在漏诊和误诊。",
      "不要看完结果后才决定协变量，协变量应来自临床知识或既往文献。",
      "单中心数据外推需谨慎，建议报告区分度和校准。"
    )
  )
}

analysis_report_lines <- function(result) {
  c(
    "MIMIC analysis report",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "Scope",
    paste0("- Exposure: ", result$clean$exposure_label),
    paste0("- Outcome: ", result$clean$outcome_label),
    paste0("- Analysis sample: ", fmt_int(result$clean$analysis_n)),
    paste0("- Key-variable exclusions: ", fmt_int(result$clean$missing_n)),
    "",
    "Key interpretation",
    paste0("- ", result$interpretation),
    "",
    "Figure package",
    "- Cohort flow, variable completeness, event burden, exposure distribution, clinical profile heatmap, organ-support profile, severity risk gradient, LOS distribution, biomarker correlation map, model ladder, RCS, subgroup forest and sensitivity plot.",
    "",
    "Methods draft",
    paste0("- ", result$paper$methods),
    "",
    "Limitations",
    "- Results depend on user-provided MIMIC extracts and local variable definitions.",
    "- Verify itemids, ICD code lists, time windows and missing-data handling before manuscript submission.",
    "- Report observational associations, not causal treatment effects."
  )
}

cleaning_report_lines <- function(result) {
  c(
    "MIMIC cleaning report",
    paste0("Raw rows after import: ", fmt_int(result$clean$raw_n)),
    paste0("Adult rows: ", fmt_int(result$clean$adult_n)),
    paste0("Analysis rows: ", fmt_int(result$clean$analysis_n)),
    paste0("Excluded for key variables: ", fmt_int(result$clean$missing_n)),
    paste0("Age rule: age >= ", result$clean$min_age),
    paste0("Exposure: ", result$clean$exposure_label),
    paste0("Outcome: ", result$clean$outcome_label),
    "",
    "Cleaning rules",
    "- Standardized common MIMIC columns to patient, admission, ICU-stay, demographic, laboratory, vital-sign, comorbidity, support and outcome variables.",
    "- Converted common yes/no encodings to 1/0.",
    "- Derived exposure and outcome fields after column mapping.",
    "- Excluded non-adults and rows missing exposure, exposure group or outcome."
  )
}

manuscript_text_lines <- function(result) {
  c(
    paste0("Title: ", result$paper$title),
    "",
    "Abstract",
    result$paper$abstract,
    "",
    "Methods",
    result$paper$methods,
    "",
    "Results",
    result$paper$results,
    "",
    "Discussion",
    result$paper$discussion
  )
}

analyze_mimic <- function(data, mapping, exposure_type, outcome_type, min_age = 18) {
  clean <- clean_mimic_data(data, mapping, exposure_type, outcome_type, min_age)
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
  clinical_profile <- build_clinical_profile_table(clean)
  support_profile <- build_support_profile_table(clean)
  event_burden <- build_event_burden_table(clean)
  severity_gradient <- build_severity_gradient_table(clean)
  biomarker_correlation <- build_biomarker_correlation_table(clean)
  los_profile <- build_los_profile_table(clean)
  list(
    clean = clean,
    table1 = table1,
    model = model,
    plot_data = plot_data,
    flow = flow,
    rcs = rcs,
    forest = forest,
    sensitivity = sensitivity,
    clinical_profile = clinical_profile,
    support_profile = support_profile,
    event_burden = event_burden,
    severity_gradient = severity_gradient,
    biomarker_correlation = biomarker_correlation,
    los_profile = los_profile,
    method_note = method_note(clean),
    interpretation = interpret_result(clean, model, rcs, forest),
    paper = paper_template(clean, model, rcs, forest)
  )
}

# Plotting functions
sci_theme <- function() {
  list(
    paper = "#F5FAF8",
    panel = "#FFFFFF",
    ink = "#102A33",
    muted = "#667C83",
    soft = "#E7F0ED",
    grid = "#E6EEEC",
    teal = "#2F7775",
    teal2 = "#79B2A6",
    coral = "#D95F33",
    coral2 = "#F0A56F",
    navy = "#294B7A",
    sand = "#FFF6EA",
    red = "#B43E2E"
  )
}

sci_gg_family <- function() {
  if (.Platform$OS.type == "windows") {
    fonts <- try(names(grDevices::windowsFonts()), silent = TRUE)
    if (!inherits(fonts, "try-error") && "Microsoft YaHei" %in% fonts) return("Microsoft YaHei")
  }
  "sans"
}

sci_cols <- function(n) {
  pal <- c("#2F7775", "#D95F33", "#5B6FB3", "#7AA95C", "#C65D7B", "#4B8CCB", "#9A7BBE", "#D4A017")
  rep(pal, length.out = n)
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
      plot.title = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size + 5, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(colour = th$muted, size = base_size - 1, lineheight = 1.2, margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(colour = th$muted, size = base_size - 4, hjust = 1, margin = ggplot2::margin(t = 12)),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      plot.margin = ggplot2::margin(18, 24, 18, 18)
    )
}

plot_pkg_ready <- function() {
  requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("scales", quietly = TRUE)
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
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = sci_gg_family())))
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
    grid::grid.text(paste(strwrap(line, width = 44), collapse = "\n"), x = 0.17, y = y, just = c("left", "center"), gp = grid::gpar(col = accent, fontsize = 11.5, lineheight = 1.25))
    y <- y - 0.085
  }
  grid::grid.text("MIMIC workflow output", x = 0.83, y = 0.32, just = "right", gp = grid::gpar(col = th$muted, fontsize = 9))
}

short_label <- function(x, width = 14) {
  vapply(as.character(x), function(one) paste(strwrap(one, width = width), collapse = "\n"), character(1))
}

draw_prevalence_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  pdata <- result$plot_data
  clean <- result$clean
  vals <- 100 * pdata$prevalence
  se <- 100 * pdata$se
  low <- pmax(0, vals - 1.96 * se)
  high <- pmin(100, vals + 1.96 * se)
  ok <- is.finite(vals) & is.finite(low) & is.finite(high)
  if (!any(ok)) {
    draw_plot_message("未生成比例图", c("当前数据没有可用的分组比例。", "请检查暴露、结局和权重变量。"))
    return(invisible(NULL))
  }
  pdata <- pdata[ok, , drop = FALSE]
  vals <- vals[ok]
  low <- low[ok]
  high <- high[ok]
  th <- sci_theme()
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
    direction_cn <- if (diff >= 0) "更高" else "更低"
    insight <- paste0("关键读法：", clean$exposure_group_label, " 的 ", clean$outcome_label, " 比例比 ", clean$exposure_ref_label, " ", direction_cn, " ", fmt_num(abs(diff), 1), " 个百分点。")
  } else {
    insight <- "关键读法：图中展示结局比例和近似 95% 置信区间。"
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(x = prevalence, y = group_label)) +
    ggplot2::geom_col(width = 0.58, fill = th$teal, alpha = 0.92) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = group_label), colour = th$ink, linewidth = 0.85, lineend = "round") +
    ggplot2::geom_point(shape = 21, fill = "#FFFFFF", colour = th$coral, stroke = 1.2, size = 3.4) +
    ggplot2::geom_text(ggplot2::aes(label = label), nudge_x = max(0.9, label_limit * 0.018), hjust = 0, colour = th$ink, size = if (isTRUE(preview)) 3.35 else 4.1, fontface = "bold", family = sci_gg_family()) +
    ggplot2::geom_text(ggplot2::aes(label = detail), nudge_x = max(0.9, label_limit * 0.018), nudge_y = -0.22, hjust = 0, colour = th$muted, size = if (isTRUE(preview)) 2.45 else 3.0, family = sci_gg_family()) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, label_limit), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "结局比例图" else "Outcome prevalence",
      subtitle = paste0(clean$exposure_label, " | ", clean$outcome_label, " | N=", fmt_int(clean$analysis_n)),
      x = "Prevalence (%)",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else insight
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

draw_model_ladder_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$model$plot_data
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("未生成模型阶梯图", c("当前模型未能稳定估计 OR。", "请先查看模型表。"))
    return(invisible(NULL))
  }
  d <- d[is.finite(d$or) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("未生成模型阶梯图", c("OR 或置信区间没有有效值。"))
    return(invisible(NULL))
  }
  th <- sci_theme()
  d$model_clean <- sub("^Model ", "M", d$model)
  d$effect_name <- ifelse(is.na(d$label) | d$label == "" | d$label == "每单位", result$clean$exposure_unit, d$label)
  if (length(unique(d$effect_name)) == 1) {
    d$row_label <- d$model_clean
  } else {
    d$row_label <- paste0(d$model_clean, " | ", d$effect_name)
  }
  d$row_label <- factor(d$row_label, levels = rev(unique(d$row_label)))
  raw_xlim <- range(c(d$low, d$high, 1), na.rm = TRUE)
  raw_xlim[1] <- max(0.04, raw_xlim[1] / 1.45)
  raw_xlim[2] <- raw_xlim[2] * 1.95
  ticks <- sci_or_breaks(raw_xlim)
  d$or_label <- paste0(fmt_num(d$or, 2), " (", fmt_num(d$low, 2), "-", fmt_num(d$high, 2), ")")
  text_x <- raw_xlim[2] * 0.94
  base_size <- if (isTRUE(preview)) 11 else 14
  p <- ggplot2::ggplot(d, ggplot2::aes(y = row_label)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = row_label, colour = model_clean), linewidth = 1.05, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = or, fill = model_clean), shape = 21, size = if (isTRUE(preview)) 4.1 else 5.0, colour = "#FFFFFF", stroke = 0.9) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = or_label), hjust = 1, colour = th$ink, size = if (isTRUE(preview)) 2.9 else 3.55, family = sci_gg_family(), fontface = "bold") +
    ggplot2::scale_colour_manual(values = sci_cols(length(unique(d$model_clean)))) +
    ggplot2::scale_fill_manual(values = sci_cols(length(unique(d$model_clean)))) +
    ggplot2::scale_x_log10(limits = raw_xlim, breaks = ticks, labels = scales::label_number(accuracy = 0.01), expand = ggplot2::expansion(mult = c(0.01, 0.02))) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "模型阶梯图" else "Model ladder plot",
      subtitle = paste0(result$clean$exposure_label, " | ", result$clean$outcome_label, " | ", result$clean$exposure_unit),
      x = "Odds ratio (95% CI), log scale",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "M1 unadjusted; M2 demographic/severity adjustment; M3 full adjustment."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      axis.text.y = ggplot2::element_text(face = "bold", size = if (isTRUE(preview)) 9.5 else 11.5),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 48, 14, 14) else ggplot2::margin(20, 58, 22, 22)
    ) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_exposure_distribution_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  clean <- result$clean
  df <- clean$analysis
  th <- sci_theme()
  base_size <- if (isTRUE(preview)) 11 else 14
  if ("exposure_cont" %in% names(df) && sum(is.finite(df$exposure_cont)) >= 30 && length(unique(df$exposure_cont[is.finite(df$exposure_cont)])) >= 6) {
    d <- df[is.finite(df$exposure_cont) & !is.na(df$outcome_group), , drop = FALSE]
    q <- stats::quantile(d$exposure_cont, c(0.01, 0.99), na.rm = TRUE, names = FALSE)
    d <- d[d$exposure_cont >= q[1] & d$exposure_cont <= q[2], , drop = FALSE]
    if (nrow(d) < 20) {
      draw_plot_message("未生成暴露分布图", c("连续暴露的有效取值不足。"))
      return(invisible(NULL))
    }
    med <- do.call(rbind, lapply(split(d, as.character(d$outcome_group)), function(one) {
      if (nrow(one) == 0) return(NULL)
      data.frame(outcome_group = one$outcome_group[[1]], med = stats::median(one$exposure_cont, na.rm = TRUE), stringsAsFactors = FALSE)
    }))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = exposure_cont, fill = outcome_group, colour = outcome_group)) +
      ggplot2::geom_density(alpha = 0.25, linewidth = 1.0, adjust = 1.05) +
      ggplot2::geom_vline(data = med, ggplot2::aes(xintercept = med, colour = outcome_group), linewidth = 0.75, linetype = "22", show.legend = FALSE) +
      ggplot2::scale_fill_manual(values = c("未发生" = th$teal2, "结局发生" = th$coral2)) +
      ggplot2::scale_colour_manual(values = c("未发生" = th$teal, "结局发生" = th$red)) +
      ggplot2::labs(
        title = if (isTRUE(preview)) "暴露分布图" else "Exposure distribution by outcome",
        subtitle = paste0(clean$exposure_label, " distribution stratified by ", clean$outcome_label),
        x = clean$exposure_label,
        y = "Density",
        caption = if (isTRUE(preview)) NULL else "Extreme 1% tails are trimmed for display only."
      ) +
      publication_theme(base_size = base_size, grid_y = TRUE) +
      ggplot2::theme(plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 22, 14, 14) else ggplot2::margin(20, 26, 22, 22))
    print(p)
    return(invisible(NULL))
  }
  d <- df[!is.na(df$exposure_group) & !is.na(df$outcome_group), , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("未生成暴露分布图", c("当前数据缺少暴露分组或结局分组。"))
    return(invisible(NULL))
  }
  tab <- stats::aggregate(rep(1, nrow(d)), by = list(exposure_group = d$exposure_group, outcome_group = d$outcome_group), FUN = sum)
  names(tab)[3] <- "n"
  total <- stats::aggregate(tab$n, by = list(exposure_group = tab$exposure_group), FUN = sum)
  names(total)[2] <- "total"
  tab <- merge(tab, total, by = "exposure_group", all.x = TRUE)
  tab$prop <- ifelse(tab$total > 0, tab$n / tab$total, NA_real_)
  p <- ggplot2::ggplot(tab, ggplot2::aes(x = exposure_group, y = prop, fill = outcome_group)) +
    ggplot2::geom_col(width = 0.62, colour = "#FFFFFF", linewidth = 0.35) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_pct(prop, 1)), position = ggplot2::position_stack(vjust = 0.5), colour = "#FFFFFF", fontface = "bold", size = if (isTRUE(preview)) 3.2 else 3.8, family = sci_gg_family()) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1), expand = ggplot2::expansion(mult = c(0, 0.04))) +
    ggplot2::scale_fill_manual(values = c("未发生" = th$teal2, "结局发生" = th$coral)) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "暴露分布图" else "Outcome composition by exposure group",
      subtitle = "每个暴露组内的结局构成",
      x = NULL,
      y = "Proportion",
      caption = if (isTRUE(preview)) NULL else "Bar height sums to 100% within each exposure group."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_missingness_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  clean <- result$clean
  df <- clean$cleaned
  if (!is.null(df$age)) {
    adult <- !is.na(df$age) & df$age >= clean$min_age
    if (sum(adult, na.rm = TRUE) >= 10) df <- df[adult, , drop = FALSE]
  }
  label_map <- c(
    age = "年龄", sex = "性别", race = "种族", sofa_score = "SOFA", apsiii_score = "APS-III",
    exposure_cont = "暴露变量", exposure = "暴露分组", outcome = "结局变量",
    creatinine_max = "最高肌酐", baseline_creatinine = "基线肌酐", bun = "BUN", wbc = "WBC",
    platelet = "血小板", hemoglobin = "血红蛋白", lactate = "乳酸", sodium = "血钠",
    potassium = "血钾", bilirubin = "胆红素", glucose = "血糖",
    heart_rate = "心率", sbp = "收缩压", dbp = "舒张压", map = "MAP",
    resp_rate = "呼吸频率", temperature = "体温", spo2 = "SpO2", fio2 = "FiO2",
    hypertension = "高血压", diabetes = "糖尿病", chf = "心衰", ckd = "CKD", copd = "COPD",
    aki_binary = "AKI", icu_death = "ICU死亡", hosp_death = "院内死亡",
    icu_los_hours = "ICU时长", mv_flag = "机械通气", vasopressor_flag = "血管活性药物"
  )
  vars <- unique(c("age", "sex", "sofa_score", "exposure_cont", "outcome", "creatinine_max", "lactate", "wbc", "platelet", "heart_rate", "map", "hypertension", "diabetes", "chf", "ckd", "copd", "mv_flag", "vasopressor_flag"))
  vars <- vars[vars %in% names(df)]
  vars <- vars[vapply(vars, function(v) length(df[[v]]) > 0, logical(1))]
  if (length(vars) == 0) {
    draw_plot_message("未生成缺失图", c("当前数据没有可检查的字段。"))
    return(invisible(NULL))
  }
  d <- data.frame(
    variable = vars,
    label = vapply(vars, function(v) label_map[[v]] %||% v, character(1)),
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
  th <- sci_theme()
  base_size <- if (isTRUE(preview)) 11 else 14
  p <- ggplot2::ggplot(long, ggplot2::aes(x = prop, y = label, fill = status)) +
    ggplot2::geom_col(width = 0.66, alpha = 0.94, colour = "#FFFFFF", linewidth = 0.25) +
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
    ggplot2::scale_fill_manual(values = c("完整" = th$teal, "缺失" = th$coral2)) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "变量完整率" else "Variable completeness profile",
      subtitle = paste0("Adult ICU sample before key-variable exclusion, N=", fmt_int(nrow(df))),
      x = "Record proportion",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "High missingness should be discussed in data cleaning and limitations."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(legend.position = "top", axis.text.y = ggplot2::element_text(face = "bold")) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_clinical_profile_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$clinical_profile
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("Clinical profile not generated", c("No usable laboratory, vital-sign or severity metrics were detected."))
    return(invisible(NULL))
  }
  th <- sci_theme()
  d$metric_label <- paste0(d$domain, " | ", d$metric)
  d$metric_label <- factor(d$metric_label, levels = rev(unique(d$metric_label)))
  d$group <- factor(d$group, levels = unique(d$group))
  d$text_col <- ifelse(d$scaled > 0.55, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(group, metric_label, fill = scaled)) +
    ggplot2::geom_tile(width = 0.92, height = 0.80, colour = "#FFFFFF", linewidth = 0.9) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_col), fontface = "bold", size = if (preview) 3.0 else 3.7, family = sci_gg_family()) +
    ggplot2::scale_fill_gradientn(colours = c("#F5FAF8", "#B7DAD1", th$teal2, th$teal, th$navy), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Clinical profile matrix" else "ICU clinical profile matrix by exposure group",
      subtitle = paste0(result$clean$exposure_label, " | median values, colour-scaled within each metric"),
      x = NULL,
      y = NULL,
      caption = if (preview) NULL else "Use this figure as the clinical phenotype overview; table values remain the reporting source."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(face = "bold"),
      axis.text.y = ggplot2::element_text(face = "bold", size = if (preview) 8.7 else 10.8),
      plot.caption = ggplot2::element_text(hjust = 0, colour = th$muted)
    )
  print(p)
}

draw_support_profile_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$support_profile
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("Support profile not generated", c("No organ-support or comorbidity flags were detected."))
    return(invisible(NULL))
  }
  th <- sci_theme()
  d$label <- factor(d$label, levels = rev(unique(d$label)))
  d$group <- factor(d$group, levels = unique(d$group))
  p <- ggplot2::ggplot(d, ggplot2::aes(prop, label, fill = group)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.62, colour = "#FFFFFF", linewidth = 0.35, alpha = 0.94) +
    ggplot2::geom_text(ggplot2::aes(label = text), position = ggplot2::position_dodge(width = 0.72), hjust = -0.08, colour = th$ink, size = if (preview) 2.65 else 3.25, family = sci_gg_family(), fontface = "bold") +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, min(1, max(d$prop, na.rm = TRUE) * 1.25 + 0.04)), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::scale_fill_manual(values = sci_cols(length(unique(d$group)))) +
    ggplot2::labs(
      title = if (preview) "Organ support / comorbidity" else "Organ-support and comorbidity profile",
      subtitle = paste0(result$clean$exposure_label, " groups | proportions within group"),
      x = "Proportion",
      y = NULL,
      caption = if (preview) NULL else "Bars show observed proportions; verify coding rules for formal reporting."
    ) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"), legend.position = "top") +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_event_burden_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$event_burden
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("Event burden not generated", c("Subgroup event counts were too sparse."))
    return(invisible(NULL))
  }
  d <- head(d[order(d$rate, decreasing = TRUE), , drop = FALSE], if (preview) 12 else 16)
  th <- sci_theme()
  d$subgroup_label <- factor(short_label(d$subgroup, if (preview) 18 else 24), levels = rev(short_label(d$subgroup, if (preview) 18 else 24)))
  d$detail <- paste0(d$text, "  (", fmt_int(d$events), "/", fmt_int(d$n), ")")
  p <- ggplot2::ggplot(d, ggplot2::aes(rate, subgroup_label, fill = domain)) +
    ggplot2::geom_col(width = 0.68, colour = "#FFFFFF", linewidth = 0.35, alpha = 0.95) +
    ggplot2::geom_text(ggplot2::aes(label = detail), hjust = -0.08, colour = th$ink, size = if (preview) 2.65 else 3.25, family = sci_gg_family(), fontface = "bold") +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, min(1, max(d$rate, na.rm = TRUE) * 1.28 + 0.03)), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::scale_fill_manual(values = sci_cols(length(unique(d$domain)))) +
    ggplot2::labs(
      title = if (preview) "Event burden" else "Outcome event burden across clinically relevant strata",
      subtitle = paste0(result$clean$outcome_label, " | event rate and numerator/denominator"),
      x = "Observed event rate",
      y = NULL,
      caption = if (preview) NULL else "Use this panel to identify high-risk strata before interpreting model estimates."
    ) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"), legend.position = "top") +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_severity_gradient_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$severity_gradient
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("Risk gradient not generated", c("Age, SOFA or outcome cells were too sparse."))
    return(invisible(NULL))
  }
  th <- sci_theme()
  d$age_band <- factor(d$age_band, levels = c("<55", "55-64", "65-74", "75+"))
  d$sofa_band <- factor(d$sofa_band, levels = rev(c("0-4", "5-7", "8-11", "12+")))
  p <- ggplot2::ggplot(d, ggplot2::aes(age_band, sofa_band, fill = rate)) +
    ggplot2::geom_tile(width = 0.92, height = 0.84, colour = "#FFFFFF", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = label), colour = th$ink, fontface = "bold", lineheight = 0.92, size = if (preview) 2.7 else 3.35, family = sci_gg_family()) +
    ggplot2::facet_wrap(~ group, nrow = 1) +
    ggplot2::scale_fill_gradientn(colours = c("#F7FBF9", "#D8ECE5", th$teal2, th$coral2, th$red), labels = scales::percent_format(accuracy = 1), limits = c(0, max(d$rate, na.rm = TRUE)), name = NULL) +
    ggplot2::labs(
      title = if (preview) "Age-SOFA risk gradient" else "Age by SOFA risk gradient",
      subtitle = paste0(result$clean$outcome_label, " across clinical severity cells"),
      x = "Age group",
      y = "SOFA group",
      caption = if (preview) NULL else "Cells show observed event rate and N. Sparse cells are suppressed."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold"), axis.text = ggplot2::element_text(face = "bold"), legend.position = "top")
  print(p)
}

draw_biomarker_correlation_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$biomarker_correlation
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("Correlation map not generated", c("Not enough numeric biomarkers were available."))
    return(invisible(NULL))
  }
  th <- sci_theme()
  labs <- unique(c(d$label1, d$label2))
  d$label1 <- factor(d$label1, levels = labs)
  d$label2 <- factor(d$label2, levels = rev(labs))
  d$text_col <- ifelse(abs(d$r) > 0.55, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(label1, label2, fill = r)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 0.8, width = 0.92, height = 0.92) +
    ggplot2::geom_text(ggplot2::aes(label = text, colour = text_col), fontface = "bold", size = if (preview) 2.55 else 3.2, family = sci_gg_family()) +
    ggplot2::scale_fill_gradient2(low = th$navy, mid = "#FFFFFF", high = th$coral, midpoint = 0, limits = c(-1, 1), name = NULL) +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Biomarker correlation" else "Clinical biomarker correlation map",
      subtitle = "Pairwise Pearson correlations among available numeric fields",
      x = NULL,
      y = NULL,
      caption = if (preview) NULL else "Correlation is descriptive and should not be interpreted as causal structure."
    ) +
    publication_theme(base_size = if (preview) 10.5 else 13, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, face = "bold"), axis.text.y = ggplot2::element_text(face = "bold"), legend.position = "top")
  print(p)
}

draw_los_distribution_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("Plot engine not available", c("Install ggplot2 and scales, then rerun the workflow."))
    return(invisible(NULL))
  }
  d <- result$los_profile
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("LOS distribution not generated", c("ICU or hospital length-of-stay fields were not available."))
    return(invisible(NULL))
  }
  th <- sci_theme()
  d$exposure_group <- factor(d$exposure_group, levels = unique(d$exposure_group))
  d$outcome_group <- factor(d$outcome_group, levels = unique(d$outcome_group))
  p <- ggplot2::ggplot(d, ggplot2::aes(exposure_group, value_plot, fill = outcome_group)) +
    ggplot2::geom_violin(position = ggplot2::position_dodge(width = 0.78), width = 0.78, alpha = 0.28, colour = NA, trim = TRUE) +
    ggplot2::geom_boxplot(position = ggplot2::position_dodge(width = 0.78), width = 0.18, outlier.shape = NA, alpha = 0.92, colour = th$ink, linewidth = 0.35) +
    ggplot2::facet_wrap(~ metric, scales = "free_y") +
    ggplot2::scale_fill_manual(values = sci_cols(length(unique(d$outcome_group)))) +
    ggplot2::scale_y_continuous(labels = scales::label_number(accuracy = 0.1), expand = ggplot2::expansion(mult = c(0.03, 0.12))) +
    ggplot2::labs(
      title = if (preview) "Length-of-stay distribution" else "ICU and hospital length-of-stay distribution",
      subtitle = paste0("Grouped by ", result$clean$exposure_label, " and ", result$clean$outcome_label),
      x = NULL,
      y = "Days",
      caption = if (preview) NULL else "Top 1% values are winsorized for display only."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = TRUE) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(face = "bold"), strip.text = ggplot2::element_text(face = "bold"), legend.position = "top")
  print(p)
}

draw_flow_plot <- function(result) {
  d <- result$flow
  th <- sci_theme()
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = sci_gg_family())))
  on.exit(grid::popViewport(), add = TRUE)
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(x = 0.5, y = 0.5, width = 0.94, height = 0.91, r = grid::unit(13, "pt"), gp = grid::gpar(fill = th$panel, col = "#DDEAE6", lwd = 1.2))
  grid::grid.text("Figure 1. MIMIC participant selection flow", x = 0.07, y = 0.915, just = "left", gp = grid::gpar(col = th$ink, fontsize = 19, fontface = "bold"))
  grid::grid.text("Transparent sample construction from raw merged data to analysis-ready ICU cohort", x = 0.07, y = 0.87, just = "left", gp = grid::gpar(col = th$muted, fontsize = 10.5))

  n <- nrow(d)
  y_positions <- if (n == 1) 0.50 else seq(0.76, 0.25, length.out = n)
  fills <- c("#F4FAF8", "#F4F6FF", "#FFF7EF", "#EFF8F4", "#F8F5FE")
  borders <- c(th$teal2, "#A7B4E8", th$coral2, "#6EB79E", "#BBA8E6")
  for (i in seq_len(n)) {
    y <- y_positions[i]
    grid::grid.roundrect(x = 0.5, y = y, width = 0.78, height = 0.125, r = grid::unit(11, "pt"), gp = grid::gpar(fill = fills[(i - 1) %% length(fills) + 1], col = borders[(i - 1) %% length(borders) + 1], lwd = 1.5))
    grid::grid.circle(x = 0.17, y = y, r = 0.030, gp = grid::gpar(fill = th$panel, col = borders[(i - 1) %% length(borders) + 1], lwd = 1.4))
    grid::grid.text(sprintf("%02d", i), x = 0.17, y = y, gp = grid::gpar(col = th$coral, fontsize = 11.5, fontface = "bold"))
    grid::grid.text(paste(strwrap(d$步骤[[i]], 18), collapse = "\n"), x = 0.225, y = y + 0.026, just = "left", gp = grid::gpar(col = th$ink, fontsize = 12.5, fontface = "bold", lineheight = 1.05))
    grid::grid.text(paste0("N = ", fmt_int(d$N[[i]])), x = 0.225, y = y - 0.031, just = "left", gp = grid::gpar(col = th$coral, fontsize = 13.5, fontface = "bold"))
    grid::grid.text(paste(strwrap(d$说明[[i]], 38), collapse = "\n"), x = 0.48, y = y + 0.018, just = "left", gp = grid::gpar(col = "#405960", fontsize = 10, lineheight = 1.1))
    exclusion <- d$排除[[i]]
    if (nzchar(exclusion)) {
      grid::grid.roundrect(x = 0.70, y = y - 0.033, width = 0.30, height = 0.032, r = grid::unit(7, "pt"), gp = grid::gpar(fill = grDevices::adjustcolor("#FFF6EA", alpha.f = 0.9), col = "#F2D0B7", lwd = 0.8))
      grid::grid.text(paste(strwrap(exclusion, 34), collapse = "\n"), x = 0.565, y = y - 0.033, just = "left", gp = grid::gpar(col = "#8A3F18", fontsize = 8.8, lineheight = 1.0))
    }
    if (i < n) {
      grid::grid.segments(x0 = 0.5, y0 = y - 0.072, x1 = 0.5, y1 = y_positions[i + 1] + 0.072, arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed"), gp = grid::gpar(col = "#8BA59F", lwd = 1.6))
    }
  }
  grid::grid.roundrect(x = 0.5, y = 0.095, width = 0.82, height = 0.07, r = grid::unit(9, "pt"), gp = grid::gpar(fill = "#FBFDFD", col = "#E0EBE8"))
  grid::grid.text("Publication note: replace exclusion reasons with the audited cleaning log before submission.", x = 0.10, y = 0.095, just = "left", gp = grid::gpar(col = th$muted, fontsize = 9.2))
}

draw_rcs_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  rcs <- result$rcs
  clean <- result$clean
  th <- sci_theme()
  if (!isTRUE(rcs$ok)) {
    draw_plot_message("未生成 RCS 曲线", c("当前样本不适合绘制稳定 RCS 曲线。", "常见原因：暴露取值过少、样本量不足或多分类暴露。", "建议优先查看回归模型和比例图。"))
    return(invisible(NULL))
  }
  d <- rcs$data
  d <- d[is.finite(d$x) & is.finite(d$or) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) < 10) {
    draw_plot_message("未生成 RCS 曲线", c("有效曲线点太少。"))
    return(invisible(NULL))
  }
  ylim <- stats::quantile(c(d$low, d$high, d$or, 1), c(0.02, 0.98), na.rm = TRUE, names = FALSE)
  if (!all(is.finite(ylim)) || ylim[1] >= ylim[2]) {
    draw_plot_message("未生成 RCS 曲线", c("OR 或置信区间范围无有效有限值。"))
    return(invisible(NULL))
  }
  ylim[1] <- max(0.05, min(ylim[1] * 0.88, 0.92))
  ylim[2] <- max(ylim[2] * 1.10, 1.35)
  d$low_clip <- pmax(d$low, ylim[1])
  d$high_clip <- pmin(d$high, ylim[2])
  rcs_label <- rcs$label %||% clean$exposure_label
  rug_x <- if (!is.null(rcs$rug)) rcs$rug else if ("exposure_cont" %in% names(clean$analysis)) clean$analysis$exposure_cont else numeric(0)
  rug_x <- sort(rug_x[is.finite(rug_x)])
  if (length(rug_x) > 260) rug_x <- rug_x[unique(round(seq(1, length(rug_x), length.out = 260)))]
  base_size <- if (isTRUE(preview)) 11 else 14
  plot_subtitle <- paste0(rcs_label, " | ", clean$outcome_label, " | P non-linearity = ", fmt_p(rcs$p_non_linear))
  if (isTRUE(preview)) plot_subtitle <- paste(strwrap(plot_subtitle, 56), collapse = "\n")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = or)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low_clip, ymax = high_clip), fill = th$coral2, alpha = 0.22, colour = NA) +
    ggplot2::geom_hline(yintercept = 1, colour = th$navy, linewidth = 0.65, linetype = "22") +
    ggplot2::geom_line(colour = th$red, linewidth = 1.35, lineend = "round") +
    ggplot2::geom_rug(data = data.frame(x = rug_x), ggplot2::aes(x = x), inherit.aes = FALSE, sides = "b", alpha = 0.15, colour = th$navy, linewidth = 0.25) +
    ggplot2::scale_y_continuous(labels = scales::label_number(accuracy = 0.01), limits = ylim, expand = ggplot2::expansion(mult = c(0.02, 0.08))) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "RCS 曲线" else "Restricted cubic spline",
      subtitle = plot_subtitle,
      x = rcs_label,
      y = "Odds ratio (95% CI)",
      caption = if (isTRUE(preview)) NULL else "Ribbon shows approximate 95% CI."
    ) +
    publication_theme(base_size = base_size, grid_y = TRUE) +
    ggplot2::theme(plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 22, 14, 14) else ggplot2::margin(20, 26, 24, 22))
  if (is.finite(rcs$reference) && rcs$reference >= min(d$x, na.rm = TRUE) && rcs$reference <= max(d$x, na.rm = TRUE)) {
    p <- p +
      ggplot2::annotate("point", x = rcs$reference, y = 1, shape = 21, size = if (isTRUE(preview)) 3.0 else 3.8, fill = th$navy, colour = "#FFFFFF", stroke = 0.8) +
      ggplot2::annotate("label", x = rcs$reference, y = min(ylim[2], 1 + 0.12 * diff(ylim)), label = "Reference", fill = "#FFFFFF", colour = th$navy, linewidth = 0.25, size = if (isTRUE(preview)) 2.5 else 3.1, family = sci_gg_family())
  }
  print(p)
}

draw_forest_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$forest
  d <- d[is.finite(d$OR) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  th <- sci_theme()
  if (nrow(d) == 0) {
    draw_plot_message("未生成森林图", c("亚组模型未能稳定估计。", "建议扩大样本或减少亚组。"))
    return(invisible(NULL))
  }
  raw_xlim <- range(c(0.8, d$low, d$high, 1.2), na.rm = TRUE)
  if (!all(is.finite(raw_xlim)) || raw_xlim[1] >= raw_xlim[2]) {
    draw_plot_message("未生成森林图", c("当前 OR/CI 范围无有效有限值。"))
    return(invisible(NULL))
  }
  raw_xlim[1] <- max(0.05, raw_xlim[1] / 1.35)
  raw_xlim[2] <- raw_xlim[2] * 1.65
  ticks <- sci_or_breaks(raw_xlim)
  d$亚组 <- as.character(d$亚组)
  d$y <- rev(seq_len(nrow(d)))
  d$row_fill <- ifelse(seq_len(nrow(d)) %% 2 == 1, "#F5FAF8", "#FFFFFF")
  d$shape_group <- ifelse(grepl("^Overall$|总体|总计", d$亚组, ignore.case = TRUE), "overall", "subgroup")
  if (!("N" %in% names(d)) || !any(is.finite(d$N))) d$N <- 1
  text_x <- raw_xlim[2] * 0.96
  base_size <- if (isTRUE(preview)) 11 else 14
  p <- ggplot2::ggplot(d, ggplot2::aes(y = y)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = raw_xlim[1], xmax = raw_xlim[2], ymin = y - 0.44, ymax = y + 0.44, fill = row_fill), colour = NA, alpha = 0.92, show.legend = FALSE) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.72, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = y), colour = th$coral, linewidth = 0.90, lineend = "round") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = low, y = y - 0.12, yend = y + 0.12), colour = th$coral, linewidth = 0.75) +
    ggplot2::geom_segment(ggplot2::aes(x = high, xend = high, y = y - 0.12, yend = y + 0.12), colour = th$coral, linewidth = 0.75) +
    ggplot2::geom_point(ggplot2::aes(x = OR, size = sqrt(pmax(N, 1)), shape = shape_group), fill = th$red, colour = "#FFFFFF", stroke = 0.85, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = `OR (95% CI)`), hjust = 1, colour = "#334A52", size = if (isTRUE(preview)) 2.75 else 3.45, family = sci_gg_family()) +
    ggplot2::annotate("text", x = text_x, y = max(d$y) + 0.52, label = "OR (95% CI)", hjust = 1, colour = th$ink, fontface = "bold", size = if (isTRUE(preview)) 2.9 else 3.55, family = sci_gg_family()) +
    ggplot2::scale_shape_manual(values = c(overall = 23, subgroup = 21)) +
    ggplot2::scale_size_continuous(range = c(3.2, 5.7)) +
    ggplot2::scale_x_log10(limits = raw_xlim, breaks = ticks, labels = scales::label_number(accuracy = 0.01), expand = ggplot2::expansion(mult = c(0.01, 0.02))) +
    ggplot2::scale_y_continuous(breaks = d$y, labels = short_label(d$亚组, 24), expand = ggplot2::expansion(add = 0.62)) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "森林图" else "Subgroup forest plot",
      subtitle = if (isTRUE(preview)) "亚组 OR 和 95% CI；虚线为 OR=1。" else "Log-scale odds ratios. Point size follows subgroup N.",
      x = "Odds ratio (95% CI), log scale",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "Reference line: OR = 1."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(face = "bold", size = if (isTRUE(preview)) 9 else 11),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 32, 14, 14) else ggplot2::margin(20, 34, 22, 22)
    )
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

draw_sensitivity_plot <- function(result, preview = FALSE) {
  if (!plot_pkg_ready()) {
    draw_plot_message("图形引擎未安装", c("请安装 ggplot2 和 scales 后重新运行。"))
    return(invisible(NULL))
  }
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
  th <- sci_theme()
  d$scheme <- short_label(d[[scheme_col]], if (isTRUE(preview)) 18 else 24)
  d$scheme <- factor(d$scheme, levels = rev(d$scheme))
  d$label <- paste0(fmt_num(d$or, 2), " (", fmt_num(d$low, 2), "-", fmt_num(d$high, 2), ")")
  raw_xlim <- range(c(1, d$low, d$high), na.rm = TRUE)
  raw_xlim[1] <- max(0.04, raw_xlim[1] / 1.35)
  raw_xlim[2] <- raw_xlim[2] * 1.72
  text_x <- raw_xlim[2] * 0.94
  base_size <- if (isTRUE(preview)) 11 else 14
  p <- ggplot2::ggplot(d, ggplot2::aes(y = scheme)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = scheme), colour = th$teal, linewidth = 1.0, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = or), shape = 23, fill = th$coral, colour = "#FFFFFF", stroke = 0.8, size = if (isTRUE(preview)) 4.0 else 4.8) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = label), hjust = 1, colour = th$ink, size = if (isTRUE(preview)) 2.85 else 3.45, family = sci_gg_family(), fontface = "bold") +
    ggplot2::scale_x_log10(limits = raw_xlim, breaks = sci_or_breaks(raw_xlim), labels = scales::label_number(accuracy = 0.01), expand = ggplot2::expansion(mult = c(0.01, 0.02))) +
    ggplot2::labs(
      title = if (isTRUE(preview)) "敏感性森林图" else "Sensitivity analysis forest plot",
      subtitle = if (isTRUE(preview)) "不同清洗/建模方案下的 OR 与 95% CI" else "Robustness of the main association across alternative analytic decisions",
      x = "Odds ratio (95% CI), log scale",
      y = NULL,
      caption = if (isTRUE(preview)) NULL else "Stable direction across sensitivity scenarios supports robustness."
    ) +
    publication_theme(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      axis.text.y = ggplot2::element_text(face = "bold"),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.margin = if (isTRUE(preview)) ggplot2::margin(14, 46, 14, 14) else ggplot2::margin(20, 58, 22, 22)
    ) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}
