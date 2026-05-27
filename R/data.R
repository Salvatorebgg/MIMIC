`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

fmt_num <- function(x, digits = 2) {
  if (length(x) == 0) return("")
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

fmt_pct <- function(x, digits = 1) {
  if (length(x) == 0) return("")
  ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_p <- function(p) {
  if (length(p) == 0) return("")
  ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}

fmt_int <- function(x) {
  formatC(as.integer(round(x)), big.mark = ",", format = "d")
}

write_csv_excel <- function(x, file) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  lines <- utils::capture.output(utils::write.csv(x, row.names = FALSE, na = ""))
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste(enc2utf8(lines), collapse = "\r\n")), con)
  writeBin(charToRaw("\r\n"), con)
}

open_plot_device <- function(file, width = 3600, height = 2400, res = 360) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(filename = file, width = width, height = height, units = "px", res = res, background = "white")
  } else {
    png(file, width = width, height = height, res = res, bg = "white")
  }
}

mimic_data_url <- function() {
  "https://physionet.org/content/mimiciv/"
}

mimic_citation_url <- function() {
  "https://physionet.org/content/mimiciv/"
}

mimic_topic_catalog <- function() {
  data.frame(
    topic = c("aki_mortality", "sepsis_mortality", "mv_outcome", "custom"),
    title = c("AKI 与 ICU 死亡", "脓毒症与死亡", "机械通气与预后", "自定义分析"),
    why = c(
      "ICU 最常见结局之一，实验室指标丰富，适合展示清洗到模型全流程。",
      "脓毒症是 ICU 核心病种，Sepsis-3 定义清晰，可演示临床表型。",
      "机械通气是 ICU 关键干预，适合做生存分析和亚组比较。",
      "先确认变量和数据结构，再定位文件和清洗方案。"
    ),
    stringsAsFactors = FALSE
  )
}

mimic_download_manifest <- function(topic = "aki_mortality") {
  base <- data.frame(
    item = c("官方入口", "申请条件", "数据库", "版本", "核心表", "导出格式", "关键变量", "伦理要求"),
    value = c(
      "PhysioNet MIMIC-IV",
      "完成 CITI 培训并通过考核",
      "MIMIC-IV",
      "2.2 或更新",
      "patients / admissions / icustays / labevents / chartevents / diagnoses_icd",
      "CSV / parquet / gzip CSV",
      "subject_id / hadm_id / stay_id / admittime / deathtime / creatinine / lactate",
      "PhysioNet 数据使用协议 + 机构伦理"
    ),
    note = c(
      "https://physionet.org/content/mimiciv/",
      "需机构邮箱注册，培训约 2-3 小时",
      "MIT 旗下公开 ICU 数据库",
      "建议直接使用最新稳定版",
      "根据研究问题补充 procedure / pharmacy / microbiology 等",
      "大表建议 parquet 或分块 CSV",
      "合并键为 subject_id / hadm_id / stay_id",
      "不得尝试去识别患者身份"
    ),
    stringsAsFactors = FALSE
  )
  topic_specific <- switch(
    topic,
    aki_mortality = data.frame(
      item = c("暴露定义", "结局定义", "推荐时间窗", "核心实验室", "合并症表"),
      value = c(
        "AKI 分期（KDIGO 肌酐标准）",
        "ICU 内死亡 或 28 天死亡",
        "入住 ICU 前 7 天到 ICU 期间",
        "creatinine / bun / urine_output",
        "diagnoses_icd（hypertension / diabetes / CKD / CHF）"
      ),
      note = c(
        "Stage 1/2/3 或 二元 AKI vs 非 AKI",
        "hospital_expire_flag 或 deathtime 推算",
        "基线肌酐可用 outpatient 或 admission 值",
        "labevents 中 itemid 50912 (creatinine), 51006 (BUN)",
        "ICD-9/10 编码筛选合并症"
      ),
      stringsAsFactors = FALSE
    ),
    sepsis_mortality = data.frame(
      item = c("暴露定义", "结局定义", "推荐时间窗", "核心实验室", "合并症表"),
      value = c(
        "Sepsis-3（感染 + SOFA >= 2）",
        "院内死亡 或 90 天死亡",
        "感染确认后 24h",
        "lactate / wbc / creatinine / platelet / bilirubin",
        "diagnoses_icd（感染源相关编码）"
      ),
      note = c(
        "可用 Angus 算法或 ICD 编码初筛",
        "survive to discharge 或 固定时间窗",
        "注意抗生素使用时间",
        "labevents 中 itemid 50813 (lactate), 51301 (WBC)",
        "需 microbiologyevents 确认感染"
      ),
      stringsAsFactors = FALSE
    ),
    mv_outcome = data.frame(
      item = c("暴露定义", "结局定义", "推荐时间窗", "核心实验室", "合并症表"),
      value = c(
        "机械通气（procedureevents 或 chartevents）",
        "脱机成功 / ICU 死亡 / 28 天死亡",
        "插管前 24h 到拔管",
        "pao2/fio2 / plateau_pressure / peep",
        "diagnoses_icd（ARDS / COPD / CHF）"
      ),
      note = c(
        "procedureevents 中 itemid 225792 等",
        "注意右删失和竞争风险",
        "需 chartevents 中 ventilator 设置",
        "chartevents 中 itemid 223835 (FiO2), 220235 (PaO2)",
        "procedureevents 记录插管/拔管事件"
      ),
      stringsAsFactors = FALSE
    ),
    data.frame(
      item = c("暴露定义", "结局定义", "推荐时间窗", "核心实验室", "合并症表"),
      value = c("自定义", "自定义", "自定义", "自定义", "自定义"),
      note = c("根据研究问题定义", "根据研究问题定义", "根据临床意义设定", "查 d_labitems 找 itemid", "查 d_icd_diagnoses 找编码"),
      stringsAsFactors = FALSE
    )
  )
  rbind(base, topic_specific)
}

mimic_core_tables <- function() {
  data.frame(
    表名 = c("patients", "admissions", "icustays", "labevents", "chartevents", "diagnoses_icd", "procedures_icd", "d_labitems", "d_icd_diagnoses", "microbiologyevents", "pharmacy", "procedureevents"),
    用途 = c(
      "患者基本信息：性别、出生日期、死亡日期",
      "入院信息：入院时间、出院时间、死亡标记、入院类型",
      "ICU 入住：入出 ICU 时间、科室、首次/末次护理单元",
      "实验室检查：所有实验室结果，需联合 d_labitems 查 itemid",
      "床旁记录：生命体征、呼吸机参数、出入量等",
      "诊断编码：ICD-9/10 编码，需联合 d_icd_diagnoses",
      "操作编码：ICD-9/10 手术/操作记录",
      "实验室字典：itemid 与检验项目名称对应",
      "诊断字典：icd_code 与诊断名称对应",
      "微生物培养：血培养、尿培养等结果",
      "用药记录：药物名称、剂量、给药途径",
      "操作事件：插管、拔管、透析等"
    ),
    合并键 = c("subject_id", "subject_id, hadm_id", "subject_id, hadm_id, stay_id", "subject_id, hadm_id", "subject_id, hadm_id, stay_id", "subject_id, hadm_id", "subject_id, hadm_id", NA, NA, "subject_id, hadm_id", "subject_id, hadm_id", "subject_id, hadm_id, stay_id"),
    stringsAsFactors = FALSE
  )
}

mimic_common_itemids <- function() {
  data.frame(
    指标 = c("肌酐", "尿素氮", "白细胞", "血小板", "血红蛋白", "乳酸", "血钠", "血钾", "血氯", "总胆红素", "血糖", "心率", "收缩压", "舒张压", "平均动脉压", "呼吸频率", "体温", "SpO2", "FiO2", "PaO2"),
    itemid = c(50912, 51006, 51301, 51265, 51222, 50813, 50983, 50822, 50902, 50885, 50809, 220045, 220179, 220180, 220181, 220210, 223761, 220277, 223835, 220235),
    单位 = c("mg/dL", "mg/dL", "K/uL", "K/uL", "g/dL", "mmol/L", "mEq/L", "mEq/L", "mEq/L", "mg/dL", "mg/dL", "bpm", "mmHg", "mmHg", "mmHg", "次/分", "°F", "%", "%", "mmHg"),
    说明 = c(
      "AKI 核心指标", "肾功能辅助", "感染/炎症", "凝血/败血症", "贫血", "组织灌注", "电解质", "电解质", "电解质", "肝功能", "代谢", "生命体征", "生命体征", "生命体征", "生命体征", "生命体征", "生命体征（华氏）", "氧合", "通气设置", "氧合"
    ),
    stringsAsFactors = FALSE
  )
}

research_ideas <- function() {
  data.frame(
    方向 = c("AKI 风险预测", "脓毒症预后", "ICU 死亡因素", "机械通气管理", "实验室指标与结局", "合并症负担"),
    适合问题 = c(
      "评估肌酐变化、基线肾功能、合并症与 ICU 内 AKI 发生及死亡的关联",
      "评估乳酸清除率、SOFA 评分动态变化与脓毒症患者 28 天/90 天死亡的关系",
      "构建或验证 ICU 死亡风险预测模型，报告区分度、校准和临床可用性",
      "评估不同通气策略、俯卧位、肺复张与 ARDS 患者脱机成功率或死亡率的关联",
      "研究炎症指标、电解质紊乱、酸碱平衡与 ICU 预后的关系",
      "评估 Charlson 合并症指数或 Elixhauser 评分与 ICU 死亡或住院时长的关系"
    ),
    不适合情况 = c(
      "需要院外长期随访或生活质量终点",
      "需要精确感染源定位和微生物药敏细节",
      "样本量过小或单中心数据外推",
      "需要临床试验级别的干预随机化",
      "单次测量无法反映动态变化时",
      "缺少关键合并症编码或实验室数据时"
    ),
    stringsAsFactors = FALSE
  )
}

database_fit_table <- function() {
  data.frame(
    适配程度 = c("推荐", "谨慎", "探索", "不建议"),
    研究类型 = c("ICU 预后因素、风险预测、临床表型、流行病学描述", "因果推断、治疗效果比较", "罕见病、单病种深度机制", "药物随机对照、手术方式比较"),
    为什么 = c("MIMIC 是真实世界 ICU 大数据，变量丰富，适合假设生成和模型验证。", "观察性数据存在混杂，需用倾向评分、工具变量或 DAG 明确假设。", "样本量可能不足，或缺少关键表型变量。", "MIMIC 不是临床试验，无法提供随机化证据。"),
    写作边界 = c("associated with / independently associated / risk factor / predictive performance", "需加敏感性分析和因果推断方法，明确局限。", "仅作假设生成，需外部验证。", "换用 RCT 或真实世界研究设计。"),
    stringsAsFactors = FALSE
  )
}

make_example_mimic <- function(n = 1800, seed = 20260519) {
  set.seed(seed)
  subject_id <- seq_len(n)
  hadm_id <- subject_id + 100000
  stay_id <- subject_id + 200000

  age <- round(pmin(95, pmax(18, rnorm(n, mean = 64, sd = 16))))
  sex <- sample(c("M", "F"), n, replace = TRUE, prob = c(0.56, 0.44))
  race_group <- sample(c("WHITE", "BLACK", "HISPANIC", "ASIAN", "OTHER"), n, replace = TRUE, prob = c(0.55, 0.15, 0.15, 0.08, 0.07))
  admission_type <- sample(c("EW EMER.", "URGENT", "ELECTIVE", "OBSERVATION"), n, replace = TRUE, prob = c(0.64, 0.20, 0.10, 0.06))
  first_careunit <- sample(c("Medical ICU", "Surgical ICU", "Cardiac ICU", "Trauma SICU", "Neuro ICU"), n, replace = TRUE, prob = c(0.40, 0.22, 0.18, 0.10, 0.10))

  hypertension <- rbinom(n, 1, plogis(-0.8 + 0.018 * age))
  diabetes <- rbinom(n, 1, plogis(-1.2 + 0.022 * age + 0.25 * hypertension))
  chf <- rbinom(n, 1, plogis(-2.0 + 0.03 * age + 0.4 * hypertension + 0.3 * diabetes))
  ckd <- rbinom(n, 1, plogis(-2.5 + 0.025 * age + 0.5 * diabetes + 0.3 * hypertension))
  smoking <- rbinom(n, 1, plogis(-0.5 + 0.015 * age - 0.2 * (sex == "F")))
  copd <- rbinom(n, 1, plogis(-1.8 + 0.02 * age + 0.35 * smoking))

  acute_load <- rbinom(n, 1, plogis(-1.1 + 0.012 * (age - 60) + 0.45 * chf + 0.35 * ckd + 0.25 * copd))
  sofa_lambda <- pmax(0.6, 2.8 + 0.025 * (age - 50) + 1.1 * acute_load + 0.8 * chf + 0.7 * ckd + 0.5 * copd + 0.4 * diabetes)
  sofa_score <- round(pmin(22, pmax(0, stats::rpois(n, sofa_lambda))))
  apsiii_score <- round(pmin(120, pmax(8, rnorm(n, mean = 34 + 0.45 * age + 2.8 * sofa_score + 4 * chf + 3 * ckd, sd = 12))))

  mv_flag <- rbinom(n, 1, plogis(-2.1 + 0.17 * sofa_score + 0.45 * copd + 0.35 * acute_load))
  vasopressor_flag <- rbinom(n, 1, plogis(-2.35 + 0.20 * sofa_score + 0.55 * acute_load + 0.25 * chf))

  baseline_creatinine <- round(pmin(5.5, pmax(0.45, rlnorm(n, meanlog = log(0.85 + 0.004 * age + 0.22 * ckd + 0.08 * diabetes), sdlog = 0.25))), 2)
  aki_prob <- plogis(-1.25 + 0.11 * sofa_score + 0.55 * ckd + 0.25 * diabetes + 0.18 * vasopressor_flag + 0.15 * (age >= 75))
  aki_binary <- rbinom(n, 1, aki_prob)
  stage2_prob <- plogis(-1.6 + 0.15 * sofa_score + 0.35 * ckd + 0.30 * vasopressor_flag)
  stage3_prob <- plogis(-2.7 + 0.18 * sofa_score + 0.45 * ckd + 0.45 * vasopressor_flag)
  aki_stage <- ifelse(aki_binary == 0, 0, 1)
  aki_stage[aki_binary == 1 & rbinom(n, 1, stage2_prob) == 1] <- 2
  aki_stage[aki_binary == 1 & rbinom(n, 1, stage3_prob) == 1] <- 3
  creatinine_multiplier <- ifelse(
    aki_stage == 0, runif(n, 0.80, 1.28),
    ifelse(aki_stage == 1, runif(n, 1.50, 1.95),
      ifelse(aki_stage == 2, runif(n, 2.00, 2.95), runif(n, 3.00, 4.40))
    )
  )
  creatinine_max <- round(pmin(13.5, pmax(0.35, baseline_creatinine * creatinine_multiplier + rnorm(n, 0, 0.12))), 2)

  bun <- round(pmin(180, pmax(5, rnorm(n, mean = 17 + 7.5 * creatinine_max + 2.2 * ckd, sd = 9))), 1)
  lactate <- round(pmin(12, pmax(0.5, rlnorm(n, meanlog = log(1.15 + 0.12 * sofa_score + 0.65 * vasopressor_flag + 0.18 * acute_load), sdlog = 0.42))), 2)
  wbc <- round(pmin(48, pmax(1.5, rnorm(n, mean = 9.2 + 0.42 * sofa_score + 1.6 * acute_load, sd = 4.0))), 2)
  platelet <- round(pmin(760, pmax(18, rnorm(n, mean = 245 - 7.0 * sofa_score - 14 * acute_load, sd = 70))))
  hemoglobin <- round(pmin(17.5, pmax(5.8, rnorm(n, mean = 12.3 - 0.018 * age - 0.12 * ckd, sd = 1.55))), 1)
  sodium <- round(pmin(168, pmax(112, rnorm(n, mean = 138 + 0.35 * vasopressor_flag - 0.18 * sofa_score, sd = 4.7))))
  potassium <- round(pmin(6.9, pmax(2.6, rnorm(n, mean = 4.05 + 0.10 * ckd + 0.05 * aki_binary, sd = 0.48))), 2)
  bilirubin <- round(pmin(22, pmax(0.1, rlnorm(n, meanlog = log(0.75 + 0.045 * sofa_score), sdlog = 0.55))), 2)
  glucose <- round(pmin(650, pmax(55, rnorm(n, mean = 128 + 28 * diabetes + 4 * sofa_score, sd = 42))))

  heart_rate <- round(pmin(175, pmax(42, rnorm(n, mean = 82 + 1.15 * sofa_score + 4 * acute_load, sd = 15))))
  sbp <- round(pmin(220, pmax(62, rnorm(n, mean = 128 - 0.19 * age - 3.2 * vasopressor_flag + 3.0 * chf, sd = 19))))
  dbp <- round(pmin(135, pmax(32, rnorm(n, mean = 72 - 0.10 * age - 1.2 * vasopressor_flag, sd = 11))))
  map <- round((sbp + 2 * dbp) / 3)
  resp_rate <- round(pmin(48, pmax(8, rnorm(n, mean = 18 + 0.58 * sofa_score + 2.0 * mv_flag, sd = 4.2))))
  temperature <- round(pmin(104.8, pmax(94.5, rnorm(n, mean = 98.4 + 0.10 * acute_load + 0.04 * sofa_score, sd = 0.9))), 1)
  spo2 <- round(pmin(100, pmax(72, rnorm(n, mean = 97 - 0.18 * sofa_score - 0.9 * mv_flag, sd = 2.6))))
  fio2 <- round(pmin(100, pmax(21, rnorm(n, mean = 28 + 1.4 * sofa_score + 13 * mv_flag, sd = 9))))

  mort_prob <- plogis(
    -4.35 + 0.022 * (age - 60) + 0.145 * sofa_score + 0.22 * lactate +
      0.050 * pmax(lactate - 2.6, 0)^2 + 0.24 * aki_binary + 0.23 * chf +
      0.18 * ckd + 0.30 * mv_flag + 0.42 * vasopressor_flag
  )
  icu_death <- rbinom(n, 1, mort_prob)
  hosp_death <- rbinom(n, 1, pmin(1, mort_prob * 1.2))
  death_28d <- rbinom(n, 1, pmin(1, mort_prob * 1.35))
  death_90d <- rbinom(n, 1, pmin(1, mort_prob * 1.65))
  death_28d <- pmax(death_28d, hosp_death)
  death_90d <- pmax(death_90d, death_28d)
  icu_los_hours <- round(pmax(4, rgamma(n, shape = 1.8 + 0.06 * sofa_score + 0.55 * mv_flag + 0.35 * aki_binary, scale = 15 + 0.25 * age)))
  hosp_los_days <- round(pmax(1, icu_los_hours / 24 + rgamma(n, shape = 2.1 + 0.2 * aki_binary, scale = 2.8 + 0.18 * sofa_score)))

  add_missing <- function(x, p) {
    idx <- stats::runif(length(x)) < p
    x[idx] <- NA
    x
  }
  baseline_creatinine <- add_missing(baseline_creatinine, 0.025)
  bun <- add_missing(bun, 0.035)
  wbc <- add_missing(wbc, 0.020)
  platelet <- add_missing(platelet, 0.025)
  hemoglobin <- add_missing(hemoglobin, 0.020)
  bilirubin <- add_missing(bilirubin, 0.065)
  fio2 <- add_missing(fio2, 0.040)

  data.frame(
    subject_id = subject_id,
    hadm_id = hadm_id,
    stay_id = stay_id,
    age = age,
    sex = sex,
    race_group = race_group,
    admission_type = admission_type,
    first_careunit = first_careunit,
    hypertension = hypertension,
    diabetes = diabetes,
    chf = chf,
    ckd = ckd,
    copd = copd,
    smoking = smoking,
    sofa_score = sofa_score,
    apsiii_score = apsiii_score,
    baseline_creatinine = baseline_creatinine,
    creatinine_max = creatinine_max,
    bun = bun,
    wbc = wbc,
    platelet = platelet,
    hemoglobin = hemoglobin,
    lactate = lactate,
    sodium = sodium,
    potassium = potassium,
    bilirubin = bilirubin,
    glucose = glucose,
    heart_rate = heart_rate,
    sbp = sbp,
    dbp = dbp,
    map = map,
    resp_rate = resp_rate,
    temperature = temperature,
    spo2 = spo2,
    fio2 = fio2,
    aki_stage = aki_stage,
    aki_binary = aki_binary,
    icu_death = icu_death,
    hosp_death = hosp_death,
    death_28d = death_28d,
    death_90d = death_90d,
    icu_los_hours = icu_los_hours,
    hosp_los_days = hosp_los_days,
    mv_flag = mv_flag,
    vasopressor_flag = vasopressor_flag,
    demo_source = "MIMIC-IV ICU style synthetic teaching cohort; no real patient records",
    stringsAsFactors = FALSE
  )
}

read_user_data <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("csv", "txt")) {
    first_try <- try(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM"), silent = TRUE)
    if (!inherits(first_try, "try-error")) return(first_try)
    return(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (ext %in% c("xls", "xlsx")) {
    if (requireNamespace("readxl", quietly = TRUE)) {
      return(as.data.frame(readxl::read_excel(path), stringsAsFactors = FALSE))
    }
    stop("当前 R 环境缺少 readxl 包，无法读取 Excel 文件。请先安装 readxl，或上传 CSV。")
  }
  stop("暂时支持 CSV、TXT 和 Excel 文件。")
}

demo_mimic_path <- function() {
  file.path("data", "mimic_demo_cohort.csv")
}

load_demo_mimic <- function(n = 1800, seed = 20260519) {
  path <- demo_mimic_path()
  if (file.exists(path)) {
    return(read_user_data(path, basename(path)))
  }
  make_example_mimic(n, seed = seed)
}

read_uploaded_files <- function(datapaths, names) {
  if (length(datapaths) == 0) return(list())
  out <- vector("list", length(datapaths))
  for (i in seq_along(datapaths)) {
    out[[i]] <- read_user_data(datapaths[[i]], names[[i]])
    attr(out[[i]], "source_name") <- names[[i]]
  }
  names(out) <- tools::file_path_sans_ext(basename(names))
  out
}

merge_mimic_files <- function(file_list) {
  if (length(file_list) == 0) stop("没有可合并的数据文件。")
  if (length(file_list) == 1) {
    out <- file_list[[1]]
    out$.merge_strategy <- "单文件"
    return(out)
  }
  # Try to merge by stay_id, then hadm_id, then subject_id
  keys <- c("stay_id", "hadm_id", "subject_id")
  merged <- file_list[[1]]
  for (i in 2:length(file_list)) {
    right <- file_list[[i]]
    key <- NULL
    for (k in keys) {
      if (k %in% names(merged) && k %in% names(right)) {
        key <- k
        break
      }
    }
    if (is.null(key)) {
      warning(paste0("文件 ", names(file_list)[i], " 无法与前面文件合并（缺少共同键）。跳过。"))
      next
    }
    # Determine if right has one-to-many relationship
    right_dup <- any(duplicated(right[[key]]))
    if (right_dup) {
      # Aggregate duplicates by taking first non-NA for each key
      agg <- aggregate(right, by = list(key_val = right[[key]]), FUN = function(x) {
        x <- x[!is.na(x)]
        if (length(x) == 0) return(NA)
        if (is.numeric(x)) return(mean(x, na.rm = TRUE))
        return(x[1])
      })
      agg[[key]] <- agg$key_val
      agg$key_val <- NULL
      right <- agg
    }
    merged <- merge(merged, right, by = key, all.x = TRUE, all.y = FALSE, sort = FALSE)
    # Remove duplicate columns .x / .y
    dup_cols <- grep("\\.x$", names(merged), value = TRUE)
    for (dc in dup_cols) {
      base <- sub("\\.x$", "", dc)
      y_col <- paste0(base, ".y")
      if (y_col %in% names(merged)) {
        merged[[base]] <- ifelse(is.na(merged[[dc]]), merged[[y_col]], merged[[dc]])
        merged[[dc]] <- NULL
        merged[[y_col]] <- NULL
      }
    }
  }
  merged$.merge_strategy <- "多文件合并"
  merged
}

guess_column <- function(names_vec, candidates) {
  if (length(names_vec) == 0) return("")
  low <- tolower(names_vec)
  for (candidate in candidates) {
    hit <- which(low == tolower(candidate))
    if (length(hit) > 0) return(names_vec[hit[1]])
  }
  ""
}

auto_detect_mimic_columns <- function(data) {
  names_vec <- names(data)
  mapping <- list()
  mapping$subject_id <- guess_column(names_vec, c("subject_id", "patient_id", "pat_id", "id"))
  mapping$hadm_id <- guess_column(names_vec, c("hadm_id", "adm_id", "admission_id"))
  mapping$stay_id <- guess_column(names_vec, c("stay_id", "icustay_id", "icu_stay_id"))
  mapping$age <- guess_column(names_vec, c("age", "patient_age", "age_years"))
  mapping$sex <- guess_column(names_vec, c("sex", "gender", "patient_sex"))
  mapping$race <- guess_column(names_vec, c("race_group", "race", "ethnicity", "patient_race"))
  mapping$sofa <- guess_column(names_vec, c("sofa_score", "sofa", "sequential_organ_failure"))
  mapping$apsiii <- guess_column(names_vec, c("apsiii_score", "apsiii", "aps"))
  mapping$creatinine <- guess_column(names_vec, c("creatinine_max", "creatinine", "crea", "scr"))
  mapping$baseline_creatinine <- guess_column(names_vec, c("baseline_creatinine", "baseline_crea", "base_creatinine"))
  mapping$bun <- guess_column(names_vec, c("bun", "blood_urea_nitrogen"))
  mapping$wbc <- guess_column(names_vec, c("wbc", "white_blood_cell", "leukocyte"))
  mapping$platelet <- guess_column(names_vec, c("platelet", "plt", "platelets"))
  mapping$hemoglobin <- guess_column(names_vec, c("hemoglobin", "hgb", "hb"))
  mapping$lactate <- guess_column(names_vec, c("lactate", "lactate_mmol"))
  mapping$sodium <- guess_column(names_vec, c("sodium", "na"))
  mapping$potassium <- guess_column(names_vec, c("potassium", "k"))
  mapping$bilirubin <- guess_column(names_vec, c("bilirubin", "bili", "total_bilirubin"))
  mapping$glucose <- guess_column(names_vec, c("glucose", "glu"))
  mapping$heart_rate <- guess_column(names_vec, c("heart_rate", "hr", "pulse"))
  mapping$sbp <- guess_column(names_vec, c("sbp", "sys_bp", "systolic_bp"))
  mapping$dbp <- guess_column(names_vec, c("dbp", "dia_bp", "diastolic_bp"))
  mapping$map <- guess_column(names_vec, c("map", "mean_arterial_pressure"))
  mapping$resp_rate <- guess_column(names_vec, c("resp_rate", "respiratory_rate", "rr"))
  mapping$temperature <- guess_column(names_vec, c("temperature", "temp"))
  mapping$spo2 <- guess_column(names_vec, c("spo2", "o2_saturation", "sao2"))
  mapping$fio2 <- guess_column(names_vec, c("fio2", "fi_o2"))
  mapping$hypertension <- guess_column(names_vec, c("hypertension", "htn"))
  mapping$diabetes <- guess_column(names_vec, c("diabetes", "dm"))
  mapping$chf <- guess_column(names_vec, c("chf", "congestive_heart_failure", "heart_failure"))
  mapping$ckd <- guess_column(names_vec, c("ckd", "chronic_kidney_disease", "renal_disease"))
  mapping$copd <- guess_column(names_vec, c("copd", "chronic_obstructive_pulmonary"))
  mapping$smoking <- guess_column(names_vec, c("smoking", "smoker"))
  mapping$aki_binary <- guess_column(names_vec, c("aki_binary", "aki", "acute_kidney_injury"))
  mapping$aki_stage <- guess_column(names_vec, c("aki_stage", "aki_grade", "kdigo_stage"))
  mapping$icu_death <- guess_column(names_vec, c("icu_death", "icu_mortality", "death_icu"))
  mapping$hosp_death <- guess_column(names_vec, c("hosp_death", "hospital_mortality", "death_hosp"))
  mapping$death_28d <- guess_column(names_vec, c("death_28d", "mortality_28d", "day28_death", "death_28_day"))
  mapping$death_90d <- guess_column(names_vec, c("death_90d", "mortality_90d", "day90_death", "death_90_day"))
  mapping$icu_los_hours <- guess_column(names_vec, c("icu_los_hours", "icu_los", "icu_length_of_stay"))
  mapping$hosp_los_days <- guess_column(names_vec, c("hosp_los_days", "hosp_los", "hospital_los"))
  mapping$mv_flag <- guess_column(names_vec, c("mv_flag", "mechanical_ventilation", "ventilated"))
  mapping$vasopressor_flag <- guess_column(names_vec, c("vasopressor_flag", "vasopressor", "vasopressors"))
  mapping
}

column_dictionary <- function() {
  data.frame(
    变量 = c("subject_id", "hadm_id", "stay_id", "age", "sex", "race_group", "sofa_score", "apsiii_score", "creatinine_max", "baseline_creatinine", "bun", "wbc", "platelet", "hemoglobin", "lactate", "sodium", "potassium", "bilirubin", "glucose", "heart_rate", "sbp", "dbp", "map", "resp_rate", "temperature", "spo2", "fio2", "aki_binary", "aki_stage", "icu_death", "hosp_death", "death_28d", "death_90d", "icu_los_hours", "hosp_los_days", "mv_flag", "vasopressor_flag"),
    含义 = c(
      "患者唯一编号", "入院唯一编号", "ICU 入住唯一编号",
      "年龄（岁）", "性别", "种族分组",
      "SOFA 评分", "APS-III 评分",
      "最高肌酐（mg/dL）", "基线肌酐（mg/dL）", "血尿素氮（mg/dL）", "白细胞（K/uL）", "血小板（K/uL）", "血红蛋白（g/dL）",
      "乳酸（mmol/L）", "血钠（mEq/L）", "血钾（mEq/L）", "总胆红素（mg/dL）", "血糖（mg/dL）",
      "心率（bpm）", "收缩压（mmHg）", "舒张压（mmHg）", "平均动脉压（mmHg）", "呼吸频率（次/分）", "体温（华氏）", "血氧饱和度（%）", "吸入氧浓度（%）",
      "AKI 二元（0/1）", "AKI 分期（0-3）",
      "ICU 内死亡（0/1）", "院内死亡（0/1）", "28-day mortality（0/1）", "90-day mortality（0/1）",
      "ICU 住院时长（小时）", "住院时长（天）",
      "机械通气（0/1）", "血管活性药物（0/1）"
    ),
    常见来源 = c(
      "patients", "admissions", "icustays",
      "admissions/patients", "patients", "admissions",
      "计算 / 文献", "计算 / 文献",
      "labevents", "labevents/admissions", "labevents", "labevents", "labevents", "labevents",
      "labevents", "labevents", "labevents", "labevents", "labevents",
      "chartevents", "chartevents", "chartevents", "chartevents", "chartevents", "chartevents", "chartevents", "chartevents",
      "labevents 计算", "labevents 计算",
      "icustays / admissions", "admissions", "derived / follow-up", "derived / follow-up",
      "icustays", "admissions",
      "procedureevents/chartevents", "pharmacy"
    ),
    stringsAsFactors = FALSE
  )
}

download_route <- function() {
  data.frame(
    步骤 = paste0("步骤 ", 1:6),
    操作 = c(
      "注册 PhysioNet 账号（需机构邮箱）",
      "完成 CITI 培训课程（人体受试者研究）",
      "申请 MIMIC-IV 数据访问权限",
      "下载目标 CSV/parquet 文件到本地",
      "保留数据字典（d_labitems, d_icd_diagnoses 等）",
      "按 subject_id/hadm_id/stay_id 合并后上传分析"
    ),
    质量提醒 = c(
      "必须使用机构邮箱（.edu/.org/.gov）",
      "培训证书需保存，申请时需要填写编号",
      "审批通常 1-3 个工作日",
      "大表建议分块下载或用 parquet 格式",
      "不要删除字典表，后续变量识别需要",
      "合并前确认键值唯一性，避免笛卡尔积"
    ),
    stringsAsFactors = FALSE
  )
}

mimic_route_cards <- function() {
  data.frame(
    step = c("01", "02", "03", "04", "05"),
    title = c("定题", "授权", "清洗", "分析", "写作"),
    text = c(
      "确认人群、暴露、结局与时间窗。",
      "PhysioNet 注册 + CITI 培训 + 申请权限。",
      "按 stay_id 合并，确认变量，处理缺失。",
      "Table 1、模型、RCS、森林图、敏感性。",
      "摘要、Methods、Results、Discussion。"
    ),
    stringsAsFactors = FALSE
  )
}

pitfall_table <- function() {
  data.frame(
    易错点 = c("忽视 ICU 时间动态", "合并症编码漏查", "把 AKI 当作基线变量", "忽略右删失", "单表直接分析", "把关联写成因果"),
    为什么错 = c(
      "ICU 数据是纵向的，实验室和生命体征随时间变化，直接取单次值可能丢失关键动态信息。",
      "MIMIC 诊断编码在 diagnoses_icd 中，需联合 d_icd_diagnoses 解码，漏查会低估合并症比例。",
      "AKI 是入住 ICU 后发生的结局，不能作为基线协变量纳入死亡预测（除非做时间依赖性分析）。",
      "出院存活、转院、失访都是右删失，生存分析需正确处理，不能直接删除。",
      "MIMIC 核心数据分散在 10+ 张表中，单表分析会丢失关键变量。",
      "MIMIC 是观察性 ICU 数据，只能报告关联，不能声称治疗效果或因果结论。"
    ),
    正确做法 = c(
      "明确时间窗（如 ICU 前 24h 到 ICU 第 3 天），取最高/最低/均值，或做时间依赖性 Cox。",
      "用 ICD 编码列表系统筛选合并症，参考 Elixhauser 或 Charlson 编码集。",
      "区分基线肾功能（pre-admission / admission）和 ICU 期间 AKI。",
      "使用 survival::Surv(time, event) 正确标记删失。",
      "按 subject_id / hadm_id / stay_id 合并 patients + admissions + icustays + labevents + chartevents + diagnoses_icd。",
      "使用 associated with / independently associated / risk factor，不写 causal effect。"
    ),
    stringsAsFactors = FALSE
  )
}

figure_recipe_catalog <- function() {
  data.frame(
    图表 = c("Figure 1 样本筛选流程图", "Figure 2 变量缺失率图", "Figure 3 暴露分布图", "Figure 4 模型阶梯图", "Figure 5 Kaplan-Meier 曲线", "Figure 6 RCS 曲线", "Figure 7 亚组森林图", "Supplement 敏感性森林图"),
    作用 = c(
      "让读者看到从原始 MIMIC 数据到最终分析集的每一步排除。",
      "快速判断关键变量缺失是否会影响样本代表性。",
      "查看暴露在不同结局人群中的分布是否有明显位移。",
      "说明结果在逐步校正后是否稳定，是论文主结论核心。",
      "展示 ICU 死亡或出院的时间动态，适合时间-事件结局。",
      "呈现非线性或阈值关系，提升图形表现力和临床解释空间。",
      "检查性别、年龄、SOFA、合并症等亚组中方向是否一致。",
      "证明结论不是由极端值、缺失或某个调整变量驱动。"
    ),
    图注要写 = c(
      "说明初始样本、年龄限制、关键变量缺失和最终 N。",
      "说明缺失率的计算人群和关键变量定义。",
      "说明密度曲线或构成比例的分组依据。",
      "说明 Model 1/2/3 的调整变量和 OR/HR 单位。",
      "说明随访时间、删失比例、Log-rank P 值。",
      "说明节点数、参考值、阴影代表 95%CI、P for non-linearity。",
      "说明每个亚组的调整变量和 P for interaction 是否检验。",
      "说明敏感性方案与主分析结论是否一致。"
    ),
    stringsAsFactors = FALSE
  )
}

report_interpretation_map <- function() {
  data.frame(
    结果模块 = c("样本筛选", "Table 1", "主模型", "KM 曲线", "RCS", "森林图", "敏感性分析"),
    该怎么看 = c(
      "先看最终 N 是否足够，排除是否主要来自暴露/结局缺失。",
      "看暴露组与参照组在年龄、SOFA、合并症等混杂因素上是否差异明显。",
      "看完全校正模型方向、95%CI 和 P 值是否稳定。",
      "看组间曲线是否分离、中位生存时间差异和 Log-rank P。",
      "看曲线是否穿过 HR=1、是否存在阈值或非线性。",
      "看亚组方向是否一致，不要只挑显著亚组写。",
      "看不同定义或排除方案后 OR/HR 是否明显改变。"
    ),
    论文句式 = c(
      "A total of [N] ICU admissions were included after applying exclusion criteria.",
      "Baseline characteristics differed across exposure groups, particularly for ...",
      "The association remained robust after multivariable adjustment.",
      "Kaplan-Meier curves showed significantly different survival probabilities (log-rank P = [p]).",
      "Restricted cubic spline analysis suggested a [linear/non-linear] association.",
      "The association was generally consistent across prespecified subgroups.",
      "Sensitivity analyses yielded similar estimates, supporting robustness."
    ),
    stringsAsFactors = FALSE
  )
}

title_templates <- function() {
  data.frame(
    类型 = c("核心关联型", "非线性型", "亚组型", "预测模型型"),
    模板 = c(
      "Association between [exposure] and [outcome] in critically ill patients: a retrospective cohort study using MIMIC-IV",
      "Non-linear association of [exposure] with [outcome] in the ICU: evidence from MIMIC-IV",
      "[Exposure] and [outcome] in ICU patients: findings from MIMIC-IV, with sex-specific effects",
      "Development and validation of a prediction model for [outcome] in ICU patients: the MIMIC-IV cohort"
    ),
    适用场景 = c("最通用，适合初稿", "RCS P_non-linear 显著时", "交互作用或森林图有亮点时", "预测模型为主的研究"),
    stringsAsFactors = FALSE
  )
}

discussion_template <- function() {
  c(
    "1. 主要发现总结：In this large retrospective ICU cohort, we found that ...",
    "2. 与既往研究比较：Our findings are consistent with previous ICU studies reporting ... However, discrepancies may be due to differences in case mix, severity scoring and covariate adjustment.",
    "3. 机制解释：Several biological mechanisms may explain this association. First, ... Second, ... Third, ...",
    "4. 临床意义：Our findings have important clinical implications. Clinicians should pay attention to ...",
    "5. 优势与局限：Strengths include large ICU sample size, granular laboratory and physiologic data. Limitations include single-center bias, residual confounding, missing data in laboratory records and limited generalizability outside the Beth Israel Deaconess Medical Center."
  )
}

subgroup_labels <- function() {
  c(
    "Overall", "Sex: Male", "Sex: Female",
    "Age: <65 yrs", "Age: >=65 yrs",
    "SOFA: <8", "SOFA: >=8",
    "AKI: No", "AKI: Yes",
    "MV: No", "MV: Yes"
  )
}

submission_checklist <- function() {
  data.frame(
    项目 = c("STROBE 队列研究 22 项", "样本筛选流程图", "ICU 时间窗声明", "变量定义", "缺失处理", "RCS 说明", "亚组与交互", "敏感性分析", "伦理声明", "数据可用性", "代码可复现"),
    检查内容 = c(
      "标题、摘要、方法、结果、讨论均符合队列研究/横断面报告规范。",
      "写清初始样本、年龄排除、缺失排除、最终分析样本。",
      "说明实验室时间窗、生命体征取值策略（最高/最低/均值）。",
      "暴露、结局、协变量来自 MIMIC 数据字典或文献定义。",
      "说明缺失比例及处理方式（完整案例分析或多重插补）。",
      "说明节点数、参考值、P for non-linearity。",
      "说明分层变量和 P for interaction。",
      "至少包含不同定义或排除极端值方案。",
      "说明 MIMIC 已获机构伦理批准，PhysioNet 数据使用协议已签署。",
      "提供 PhysioNet 官方公开数据链接。",
      "保存文件表、清洗脚本、分析脚本和版本信息。"
    ),
    stringsAsFactors = FALSE
  )
}
