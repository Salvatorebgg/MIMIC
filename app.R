library(shiny)
library(htmltools)

options(sass.cache = FALSE, shiny.maxRequestSize = 300 * 1024^2)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

soft_badge <- function(text, cls = "badge-mint") {
  span(class = paste("soft-badge", cls), text)
}

metric_card <- function(label, value, sub = NULL) {
  div(class = "metric-card", div(class = "metric-label", label), div(class = "metric-value", value), if (!is.null(sub)) div(class = "metric-sub", sub))
}

compact_table <- function(data) {
  data_expr <- substitute(data)
  data_env <- parent.frame()
  renderTable({ eval(data_expr, data_env) }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")
}

section_head <- function(step, title, desc) {
  div(class = "step-head", span(class = "step-badge", step), div(div(class = "step-title", title), div(class = "step-desc", desc)))
}

tip_box <- function(title, body, type = "info") {
  div(class = paste("tip-box", type), div(class = "tip-title", title), div(class = "tip-body", body))
}

resource_button <- function(output_id, label) {
  downloadButton(output_id, label, class = "download-btn")
}

path_card <- function(step, title, text) {
  div(class = "path-card", div(class = "path-step", step), div(class = "path-title", title), div(class = "path-text", text))
}

hero_action <- function(id, title, sub = NULL, cls = "primary") {
  actionButton(id, label = tagList(span(class = "hero-action-title", title), if (!is.null(sub)) span(class = "hero-action-sub", sub)), class = paste("hero-action", cls))
}

template_card <- function(title, tag, body) {
  body <- paste(as.character(body), collapse = "\n")
  div(class = "template-card", div(class = "template-card-head", h4(title), span(class = "template-tag", tag)), div(class = "template-card-body", body))
}

figure_panel <- function(title, tag, output_id, height = "520px", download_id = NULL, download_label = NULL, table_output = NULL, wide = FALSE) {
  div(class = paste("figure-card", if (wide) "wide" else ""),
    div(class = "figure-card-title", h4(title), span(tag)),
    div(class = "plot-wrap", plotOutput(output_id, height = height)),
    if (!is.null(table_output)) tagList(br(), div(class = "table-scroll", tableOutput(table_output))),
    if (!is.null(download_id)) downloadButton(download_id, download_label %||% "下载 PNG", class = "download-btn"))
}

table_panel <- function(title, tag, output_id, download_id = NULL, download_label = NULL) {
  div(class = "table-card",
    div(class = "analysis-section-head", h4(title), span(tag)),
    div(class = "table-scroll", tableOutput(output_id)),
    if (!is.null(download_id)) tagList(br(), downloadButton(download_id, download_label %||% "下载 CSV", class = "download-btn")))
}

empty_state <- function(title, text) {
  div(class = "empty-state", div(class = "empty-ring"), h4(title), p(text))
}

simple_table_ui <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(div(class = "empty-state", "暂无可显示内容"))
  tags$table(class = "table shiny-table table-striped table-hover", tags$thead(tags$tr(lapply(names(df), tags$th))), tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = FALSE], tags$td)))))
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

mapping_input <- function(id, label, selected = "") {
  selectInput(id, label, choices = c("未选择" = "", example_columns), selected = selected, selectize = FALSE)
}

example_columns <- names(make_example_mimic(20))

style_block <- tags$style(HTML("
  body { background: linear-gradient(135deg, rgba(222, 242, 237, 0.72) 0%, rgba(255,255,255,0) 36%), linear-gradient(225deg, rgba(255, 236, 222, 0.62) 0%, rgba(255,255,255,0) 34%), linear-gradient(180deg, #fbfcfb 0%, #f5f8f7 54%, #f8fbfa 100%); font-family: 'Noto Sans SC', 'Microsoft YaHei', Arial, sans-serif; color: #24343b; }
  @keyframes riseIn { from { opacity:0; transform: translateY(8px); } to { opacity:1; transform: translateY(0); } }
  .app-shell { max-width: 1360px; margin: 18px auto; padding: 0 12px 34px; }
  .hero { background: linear-gradient(135deg, rgba(255,255,255,0.86) 0%, rgba(236,247,243,0.84) 55%, rgba(255,246,238,0.82) 100%); backdrop-filter: blur(18px); -webkit-backdrop-filter: blur(18px); border: 1px solid rgba(220,235,230,0.78); border-radius: 18px; padding: 34px 36px; margin-bottom: 12px; box-shadow: 0 26px 64px rgba(91, 119, 110, 0.13); display: grid; grid-template-columns: minmax(0,1.55fr) minmax(320px,.72fr); gap: 28px; align-items: center; animation: riseIn .45s ease both; }
  .hero-kicker { display:inline-flex; align-items:center; gap:8px; color:#5f8077; font-size:13px; font-weight:850; letter-spacing:.04em; text-transform:uppercase; margin-bottom:10px; }
  .hero-title { font-size: 38px; font-weight: 860; color: #17313a; margin-bottom: 12px; letter-spacing: 0; line-height:1.18; }
  .hero-subtitle { max-width: 780px; font-size: 17px; color: #53686f; line-height: 1.75; }
  .hero-actions { display:flex; gap:12px; flex-wrap:wrap; margin-top:22px; }
  .hero-action { min-width:166px; min-height:56px; border-radius:12px; border:1px solid rgba(195,212,225,.9); box-shadow:0 12px 26px rgba(70,100,120,.10); padding:11px 16px; text-align:left; transition: transform .18s ease, box-shadow .18s ease, border-color .18s ease; }
  .hero-action:hover { transform: translateY(-2px); box-shadow:0 18px 34px rgba(70,100,120,.16); border-color:#b0c8d8; }
  .hero-action.primary { background:linear-gradient(135deg,#dff1ea,#e8eefb 60%,#fff1e7); color:#274249; }
  .hero-action.secondary { background:rgba(255,255,255,.82); color:#2a3d4a; }
  .hero-action-title { display:block; font-weight:850; font-size:15px; line-height:1.25; }
  .hero-action-sub { display:block; font-size:12px; color:#5f6f7a; margin-top:4px; line-height:1.25; }
  .hero-stats { display: grid; grid-template-columns: repeat(2, minmax(120px, 1fr)); gap: 12px; min-width: 0; }
  .hero-stat { background: rgba(255,255,255,0.68); backdrop-filter: blur(14px); border: 1px solid rgba(220,232,240,0.86); border-radius: 14px; padding: 18px 14px; text-align: center; transition: transform .18s ease, box-shadow .18s ease; }
  .hero-stat:hover { transform: translateY(-2px); box-shadow:0 12px 24px rgba(70,100,120,.12); }
  .hero-stat .num { font-size: 30px; font-weight: 860; color: #2a5a6a; line-height:1; }
  .hero-stat .label { font-size: 13px; color: #5a6d78; margin-top: 8px; }
  .nav-pills { margin-bottom: 16px; }
  .nav-pills > li { margin-right: 8px; margin-bottom: 8px; }
  .nav-pills > li > a, .nav-pills .nav-link { border-radius: 10px; color: #4a5c6a; background: rgba(255,255,255,0.72); backdrop-filter: blur(12px); border: 1px solid #d8e4ec; font-weight: 760; transition: transform .18s ease, box-shadow .18s ease, background .18s ease; }
  .nav-pills > li > a:hover, .nav-pills .nav-link:hover { transform: translateY(-1px); box-shadow:0 10px 22px rgba(70,100,120,.10); }
  .nav-pills > li.active > a, .nav-pills > li.active > a:focus, .nav-pills > li.active > a:hover, .nav-pills .nav-link.active { color: #1f2937; background: linear-gradient(135deg, #e0f0f5 0%, #e4ebf7 60%, #fff0e6 100%); border: 1px solid #c8d8e4; }
  .soft-card { background: rgba(255,255,255,0.76); backdrop-filter: blur(16px); -webkit-backdrop-filter: blur(16px); border: 1px solid rgba(220,232,240,0.86); border-radius: 10px; padding: 20px 21px; margin-bottom: 16px; box-shadow: 0 16px 38px rgba(80,110,130,0.08); animation: riseIn .38s ease both; }
  .card-input { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(250,252,254,0.96)); }
  .card-note { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(255,250,245,0.96)); }
  .step-head { display: flex; align-items: center; gap: 16px; padding-bottom: 17px; margin-bottom: 18px; border-bottom: 2px dashed #d8e4e8; }
  .step-badge { display:inline-flex; align-items:center; justify-content:center; min-width:90px; min-height:40px; padding: 8px 14px; background: linear-gradient(135deg,#ef5b21,#e22b2b); color:#fff; border-radius: 999px; font-weight: 820; font-size: 13px; box-shadow: 0 9px 22px rgba(234,88,12,0.18); }
  .step-title { font-size: 25px; font-weight: 820; color: #0f1f2e; line-height: 1.25; }
  .step-desc { color: #4a5c6a; line-height: 1.65; margin-top: 4px; font-size:15px; }
  .section-title { font-size: 19px; font-weight: 820; color: #2a3d4a; margin: 0 0 13px; }
  .form-label, .control-label { font-weight: 670; color: #2a3d4a; }
  .form-control, .form-select, select { border-radius: 8px !important; border: 1px solid #d0dde6; min-height: 42px; background: #fcfdfe; }
  .calc-btn, .download-btn, .secondary-btn { width: 100%; min-height: 44px; border-radius: 10px; font-weight: 780; color: #2a3d4a; border: 1px solid #d0dde6; box-shadow: none !important; margin-bottom: 10px; transition: transform .18s ease, box-shadow .18s ease, background .18s ease; }
  .calc-btn, .download-btn { background: linear-gradient(135deg, #e0f0f5 0%, #e4ebf7 54%, #fff0e6 100%); }
  .secondary-btn { background: #fff; }
  .calc-btn:hover, .download-btn:hover, .secondary-btn:hover { background: linear-gradient(135deg, #d4e8ef 0%, #d8e3f5 55%, #fde8d8 100%); border-color: #b8d0dc; transform: translateY(-1px); box-shadow: 0 10px 22px rgba(70,100,120,.12) !important; }
  .soft-badge { display:inline-block; padding: 6px 11px; border-radius:999px; font-size:12px; font-weight:720; margin: 0 6px 8px 0; }
  .badge-mint { background:#e8f4f0; color:#3a6b5a; } .badge-lilac{background:#f0ebf8;color:#5a4a6a;} .badge-peach{background:#fff1e7;color:#8a5a3a;} .badge-sky{background:#eaf2fa;color:#4a6a7a;}
  .gate-grid, .action-grid-lite { display:grid; grid-template-columns: repeat(4,minmax(0,1fr)); gap:12px; margin: 12px 0 4px; }
  .gate-card, .action-card-lite { background:rgba(255,255,255,.78); border:1px solid rgba(220,232,240,.92); border-radius:14px; padding:16px; min-height:108px; transition: transform .18s ease, box-shadow .18s ease; }
  .gate-card:hover, .action-card-lite:hover { transform: translateY(-2px); box-shadow:0 16px 30px rgba(70,100,120,.10); }
  .gate-num { display:inline-flex; width:34px; height:34px; align-items:center; justify-content:center; border-radius:999px; background:#fff1e7; color:#8a4a1a; font-weight:850; margin-bottom:10px; }
  .gate-title, .action-card-lite h4 { margin:4px 0 7px; font-size:17px; color:#0f1f2e; font-weight:850; }
  .gate-body, .action-card-lite p { margin:0; font-size:14px; color:#4a5c6a; line-height:1.5; }
  .result-dock { background:rgba(255,255,255,.72); border:1px solid rgba(216,228,232,.92); border-radius:12px; padding:16px; margin-top:12px; box-shadow:0 18px 38px rgba(70,100,120,.07); }
  .analysis-workspace .nav-pills { display:flex; flex-wrap:wrap; gap:8px; margin:12px 0 16px; border-bottom:0; }
  .analysis-workspace .nav-pills > li { float:none; margin:0; }
  .analysis-workspace .nav-pills > li > a { border:1px solid #d0dde6; border-radius:9px; color:#2a3d4a; background:#fff; font-weight:830; padding:9px 14px; }
  .analysis-workspace .nav-pills > li.active > a, .analysis-workspace .nav-pills > li.active > a:focus, .analysis-workspace .nav-pills > li.active > a:hover { color:#0f1f2e; background:linear-gradient(135deg,#e4f0f5,#fff3e9); border-color:#c8d8d4; box-shadow:0 10px 20px rgba(70,100,120,.09); }
  .analysis-section { border:1px solid #e0eaee; border-radius:10px; background:#fff; padding:14px; margin:12px 0; }
  .analysis-section-head { display:flex; align-items:center; justify-content:space-between; gap:12px; margin-bottom:12px; }
  .analysis-section-head h4 { margin:0; color:#0f1f2e; font-size:16px; font-weight:850; }
  .analysis-section-head span { color:#5a6d78; font-size:12px; }
  .workspace-tabs .nav-pills { display:flex; flex-wrap:wrap; gap:8px; margin:0 0 14px; border-bottom:0; }
  .workspace-tabs .nav-pills > li { float:none; margin:0; }
  .workspace-tabs .nav-pills > li > a { border:1px solid #d0dde6; border-radius:9px; color:#2a3d4a; background:#fff; font-weight:830; padding:9px 14px; }
  .workspace-tabs .nav-pills > li.active > a, .workspace-tabs .nav-pills > li.active > a:focus, .workspace-tabs .nav-pills > li.active > a:hover { color:#0f1f2e; background:linear-gradient(135deg,#e4f0f5,#fff3e9); border-color:#c8d8d4; box-shadow:0 10px 20px rgba(70,100,120,.09); }
  .horizontal-workbench { align-items:flex-start; }
  .side-stack { display:grid; grid-template-columns:1fr; gap:14px; }
  .side-stack .soft-card { margin-bottom:0; }
  .executive-grid { display:grid; grid-template-columns:minmax(0,1.15fr) minmax(330px,.85fr); gap:14px; align-items:start; }
  .figure-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:14px; align-items:start; }
  .figure-grid.three { grid-template-columns:repeat(3,minmax(0,1fr)); }
  .figure-card { border:1px solid #e0eaee; border-radius:10px; background:#fff; padding:13px; min-width:0; box-shadow:0 10px 24px rgba(70,100,120,.05); }
  .figure-card.wide { grid-column:1 / -1; }
  .figure-card .plot-wrap { margin-top:8px; }
  .figure-card .download-btn { margin:10px 0 0; }
  .figure-card-title { display:flex; align-items:center; justify-content:space-between; gap:10px; margin-bottom:8px; }
  .figure-card-title h4 { margin:0; color:#0f1f2e; font-size:15px; font-weight:850; line-height:1.35; }
  .figure-card-title span { color:#5a6d78; font-size:12px; white-space:nowrap; }
  .table-card { border:1px solid #e0eaee; border-radius:10px; background:#fff; padding:13px; min-width:0; }
  .compact-card { border:1px solid #e0eaee; border-radius:10px; background:#fff; padding:14px; margin-bottom:12px; }
  .writing-grid { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:12px; }
  .metric-grid { display:grid; grid-template-columns: repeat(4,minmax(0,1fr)); gap:12px; margin-bottom: 12px; }
  .metric-card { background: linear-gradient(180deg,#ffffff,#fbfcfd); border:1px solid #e0eaee; border-radius:10px; padding:14px; }
  .metric-label { color:#5a6d78; font-size:12px; font-weight:730; }
  .metric-value { color:#0f1f2e; font-size:24px; font-weight:850; margin-top:6px; }
  .metric-sub { color:#6a7d88; font-size:12px; margin-top:5px; }
  .download-row { display:grid; grid-template-columns: repeat(3, minmax(0,1fr)); gap:10px; align-items:center; }
  .compact-result-downloads { margin: 0 0 14px; }
  .table-scroll { overflow:auto; max-width:100%; }
  .table { background:#fff; border-radius:10px; overflow:hidden; font-size:13px; }
  .table th { background:#f0f5f8; color:#1f2a35; white-space:nowrap; }
  .table td { vertical-align:middle !important; color:#2a3d4a; }
  .plot-wrap { background:#fff; border:1px solid #e0eaee; border-radius:10px; padding:8px; overflow:hidden; }
  .plot-wrap-flow { background:linear-gradient(135deg,rgba(247,251,252,.86),rgba(255,250,246,.78)); }
  .tip-box { border-radius:10px; padding:13px 15px; margin:10px 0; line-height:1.65; border:1px solid #d4e4e8; background:#f0f7f8; color:#2a3d4a; }
  .tip-box.warning { background:#fff7ed; border-color:#fed7aa; color:#7c2d12; }
  .tip-box.danger { background:#fff5f5; border-color:#f4c7c1; color:#8f1f1f; }
  .tip-box.success { background:#f0faf6; border-color:#cce5dc; color:#145c40; }
  .tip-title { font-weight:850; color:#1f2a35; margin-bottom:4px; }
  .tip-body { font-size:13px; }
  .mini-link { display:inline-flex; align-items:center; justify-content:center; min-height:34px; padding:7px 12px; border-radius:9px; background:#fff7ed; border:1px solid #fed7aa; color:#8a3f18; text-decoration:none; font-weight:780; font-size:12px; }
  .muted-line { color:#5a6d78; line-height:1.65; margin:0; }
  .keyword-strip { display:flex; flex-wrap:wrap; gap:8px; margin:12px 0; }
  .keyword-pill { padding:6px 10px; border-radius:999px; background:#eef5f8; color:#3a5a6a; font-size:12px; font-weight:760; }
  .empty-state { min-height:150px; display:flex; flex-direction:column; align-items:center; justify-content:center; text-align:center; background:linear-gradient(135deg,rgba(247,250,252,.86),rgba(255,250,246,.78)); border:1px dashed rgba(180,205,215,.95); border-radius:12px; padding:22px; color:#5a6d78; margin:10px 0 14px; }
  .empty-ring { width:46px; height:46px; border:5px solid #e8f0f4; border-top-color:#2a5a6a; border-radius:999px; margin-bottom:10px; }
  .upload-status { border-radius:10px; padding:12px 14px; font-size:13px; line-height:1.5; margin:10px 0; border:1px solid #d8e4e8; }
  .upload-status.success { background:#f0faf6; color:#145c40; border-color:#cce5dc; }
  .upload-status.idle { background:#fff7ed; color:#7c2d12; border-color:#fed7aa; }
  .error-box { background:#fff5f5; border:1px solid #f4c7c1; color:#8f1f1f; border-radius:10px; padding:12px; margin:10px 0; }
  .template-card { background:#fff; border:1px solid #d8e4e8; border-radius:12px; padding:15px; margin-bottom:14px; }
  .template-card-head { display:flex; align-items:center; justify-content:space-between; gap:10px; border-bottom:1px solid #eaf0f2; padding-bottom:10px; margin-bottom:10px; }
  .template-card h4 { margin:0; font-size:16px; font-weight:850; color:#0f1f2e; }
  .template-tag { background:#fff1e7; color:#8a4f1f; border-radius:999px; padding:5px 10px; font-size:12px; font-weight:820; }
  .template-card-body, .template-box { white-space:pre-wrap; color:#2a3d4a; line-height:1.72; font-size:14px; }
  .visual-flow { display:grid; grid-template-columns: repeat(6, minmax(90px,1fr)); gap: 10px; align-items: stretch; background:linear-gradient(135deg,rgba(247,251,252,.86),rgba(255,250,246,.8)); border:1px solid rgba(216,228,232,.94); border-radius:14px; padding:16px; margin:14px 0 16px; }
  .flow-node { position:relative; text-align:center; background:rgba(255,255,255,.76); border:1px solid rgba(220,232,240,.95); border-radius:12px; padding:14px 10px; min-height:142px; display:flex; flex-direction:column; align-items:center; justify-content:flex-start; }
  .flow-circle { width:42px; height:42px; border-radius:999px; display:flex; align-items:center; justify-content:center; background:linear-gradient(135deg,#eaf2f5,#fff1e7); color:#2a5a6a; font-weight:860; font-size:15px; margin-bottom:9px; box-shadow:0 10px 20px rgba(42,90,106,.10); }
  .flow-title { color:#0f1f2e; font-weight:840; font-size:15px; margin-bottom:6px; }
  .flow-sub { color:#4a5c6a; font-size:13px; line-height:1.45; }
  .flow-arrow { display:flex; align-items:center; justify-content:center; color:#2a5a6a; font-size:28px; font-weight:900; margin:0 -8px; pointer-events:none; }
  .visual-flow .flow-arrow { display:none; }
  @media (min-width: 1100px) { .visual-flow { grid-template-columns: minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr); } .visual-flow .flow-arrow { display:flex; } }
  .blueprint-card { background:linear-gradient(180deg,#ffffff,#f8fbfc); border:1px solid #e0eaee; border-radius:12px; padding:18px; }
  .blueprint-head { display:flex; align-items:flex-start; justify-content:space-between; gap:16px; margin-bottom:14px; }
  .blueprint-head h3 { margin:0; color:#0f1f2e; font-size:22px; font-weight:880; }
  .status-pill { display:inline-flex; align-items:center; min-height:28px; padding:6px 10px; border-radius:999px; background:#eef5f8; color:#3a5a6a; font-size:12px; font-weight:820; white-space:nowrap; }
  .blueprint-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; }
  .blueprint-item { border:1px solid #e0eaee; border-radius:10px; padding:13px; background:#fff; min-height:126px; }
  .blueprint-item span { display:block; color:#5a6d78; font-size:11px; font-weight:820; text-transform:uppercase; margin-bottom:6px; }
  .blueprint-item strong { display:block; color:#0f1f2e; font-size:15px; line-height:1.35; margin-bottom:8px; }
  .blueprint-item p { margin:0; color:#4a5c6a; font-size:13px; line-height:1.5; }
  .fit-board { display:grid; grid-template-columns:1fr; gap:10px; }
  .fit-card { border:1px solid #e0eaee; border-left:4px solid #6a9a8a; border-radius:10px; padding:14px 15px; background:#fff; }
  .fit-card span { color:#5a6d78; font-size:12px; font-weight:820; }
  .fit-card h4 { margin:5px 0 6px; color:#0f1f2e; font-size:16px; font-weight:880; }
  .fit-card p { margin:0; color:#4a5c6a; font-size:13px; line-height:1.5; }
  .fit-good { border-left-color:#3a7a6a; }
  .fit-mid { border-left-color:#c68a4a; }
  .fit-bad { border-left-color:#b85a4a; }
  .deliverable-strip { display:grid; grid-template-columns:1fr 1fr; gap:12px; margin-top:16px; }
  .deliverable-strip > div { border:1px solid #e0eaee; border-radius:10px; padding:13px 14px; background:#fbfcfd; }
  .deliverable-strip strong { display:block; color:#0f1f2e; font-size:14px; margin-bottom:5px; }
  .deliverable-strip span { color:#4a5c6a; font-size:13px; line-height:1.45; }
  .download-console { background:#fff; border:1px solid #d8e4e8; border-radius:12px; padding:18px; }
  .download-console-main { display:flex; align-items:flex-start; justify-content:space-between; gap:16px; margin-bottom:15px; }
  .download-title { color:#0f1f2e; font-size:22px; font-weight:880; line-height:1.25; }
  .download-sub { color:#4a5c6a; font-size:13px; line-height:1.45; margin-top:6px; }
  .download-actions { display:flex; gap:8px; flex-wrap:wrap; justify-content:flex-end; }
  .package-brief { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; margin-bottom:14px; }
  .brief-item { background:#f8fbfc; border:1px solid #e0eaee; border-radius:10px; padding:12px; min-height:84px; }
  .brief-item span { display:block; color:#5a6d78; font-size:11px; font-weight:820; text-transform:uppercase; margin-bottom:6px; }
  .brief-item strong { color:#0f1f2e; font-size:13px; line-height:1.4; }
  .download-steps { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .download-step { border:1px solid #e0eaee; border-radius:10px; padding:12px; background:#fff; display:flex; gap:10px; align-items:flex-start; }
  .download-step.active { border-color:#c8d8d4; background:#f0f7f5; }
  .download-step span { display:inline-flex; align-items:center; justify-content:center; min-width:30px; height:30px; border-radius:8px; background:#2a5a6a; color:#fff; font-size:12px; font-weight:850; }
  .download-step strong { color:#0f1f2e; font-size:14px; }
  .download-step p { margin:4px 0 0; color:#4a5c6a; font-size:12px; line-height:1.45; }
  .file-rec-grid { display:grid; grid-template-columns: repeat(3,minmax(0,1fr)); gap:14px; margin-top:14px; }
  .file-rec-card { background:#fff; border:1px solid #d8e4e8; border-radius:12px; padding:15px; min-height:190px; box-shadow:0 12px 26px rgba(70,100,120,.06); }
  .file-rec-top { display:flex; justify-content:space-between; gap:10px; align-items:center; margin-bottom:8px; }
  .file-rec-module, .file-rec-pos { font-size:11px; font-weight:820; color:#3a6b5a; background:#e8f4f0; border-radius:999px; padding:4px 8px; }
  .file-rec-card h4 { margin:8px 0; color:#0f1f2e; font-weight:850; font-size:16px; }
  .file-rec-card p, .file-rec-vars { color:#4a5c6a; line-height:1.55; font-size:13px; }
  .file-rec-actions { display:flex; gap:8px; flex-wrap:wrap; margin-top:10px; }
  .code-panel { border:1px solid #d8e4e8; border-radius:8px; overflow:hidden; margin:14px 0; background:#0f172a; }
  .code-head { background:#1f2937; color:#fff; padding:11px 14px; font-weight:760; font-size:13px; }
  .code-panel pre { margin:0; padding:16px; color:#e5eef8; background:#0f172a; border:0; border-radius:0; white-space:pre-wrap; font-size:12px; line-height:1.75; max-height:500px; overflow:auto; }
  .detail-panel { border:1px solid rgba(216,228,232,.92); background:rgba(255,255,255,.66); border-radius:14px; padding:0; margin-top:14px; overflow:hidden; box-shadow:0 14px 32px rgba(70,100,120,.06); }
  .detail-panel summary { cursor:pointer; padding:17px 18px; font-size:17px; font-weight:880; color:#1f2a35; background:linear-gradient(135deg,rgba(247,251,252,.86),rgba(255,250,246,.78)); }
  .detail-panel summary:hover { color:#2a5a6a; }
  .detail-body { padding:18px; }
  .governance-strip { display:flex; align-items:center; justify-content:space-between; gap:14px; background:#ffffff; border:1px solid #dfe9e5; border-radius:12px; padding:12px 16px; margin:0 0 12px; color:#43565c; box-shadow:0 10px 26px rgba(34,64,58,.05); }
  .learning-rail { background: rgba(255,255,255,0.74); backdrop-filter: blur(16px); border:1px solid rgba(230,239,236,.86); border-radius:16px; padding: 12px; margin-bottom:18px; display:grid; grid-template-columns: repeat(5,minmax(0,1fr)); gap:8px; box-shadow:0 10px 26px rgba(119,145,137,0.06); }
  .path-card { position:relative; background:rgba(255,255,255,.58); border:1px solid rgba(231,239,236,.88); border-radius:12px; padding:14px 14px 13px; min-height:92px; transition: transform .18s ease, box-shadow .18s ease; }
  .path-card:hover { transform: translateY(-2px); box-shadow:0 14px 28px rgba(98,126,118,.10); }
  .path-step { display:inline-flex; align-items:center; justify-content:center; width:32px; height:32px; border-radius:999px; background:#edf7f3; color:#5c7f76; font-weight:850; margin-bottom:8px; font-size:12px; }
  .path-title { font-weight:850; color:#0f2533; font-size:16px; margin-bottom:4px; }
  .path-text { color:#65767c; font-size:13px; line-height:1.45; }
  @media (max-width: 980px) { .hero, .home-main, .executive-grid { grid-template-columns:1fr; } .learning-rail, .route-steps, .file-rec-grid, .metric-grid, .gate-grid, .blueprint-grid, .deliverable-strip, .package-brief, .download-steps, .download-row, .visual-flow, .figure-grid, .figure-grid.three, .writing-grid { grid-template-columns:1fr; } .download-console-main { flex-direction:column; align-items:flex-start; } .download-actions { justify-content:flex-start; } .hero-title { font-size:30px; } }
"))

exposure_choices <- c("AKI（KDIGO 肌酐）" = "aki", "SOFA 评分" = "sofa", "乳酸" = "lactate", "肌酐" = "creatinine", "机械通气" = "mv", "血管活性药物" = "vasopressor", "WBC" = "wbc", "血小板" = "platelet")
outcome_choices <- c("ICU 死亡" = "icu_death", "院内死亡" = "hosp_death", "28 天死亡" = "death_28d", "90 天死亡" = "death_90d")

study_blueprint_panel <- function() {
  div(class = "blueprint-card",
    div(class = "blueprint-head", div(div(class = "eyebrow", "STUDY BLUEPRINT"), h3("MIMIC 研究设计确认")), span(class = "status-pill", "ICU Cohort")),
    div(class = "blueprint-grid",
      div(class = "blueprint-item", span("Population"), strong("ICU 成年患者（>=18 岁）"), p("MIMIC-IV 定位院内重症场景，不涵盖门诊或社区人群。")),
      div(class = "blueprint-item", span("Exposure"), strong("AKI / SOFA / 乳酸 / 机械通气 / 血管活性药物"), p("暴露需在 ICU 期间可稳定识别，建议优先选择实验室或操作记录。")),
      div(class = "blueprint-item", span("Outcome"), strong("ICU 死亡 / 院内死亡 / 28-90 天死亡 / 脱机失败"), p("结局建议具有明确时间锚点和判断标准。")),
      div(class = "blueprint-item", span("Time"), strong("入 ICU 为 Index 时间"), p("回顾性队列；注意基线时间窗（入 ICU 前 vs ICU 期间）和治疗时程。"))))
}

study_fit_panel <- function() {
  div(class = "fit-board",
    div(class = "fit-card fit-good", span("优先选题"), h4("AKI / 脓毒症 / 器官评分与预后"), p("暴露与结局都能在 ICU 数据中稳定识别，变量丰富。")),
    div(class = "fit-card fit-mid", span("谨慎选题"), h4("预测模型 / 早期预警 / 复杂中介"), p("需要外部验证、时间窗口严格对齐和透明报告。")),
    div(class = "fit-card fit-bad", span("不建议"), h4("社区流行病学 / 药物疗效 RCT / 手术比较"), p("MIMIC 不是临床试验或社区队列；治疗选择偏倚大。")))
}

deliverable_panel <- function() {
  div(class = "deliverable-strip",
    div(strong("交付路径"), span("上传数据 -> 清洗质控 -> Table 1 -> 暴露分布 -> 模型表 -> RCS / 森林图 -> 论文骨架")),
    div(strong("审稿口径"), span("写清 MIMIC 版本、时间窗、变量定义、缺失处理和合并症编码。")))
}

download_plan_panel <- function(topic) {
  manifest <- mimic_download_manifest(topic)
  pick <- function(key) { val <- manifest$value[manifest$item == key]; if (length(val) == 0 || is.na(val[[1]])) "" else val[[1]] }
  div(class = "download-console",
    div(class = "download-console-main",
      div(div(class = "eyebrow", "DATA PACKAGE"), div(class = "download-title", "MIMIC-IV 官方数据包配置"), div(class = "download-sub", "先完成 PhysioNet 授权与 CITI 培训，再导出本地文件并上传分析。")),
      div(class = "download-actions",
        tags$a("PhysioNet MIMIC", href = mimic_data_url(), target = "_blank", class = "mini-link"),
        tags$a("CITI 培训", href = "https://about.citiprogram.org/", target = "_blank", class = "mini-link"))),
    div(class = "package-brief",
      div(class = "brief-item", span("数据源"), strong(pick("官方入口"))),
      div(class = "brief-item", span("数据库"), strong(pick("数据库"))),
      div(class = "brief-item", span("版本"), strong(pick("版本"))),
      div(class = "brief-item", span("格式"), strong(pick("导出格式")))),
    div(class = "download-steps",
      div(class = "download-step active", span("01"), div(strong("注册与授权"), p("机构邮箱注册 PhysioNet，完成 CITI 数据使用培训。"))),
      div(class = "download-step", span("02"), div(strong("下载数据"), p("按核心表下载 CSV 或 parquet；大表建议分块。"))),
      div(class = "download-step", span("03"), div(strong("保留字典"), p("同步保存 MIMIC 官方字典、itemid 和 ICD 编码映射。"))),
      div(class = "download-step", span("04"), div(strong("上传分析"), p("CSV 进入清洗流程；按 stay_id / hadm_id / subject_id 合并。")))))
}

visual_flow <- function(items) {
  children <- list()
  for (i in seq_along(items)) {
    item <- items[[i]]
    children <- c(children, list(div(class = "flow-node", div(class = "flow-circle", item$num), div(class = "flow-title", item$title), div(class = "flow-sub", item$sub))))
    if (i < length(items)) children <- c(children, list(div(class = "flow-arrow", "→")))
  }
  do.call(div, c(list(class = "visual-flow"), children))
}

action_card <- function(title, text, badge = NULL, tone = "mint") {
  div(class = paste("action-card-lite", tone), if (!is.null(badge)) div(class = "action-badge", badge), h4(title), p(text))
}

learning_rail <- function() {
  cards <- mimic_route_cards()
  div(class = "learning-rail", lapply(seq_len(nrow(cards)), function(i) { x <- cards[i, ]; path_card(x$step, x$title, x$text) }))
}

ui <- fluidPage(
  tags$head(tags$title("MIMIC 重症数据库研究台"), style_block,
    tags$script(HTML("Shiny.addCustomMessageHandler('clearFileInput', function(id) { var root = document.getElementById(id); if (!root) return; var file = root.querySelector('input[type=\"file\"]'); if (file) { file.value = ''; file.dispatchEvent(new Event('change', { bubbles: true })); } var progress = root.querySelector('.progress'); if (progress) progress.style.display = 'none'; var name = root.querySelector('.form-control'); if (name && name.value !== undefined) name.value = ''; });"))),
  div(class = "app-shell",
    div(class = "hero",
      div(div(class = "hero-kicker", "MIMIC RESEARCH OPERATIONS"), div(class = "hero-title", "MIMIC 重症数据库研究台"), div(class = "hero-subtitle", "面向 ICU 队列的数据准备、清洗、分析、图表交付与论文写作。"),
        div(class = "hero-actions",
          hero_action("jump_download", "配置数据包", "PhysioNet 路线", "primary"),
          hero_action("jump_upload", "上传分析", "CSV 直接上传", "secondary"),
          hero_action("jump_results", "查看交付物", "Table 1 + Figure + Model", "secondary"))),
      div(class = "hero-stats",
        div(class = "hero-stat", div(class = "num", "2008-"), div(class = "label", "时间跨度")),
        div(class = "hero-stat", div(class = "num", "6+"), div(class = "label", "核心数据表")),
        div(class = "hero-stat", div(class = "num", "8"), div(class = "label", "publication figures")),
        div(class = "hero-stat", div(class = "num", "1"), div(class = "label", "analysis pipeline")))),
    div(class = "governance-strip", strong("Data governance"), span("仅处理用户本地合规数据；不得尝试去识别患者身份。MIMIC 使用以 PhysioNet 数据使用协议和机构伦理为准。")),
    learning_rail(),
    tabsetPanel(id = "main_tab", type = "pills",
      tabPanel("STEP 01 研究设计",
        div(class = "soft-card executive-card",
          section_head("STEP 01", "研究设计控制台", "确认人群、暴露、结局与时间窗，确保 MIMIC 问题可被数据支撑。"),
          div(class = "executive-grid", study_blueprint_panel(), div(study_fit_panel(), deliverable_panel())),
          tip_box("核心差异", HTML("MIMIC 是<strong>院内 ICU 回顾性队列</strong>，不是横断面调查。时间窗、治疗选择和缺失模式都与 NHANES 不同。写 Methods 时要明确 index time 和 look-back window。"), "warning"))),
      tabPanel("STEP 02 数据下载",
        div(class = "soft-card",
          section_head("STEP 02", "下载数据", "先完成 PhysioNet 授权，再保存 CSV/parquet 数据"),
          fluidRow(
            column(4,
              div(class = "soft-card card-input",
                div(class = "section-title", "推荐路线"),
                selectInput("download_goal", "分析路线", choices = stats::setNames(mimic_topic_catalog()$topic, mimic_topic_catalog()$title), selected = "aki_mortality", selectize = FALSE),
                div(class = "tip-box success compact-tip", HTML("<strong>建议先跑 AKI 与 ICU 死亡。</strong><br>变量丰富、差异清楚，图表能完整生成。"))),
              div(class = "soft-card card-note",
                div(class = "section-title", "辅助文件"),
                resource_button("download_manifest", "下载清单 CSV"),
                resource_button("download_example_csv", "练习数据 CSV"),
                resource_button("download_itemid_table", "ItemID 速查 CSV"))),
            column(8,
              div(class = "workspace-tabs",
                tabsetPanel(type = "pills",
                  tabPanel("数据包",
                    uiOutput("download_plan_ui")),
                  tabPanel("核心表",
                    div(class = "figure-grid",
                      div(class = "table-card",
                        div(class = "analysis-section-head", h4("MIMIC 核心表"), span("merge keys")),
                        div(class = "table-scroll", simple_table_ui(utils::head(mimic_core_tables(), 8)))),
                      div(class = "table-card",
                        div(class = "analysis-section-head", h4("常用 ItemID"), span("labs / vitals")),
                        div(class = "table-scroll", simple_table_ui(utils::head(mimic_common_itemids(), 10)))))),
                  tabPanel("换题路线",
                    div(class = "compact-card",
                      div(class = "tip-box info", "变量先看官方字典，数据用 CSV/parquet。先锁定结局和 index time，再下载暴露、协变量和合并症表。"),
                      div(class = "action-grid-lite",
                        action_card("1. 看字典", "确认变量名、itemid、编码和缺失。"),
                        action_card("2. 下 CSV", "核心表按需下载，大表建议 parquet。"),
                        action_card("3. 用 ID 合并", "按 stay_id / hadm_id / subject_id 合并。"),
                        action_card("4. 留口径", "把时间窗、单位和排除规则写进 Methods。")))))))))),
      tabPanel("STEP 03 数据预处理",
        div(class = "soft-card",
          section_head("STEP 03", "清洗分析", "上传文件，确认变量，再看质控"),
          tip_box("怎么用", HTML("把核心表一起上传。缺文件时，页面会直接提示。推荐先使用<strong>演示数据</strong>跑通流程。"), "info"),
          fluidRow(
            column(4,
              div(class = "soft-card card-input",
                div(class = "section-title", "数据来源"),
                radioButtons("data_source", NULL, choices = c("演示数据" = "demo", "上传文件" = "upload"), selected = "demo"),
                conditionalPanel("input.data_source == 'upload'",
                  fileInput("user_file", "上传 CSV（可多个）", accept = c(".csv", ".txt", ".gz"), multiple = TRUE, buttonLabel = "选择文件", placeholder = "未选择文件")),
                actionButton("cancel_upload", "取消上传", class = "btn secondary-btn cancel-btn"),
                uiOutput("upload_status_ui"),
                div(class = "tip-box info", "推荐路线会直接匹配；自己的题可在弹窗里改变量。"),
                tags$details(class = "detail-panel compact-options", tags$summary("可选：指定研究问题"),
                  div(class = "detail-body",
                    selectInput("exposure_type", "暴露", choices = exposure_choices, selected = "lactate", selectize = FALSE),
                    selectInput("outcome_type", "结局", choices = outcome_choices, selected = "icu_death", selectize = FALSE))),
                actionButton("run_analysis", "确认变量 / 生成分析集", class = "btn calc-btn"),
                uiOutput("merged_download_ui")),
              div(class = "soft-card card-note",
                div(class = "section-title", "识别结果"),
                uiOutput("auto_mapping_ui"))),
            column(8,
              uiOutput("data_error_ui"),
              div(class = "workspace-tabs",
                tabsetPanel(type = "pills",
                  tabPanel("流程",
                    visual_flow(list(
                      list(num = "UP", title = "上传", sub = "CSV/parquet"),
                      list(num = "ID", title = "识别", sub = "表 / 变量"),
                      list(num = "CK", title = "确认", sub = "暴露/结局"),
                      list(num = "MG", title = "合并", sub = "stay_id"),
                      list(num = "CSV", title = "下载", sub = "合并数据"),
                      list(num = "OK", title = "分析", sub = "图表报告"))),
                    div(class = "writing-grid",
                      action_card("自动识别", "根据列名识别 subject_id、hadm_id、stay_id、暴露和结局。", "Map"),
                      action_card("一键合并", "上传多个核心表后按 ID 自动合并为分析集。", "Merge"),
                      action_card("直接出图", "确认变量后生成 Table 1、模型、图谱和报告。", "Run"))),
                  tabPanel("文件与变量",
                    div(class = "figure-grid",
                      div(class = "table-card",
                        div(class = "analysis-section-head", h4("文件识别"), span("inventory")),
                        uiOutput("file_inventory_ui")),
                      div(class = "table-card",
                        div(class = "analysis-section-head", h4("变量角色"), span("auto mapping")),
                        uiOutput("role_summary_ui")))),
                  tabPanel("质控",
                    div(class = "analysis-section",
                      div(class = "analysis-section-head", h4("质控概览"), span("sample / missing / endpoint")),
                      uiOutput("quality_metrics"))),
                  tabPanel("清洗报告",
                    uiOutput("cleaning_report_ui")))))))),
      tabPanel("STEP 04 质控与分析",
        div(class = "soft-card",
          section_head("STEP 04", "质控与分析", "先看总览，再看表格、模型、图形和报告"),
          div(class = "result-dock",
            div(class = "result-intro",
              div(div(class = "section-title", "结果区"), p("确认变量后，质控、表格、模型和图表会集中放在这里。")),
              span(class = "result-order", "总览 -> 表格 -> 模型 -> 图形 -> 报告")),
            uiOutput("analysis_workspace_ui")))),
      tabPanel("STEP 05 论文撰写",
        div(class = "soft-card",
          section_head("STEP 05", "论文写作", "把结果写成审稿人看得懂的结构"),
          div(class = "row horizontal-workbench",
            column(4,
              div(class = "side-stack",
                div(class = "soft-card card-input",
                  div(class = "section-title", "下载交付物"),
                  resource_button("download_template", "论文模板 TXT"),
                  resource_button("download_checklist", "投稿清单 CSV"),
                  resource_button("download_analysis_code", "分析代码 R")),
                div(class = "soft-card card-note",
                  div(class = "section-title", "写作口径"),
                  action_card("主线", "ICU 人群中，暴露是否关联结局。", "Story"),
                  action_card("方法", "MIMIC 版本、时间窗、变量定义写清楚。", "Methods"),
                  action_card("结论", "写关联和稳健性，强调选择偏倚。", "Caution")))),
            column(8,
              div(class = "workspace-tabs",
                tabsetPanel(type = "pills",
                  tabPanel("路径",
                    visual_flow(list(
                      list(num = "T", title = "题目", sub = "人群 + 暴露 + 结局"),
                      list(num = "A", title = "摘要", sub = "目的 / 方法 / 结果"),
                      list(num = "M", title = "方法", sub = "MIMIC + 时间窗 + 定义"),
                      list(num = "R", title = "结果", sub = "表 1 + 模型 + 图"),
                      list(num = "D", title = "讨论", sub = "机制 + 局限"),
                      list(num = "C", title = "自查", sub = "STROBE + 可复现"))),
                    div(class = "writing-grid",
                      action_card("题名", "人群、暴露、结局和研究设计一句话说清。", "Title"),
                      action_card("结果", "只写主结果、效应量、95%CI 和稳健性。", "Result"),
                      action_card("限制", "交代回顾性数据、残余混杂和外推边界。", "Limit"))),
                  tabPanel("摘要",
                    div(class = "template-card", uiOutput("abstract_template_ui"))),
                  tabPanel("Methods",
                    div(class = "template-card", uiOutput("methods_template_ui"))),
                  tabPanel("Results",
                    div(class = "template-card", uiOutput("results_template_ui"))),
                  tabPanel("Discussion",
                    div(class = "template-card", uiOutput("discussion_template_ui"))),
                  tabPanel("投稿自查",
                    div(class = "table-card",
                      div(class = "analysis-section-head", h4("STROBE / 可复现检查"), span("submission checklist")),
                      div(class = "table-scroll", tableOutput("submission_checklist_table")))))))))))))

server <- function(input, output, session) {
  analysis_state <- reactiveVal(NULL)
  upload_status <- reactiveVal(list(state = "idle", message = "未上传文件"))
  merged_data <- reactiveVal(NULL)
  demo_data <- reactiveVal(NULL)

  observeEvent(input$jump_download, { updateTabsetPanel(session, "main_tab", selected = "STEP 02 数据下载") }, ignoreInit = TRUE)
  observeEvent(input$jump_upload, { updateTabsetPanel(session, "main_tab", selected = "STEP 03 数据预处理") }, ignoreInit = TRUE)
  observeEvent(input$jump_results, { updateTabsetPanel(session, "main_tab", selected = "STEP 04 质控与分析") }, ignoreInit = TRUE)

  output$download_plan_ui <- renderUI({ download_plan_panel(input$download_goal %||% "aki_mortality") })

  output$upload_status_ui <- renderUI({
    st <- upload_status()
    cls <- switch(st$state, success = "success", idle = "idle", "idle")
    div(class = paste("upload-status", cls), st$message)
  })

  observeEvent(input$user_file, {
    files <- input$user_file
    if (is.null(files) || nrow(files) == 0) return()
    upload_status(list(state = "idle", message = "正在读取..."))
    tryCatch({
      file_list <- read_uploaded_files(files$datapath, files$name)
      merged <- merge_mimic_files(file_list)
      merged_data(merged)
      upload_status(list(state = "success", message = paste0("已上传并合并 ", length(file_list), " 个文件，共 ", nrow(merged), " 行，", ncol(merged), " 列。")))
    }, error = function(e) {
      upload_status(list(state = "idle", message = paste0("读取失败：", conditionMessage(e))))
    })
  })

  observeEvent(input$cancel_upload, {
    merged_data(NULL)
    analysis_state(NULL)
    upload_status(list(state = "idle", message = "已取消上传"))
    session$sendCustomMessage("clearFileInput", "user_file")
  })

  get_raw_data <- reactive({
    if (identical(input$data_source, "demo")) {
      if (is.null(demo_data())) demo_data(load_demo_mimic())
      return(demo_data())
    }
    merged_data()
  })

  output$file_inventory_ui <- renderUI({
    data <- get_raw_data()
    if (is.null(data)) return(empty_state("暂无文件", "请先上传数据或选择演示数据。"))
    df <- data.frame(文件 = "合并数据", 行数 = nrow(data), 列数 = ncol(data), stringsAsFactors = FALSE)
    simple_table_ui(df)
  })

  output$auto_mapping_ui <- renderUI({
    data <- get_raw_data()
    if (is.null(data)) return(div("请先上传或选择演示数据。"))
    mapping <- auto_detect_mimic_columns(data)
    found <- names(mapping)[vapply(mapping, nzchar, logical(1))]
    if (length(found) == 0) return(div("未识别到已知变量。"))
    div(class = "keyword-strip", lapply(found, function(k) span(class = "keyword-pill", paste0(k, " → ", mapping[[k]]))))
  })

  output$role_summary_ui <- renderUI({
    data <- get_raw_data()
    if (is.null(data)) return(empty_state("暂无数据", ""))
    mapping <- auto_detect_mimic_columns(data)
    exposure <- input$exposure_type %||% "lactate"
    outcome <- input$outcome_type %||% "icu_death"
    div(
      div(class = "tip-box success",
        div(class = "tip-title", "已识别变量"),
        div(class = "tip-body", paste("暴露：", exposure, "；结局：", outcome, "；共 ", ncol(data), " 列。"))))
  })

  output$quality_metrics <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(empty_state("尚未运行分析", "点击左侧按钮生成分析集。"))
    clean <- result$clean
    div(class = "metric-grid",
      metric_card("原始样本", fmt_int(clean$raw_n)),
      metric_card("成人样本", fmt_int(clean$adult_n)),
      metric_card("分析样本", fmt_int(clean$analysis_n)),
      metric_card("暴露比例", fmt_pct(mean(clean$exposure_value == 1, na.rm = TRUE))))
  })

  output$cleaning_report_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    clean <- result$clean
    div(class = "soft-card",
      div(class = "section-title", "清洗摘要"),
      div(class = "tip-box info",
        div(class = "tip-title", paste("分析集：N =", fmt_int(clean$analysis_n))),
        div(class = "tip-body", paste("暴露：", clean$exposure_label, "；结局：", clean$outcome_label))))
  })

  observeEvent(input$run_analysis, {
    data <- get_raw_data()
    if (is.null(data)) {
      showNotification("请先上传数据或选择演示数据", type = "warning")
      return()
    }
    mapping <- auto_detect_mimic_columns(data)
    exposure <- input$exposure_type %||% "lactate"
    outcome <- input$outcome_type %||% "icu_death"
    tryCatch({
      result <- analyze_mimic(data, mapping, exposure, outcome, min_age = 18)
      analysis_state(result)
      showNotification("分析完成", type = "message")
    }, error = function(e) {
      showNotification(paste("分析失败：", conditionMessage(e)), type = "error")
    })
  })

  output$analysis_workspace_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(empty_state("暂无结果", "请先上传数据并运行分析。"))
    div(class = "analysis-workspace",
      div(class = "download-row compact-result-downloads",
        downloadButton("download_clean_data", "清洗后数据 CSV", class = "download-btn"),
        downloadButton("download_clean_report", "清洗报告 TXT", class = "download-btn"),
        downloadButton("download_analysis_report", "分析报告 TXT", class = "download-btn")),
      tabsetPanel(id = "analysis_tab", type = "pills",
        tabPanel("总览",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("样本质控"), span("cohort / exclusions / endpoint")),
            div(class = "metric-grid",
              metric_card("原始样本", fmt_int(result$clean$raw_n), "imported"),
              metric_card("成人样本", fmt_int(result$clean$adult_n), "age rule"),
              metric_card("分析样本", fmt_int(result$clean$analysis_n), "complete key fields"),
              metric_card("缺失排除", fmt_int(result$clean$missing_n), result$clean$outcome_label))),
          div(class = "figure-grid",
            figure_panel("Figure 1. 样本流程", "from upload to analysis set", "flow_plot", "520px", "download_flow", "下载 Figure 1 PNG", "flow_table_output", wide = TRUE),
            figure_panel("变量完整性", "missingness profile", "missingness_plot", "440px", "download_missingness", "下载完整性图 PNG"),
            figure_panel("事件负担", "clinical strata", "event_burden_plot", "440px", "download_event_burden", "下载事件负担图 PNG", "event_burden_table_output"))),
        tabPanel("Table 1",
          div(class = "figure-grid",
            table_panel("基线特征", "by exposure group", "table1_output", "download_table1", "下载 Table 1 CSV"),
            table_panel("模型结果表", "OR and 95% CI", "model_table_output", "download_model_table", "下载模型结果 CSV"))),
        tabPanel("模型",
          div(class = "figure-grid",
            figure_panel("模型阶梯", "crude / demographic / adjusted", "model_ladder_plot", "460px", "download_model_plot", "下载模型阶梯图 PNG"),
            figure_panel("RCS 曲线", "non-linear pattern", "rcs_plot", "460px", "download_rcs", "下载 RCS PNG"),
            figure_panel("亚组森林图", "subgroup consistency", "forest_plot", "560px", "download_forest", "下载森林图 PNG", "forest_table_output"),
            figure_panel("敏感性分析", "robustness", "sensitivity_plot", "460px", "download_sensitivity", "下载敏感性图 PNG", "sensitivity_table_output"))),
        tabPanel("图谱",
          div(class = "figure-grid",
            figure_panel("暴露分布", "distribution by outcome", "exposure_dist_plot", "440px", "download_exposure_dist", "下载暴露分布图 PNG"),
            figure_panel("临床画像矩阵", "lab / vital / severity", "clinical_profile_plot", "560px", "download_clinical_profile", "下载临床画像 PNG"),
            figure_panel("器官支持与合并症", "support and comorbidity", "support_profile_plot", "520px", "download_support_profile", "下载器官支持图 PNG", "support_profile_table_output"),
            figure_panel("年龄-SOFA 风险梯度", "clinical risk surface", "severity_gradient_plot", "480px", "download_severity_gradient", "下载风险梯度图 PNG"),
            figure_panel("住院时长分布", "ICU / hospital LOS", "los_distribution_plot", "460px", "download_los_distribution", "下载住院时长图 PNG"),
            figure_panel("实验室相关矩阵", "biomarker map", "biomarker_correlation_plot", "560px", "download_biomarker_correlation", "下载相关矩阵 PNG"))),
        tabPanel("报告", uiOutput("report_ui"))))
  })

  safe_plot <- function(expr) {
    tryCatch({
      if (!plot_pkg_ready()) return(NULL)
      expr
    }, error = function(e) {
      grid::grid.newpage()
      grid::grid.text(paste("绘图失败：", conditionMessage(e)), gp = grid::gpar(col = "#8f1f1f", fontsize = 14))
    })
  }

  output$table1_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$table1
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$model_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$model$table
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$sensitivity_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$sensitivity
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$flow_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$flow
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$event_burden_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$event_burden
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$support_profile_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$support_profile
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$forest_table_output <- renderTable({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    result$forest
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  output$flow_plot <- renderPlot({ safe_plot(draw_flow_plot(analysis_state())) }, height = 620, res = 100, execOnResize = TRUE)
  output$exposure_dist_plot <- renderPlot({ safe_plot(draw_exposure_distribution_plot(analysis_state(), preview = TRUE)) }, height = 540, res = 100, execOnResize = TRUE)
  output$missingness_plot <- renderPlot({ safe_plot(draw_missingness_plot(analysis_state(), preview = TRUE)) }, height = 560, res = 100, execOnResize = TRUE)
  output$event_burden_plot <- renderPlot({ safe_plot(draw_event_burden_plot(analysis_state(), preview = TRUE)) }, height = 560, res = 100, execOnResize = TRUE)
  output$model_ladder_plot <- renderPlot({ safe_plot(draw_model_ladder_plot(analysis_state(), preview = TRUE)) }, height = 540, res = 100, execOnResize = TRUE)
  output$rcs_plot <- renderPlot({ safe_plot(draw_rcs_plot(analysis_state(), preview = TRUE)) }, height = 540, res = 100, execOnResize = TRUE)
  output$forest_plot <- renderPlot({ safe_plot(draw_forest_plot(analysis_state(), preview = TRUE)) }, height = 660, res = 100, execOnResize = TRUE)
  output$sensitivity_plot <- renderPlot({ safe_plot(draw_sensitivity_plot(analysis_state(), preview = TRUE)) }, height = 540, res = 100, execOnResize = TRUE)
  output$clinical_profile_plot <- renderPlot({ safe_plot(draw_clinical_profile_plot(analysis_state(), preview = TRUE)) }, height = 660, res = 100, execOnResize = TRUE)
  output$support_profile_plot <- renderPlot({ safe_plot(draw_support_profile_plot(analysis_state(), preview = TRUE)) }, height = 620, res = 100, execOnResize = TRUE)
  output$severity_gradient_plot <- renderPlot({ safe_plot(draw_severity_gradient_plot(analysis_state(), preview = TRUE)) }, height = 580, res = 100, execOnResize = TRUE)
  output$los_distribution_plot <- renderPlot({ safe_plot(draw_los_distribution_plot(analysis_state(), preview = TRUE)) }, height = 560, res = 100, execOnResize = TRUE)
  output$biomarker_correlation_plot <- renderPlot({ safe_plot(draw_biomarker_correlation_plot(analysis_state(), preview = TRUE)) }, height = 700, res = 100, execOnResize = TRUE)
  output$km_plot <- renderPlot({
    result <- analysis_state()
    if (is.null(result) || !requireNamespace("survival", quietly = TRUE) || !requireNamespace("survminer", quietly = TRUE)) {
      return(NULL)
    }
    tryCatch({
      df <- result$clean$analysis
      if (!all(c("icu_los_hours", "icu_death", "exposure_group") %in% names(df))) return(NULL)
      fit <- survival::survfit(survival::Surv(icu_los_hours / 24, icu_death) ~ exposure_group, data = df)
      survminer::ggsurvplot(fit, data = df, pval = TRUE, risk.table = TRUE, palette = c("#2F7775", "#D95F33"), xlab = "ICU LOS (days)", ylab = "Survival probability", ggtheme = publication_theme())$plot
    }, error = function(e) NULL)
  }, height = 420)

  output$report_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(NULL)
    div(
      template_card("方法说明", "Methods", result$method_note),
      template_card("结果解读", "Interpretation", result$interpretation),
      template_card("论文模板", "Paper", manuscript_text_lines(result)))
  })

  output$abstract_template_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(div("请先运行分析。"))
    div(class = "template-box", paste(as.character(result$paper$abstract), collapse = "\n"))
  })

  output$methods_template_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(div("请先运行分析。"))
    div(class = "template-box", paste(as.character(result$paper$methods), collapse = "\n"))
  })

  output$results_template_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(div("请先运行分析。"))
    div(class = "template-box", paste(as.character(result$paper$results), collapse = "\n"))
  })

  output$discussion_template_ui <- renderUI({
    result <- analysis_state()
    if (is.null(result)) return(div("请先运行分析。"))
    div(class = "template-box", paste(as.character(result$paper$discussion), collapse = "\n"))
  })

  output$submission_checklist_table <- compact_table(submission_checklist())

  output$download_manifest <- downloadHandler(filename = function() "mimic_download_manifest.csv", content = function(file) { write_csv_excel(mimic_download_manifest(input$download_goal %||% "aki_mortality"), file) })
  output$download_example_csv <- downloadHandler(filename = function() "mimic_example_data.csv", content = function(file) { write_csv_excel(load_demo_mimic(), file) })
  output$download_itemid_table <- downloadHandler(filename = function() "mimic_itemid.csv", content = function(file) { write_csv_excel(mimic_common_itemids(), file) })
  output$download_template <- downloadHandler(filename = function() "mimic_paper_template.txt", content = function(file) {
    result <- analysis_state()
    if (is.null(result)) { writeLines("请先运行分析。", file) } else { writeLines(manuscript_text_lines(result), file) }
  })
  output$download_checklist <- downloadHandler(filename = function() "mimic_submission_checklist.csv", content = function(file) { write_csv_excel(submission_checklist(), file) })
  output$download_analysis_code <- downloadHandler(filename = function() "mimic_analysis.R", content = function(file) { writeLines("# MIMIC analysis code template\nsource(file.path('R', 'data.R'), encoding = 'UTF-8')\nsource(file.path('R', 'analysis.R'), encoding = 'UTF-8')\n\n# 1. Load data\ndata <- read.csv('your_data.csv')\nmapping <- auto_detect_mimic_columns(data)\n\n# 2. Run analysis\nresult <- analyze_mimic(data, mapping, exposure_type = 'aki', outcome_type = 'icu_death')\n\n# 3. Outputs\nprint(result$table1)\nprint(result$model$table)\n", file) })

  output$download_clean_data <- downloadHandler(filename = function() "mimic_clean_analysis_ready.csv", content = function(file) { write_csv_excel(analysis_state()$clean$analysis, file) })
  output$download_clean_report <- downloadHandler(filename = function() "mimic_cleaning_report.txt", content = function(file) { writeLines(cleaning_report_lines(analysis_state()), file, useBytes = TRUE) })
  output$download_analysis_report <- downloadHandler(filename = function() "mimic_analysis_report.txt", content = function(file) { writeLines(analysis_report_lines(analysis_state()), file, useBytes = TRUE) })
  output$download_table1 <- downloadHandler(filename = function() "mimic_table1.csv", content = function(file) { write_csv_excel(analysis_state()$table1, file) })
  output$download_model_table <- downloadHandler(filename = function() "mimic_model_ladder.csv", content = function(file) { write_csv_excel(analysis_state()$model$table, file) })
  output$download_forest_table <- downloadHandler(filename = function() "mimic_subgroup_forest_table.csv", content = function(file) { write_csv_excel(analysis_state()$forest, file) })
  output$download_sensitivity_table <- downloadHandler(filename = function() "mimic_sensitivity_table.csv", content = function(file) { write_csv_excel(analysis_state()$sensitivity, file) })

  output$download_flow <- downloadHandler(filename = function() "mimic_cohort_flow.png", content = function(file) { open_plot_device(file, width = 3600, height = 2500, res = 360); draw_flow_plot(analysis_state()); dev.off() })
  output$download_missingness <- downloadHandler(filename = function() "mimic_variable_completeness.png", content = function(file) { open_plot_device(file, width = 3600, height = 2400, res = 360); draw_missingness_plot(analysis_state()); dev.off() })
  output$download_event_burden <- downloadHandler(filename = function() "mimic_event_burden.png", content = function(file) { open_plot_device(file, width = 3800, height = 2500, res = 360); draw_event_burden_plot(analysis_state()); dev.off() })
  output$download_exposure_dist <- downloadHandler(filename = function() "mimic_exposure_distribution.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_exposure_distribution_plot(analysis_state()); dev.off() })
  output$download_clinical_profile <- downloadHandler(filename = function() "mimic_clinical_profile_matrix.png", content = function(file) { open_plot_device(file, width = 3900, height = 2900, res = 360); draw_clinical_profile_plot(analysis_state()); dev.off() })
  output$download_support_profile <- downloadHandler(filename = function() "mimic_organ_support_profile.png", content = function(file) { open_plot_device(file, width = 3900, height = 2700, res = 360); draw_support_profile_plot(analysis_state()); dev.off() })
  output$download_severity_gradient <- downloadHandler(filename = function() "mimic_age_sofa_risk_gradient.png", content = function(file) { open_plot_device(file, width = 3900, height = 2400, res = 360); draw_severity_gradient_plot(analysis_state()); dev.off() })
  output$download_los_distribution <- downloadHandler(filename = function() "mimic_los_distribution.png", content = function(file) { open_plot_device(file, width = 3900, height = 2500, res = 360); draw_los_distribution_plot(analysis_state()); dev.off() })
  output$download_biomarker_correlation <- downloadHandler(filename = function() "mimic_biomarker_correlation.png", content = function(file) { open_plot_device(file, width = 3800, height = 3300, res = 360); draw_biomarker_correlation_plot(analysis_state()); dev.off() })
  output$download_model_plot <- downloadHandler(filename = function() "mimic_model_ladder.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_model_ladder_plot(analysis_state()); dev.off() })
  output$download_rcs <- downloadHandler(filename = function() "mimic_rcs_curve.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_rcs_plot(analysis_state()); dev.off() })
  output$download_forest <- downloadHandler(filename = function() "mimic_subgroup_forest.png", content = function(file) { open_plot_device(file, width = 3700, height = 2700, res = 360); draw_forest_plot(analysis_state()); dev.off() })
  output$download_sensitivity <- downloadHandler(filename = function() "mimic_sensitivity_forest.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_sensitivity_plot(analysis_state()); dev.off() })

  # Auto-run on startup with demo data
  shiny::observe({
    shiny::isolate({
      demo_data(load_demo_mimic())
      data <- demo_data()
      mapping <- auto_detect_mimic_columns(data)
      result <- analyze_mimic(data, mapping, "aki", "icu_death")
      analysis_state(result)
    })
  })
}

shinyApp(ui, server)
