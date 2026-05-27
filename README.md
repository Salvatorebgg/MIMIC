# MIMIC 重症数据库研究台

面向 MIMIC-IV ICU 队列研究的一键式工作台：定题、下载路径、上传合并、清洗质控、自动分析、出版级绘图、表格导出和论文写作模板。

## 当前主线

默认示例使用 AKI 与 ICU 死亡：

- 暴露：AKI（KDIGO 肌酐标准）
- 结局：ICU 死亡，也兼容院内死亡、28 天死亡、90 天死亡
- 模型：Table 1、三阶梯 Logistic 回归、RCS、亚组森林图、敏感性分析
- 图谱：样本流程、变量完整性、事件负担、暴露分布、临床画像矩阵、器官支持/合并症、年龄-SOFA 风险梯度、住院时长、实验室相关矩阵

## 目录

```text
MIMIC/
  app.R                 # Shiny 页面和交互
  DESCRIPTION           # 项目依赖描述
  R/
    data.R              # 示例数据、文件读取、下载清单、字段识别
    analysis.R          # 清洗、建模、绘图、报告、论文模板
  scripts/
    run_shiny.R         # 启动 Shiny
    run_pipeline.R      # 命令行一键导出全套结果
    launch_shiny.ps1    # Windows 启动脚本
  outputs/              # pipeline 生成的图表、表格和写作材料
  tests/
    smoke.R             # 冒烟测试
```

## 运行

```powershell
Rscript scripts/run_shiny.R 3842 127.0.0.1
```

打开：

```text
http://127.0.0.1:3842
```

## 一键导出

```powershell
Rscript scripts/run_pipeline.R
```

会在 `outputs/` 下生成清洗数据、Table 1、模型表、报告、论文草稿和 13 张 PNG 图。

## 测试

```powershell
Rscript tests/smoke.R
```

## 依赖

```r
install.packages(c("shiny", "htmltools", "ggplot2", "scales", "ragg"))
```

可选：`readxl` 用于 Excel 上传，`survival`/`survminer` 用于 KM 曲线扩展。
