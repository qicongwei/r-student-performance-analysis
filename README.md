# 学生成绩影响因素分析（R）

对 UCI Student Performance 数据集（数学课程，395 名学生、35 个变量）做一整套规范的统计分析：从描述性统计一路做到多元回归，每一步都出图、出表、出可复现的数值结果。

写成一份可以完整跑通的脚本，而不是零散的分析片段——因为统计报告最容易出的问题是「图很漂亮但说不出 p 值从哪来」。

## 分析链路

| 步骤 | 内容 | 产出 |
|---|---|---|
| 1 | 数据读取与清洗（`read.csv2`，分号分隔） | 清洗后数据框 |
| 2 | 缺失值与异常值检查 | `outlier_results.csv` |
| 3 | 探索性可视化（6 张单图 + 1 张拼图） | `fig_01` ~ `fig_06`、`fig_combined_exploratory.png` |
| 4 | 正态性检验（Shapiro-Wilk + QQ 图） | `normality_test_results.csv`、`fig_07` |
| 5 | 相关分析（Pearson / Spearman，含相关矩阵热图） | `correlation_test_results.csv`、`fig_08` |
| 6 | 卡方检验（类别变量独立性，含马赛克图） | `chisquare_results.csv`、`fig_09` |
| 7 | t 检验（单样本 / 独立样本 / 配对） | `ttest_results.csv` |
| 8 | 单因素方差分析（学习时间 4 组） | `anova_results.csv`、`fig_10` |
| 9 | 多元线性回归（含共线性诊断与残差诊断） | `regression_results.csv`、`fig_11`、`fig_12` |
| 10 | 汇总报告（纯文本，脱离 R 也能读） | `analysis_report_text.txt` |

共 13 张图、7 个结果 CSV。

## 主要结论

以下是脚本实际跑出来的数值，不是从文献里抄的：

**相关**
- G2 与 G3 高度相关（r ≈ 0.92，p < 0.001）——第二期成绩几乎决定了期末
- 历史挂科次数与 G3 负相关（r ≈ -0.36，p < 0.001）
- 每周学习时间与 G3 正相关（r ≈ 0.16，p < 0.01）
- 外出频率与 G3 弱负相关（r ≈ -0.13，p < 0.05）

**卡方**
- 学校类型 × 升学意愿：显著（p < 0.001）
- 母亲职业 × 升学意愿：显著（p < 0.05）

**t 检验**
- 平均分显著高于 10 分（单样本，p < 0.001）
- GP 校与 MS 校差异显著（独立样本，p < 0.05）
- G1 → G2 成绩显著提升（配对，p < 0.001）

**方差分析**
- 每周学习时间对成绩影响极显著（p < 0.001）
- 母亲职业边缘显著（p < 0.10）
- 通勤时间呈「越长越低」趋势

**多元回归**
- 调整后 R² = 83.4%
- 标准化系数排序：G2 > G1 > 历史挂科（负向最大）> 学习时间 > 升学意愿

需要说明的是：**Adj R² 高达 83.4% 并不值得兴奋**。G1、G2 本身就是同一门课的期中成绩，和期末 G3 共享大量未观测因素，把它们放进模型等于用「结果的部分信息」预测「结果」。真正有解释价值的是剔除 G1/G2 后的模型——那才是「什么因素值得干预」的答案。

## 运行

```r
# 在 RStudio 里：Session > Set Working Directory > To Source File Location
source("student_performance_analysis.R")
```

或命令行：

```bash
Rscript student_performance_analysis.R
```

依赖：`tidyverse`、`car`、`lmtest`、`ggplot2`、`corrplot`、`gridExtra`、`vcd`、`psych`。脚本会自动检测并安装缺失的包。

## 目录

```
├── student_performance_analysis.R   主脚本（约 730 行）
├── data/
│   ├── student-mat.csv              数学课程，395 条
│   ├── student-por.csv              葡萄牙语课程，649 条
│   ├── student.txt                  变量说明
│   ├── student-merge.R              UCI 官方的两表合并示例
│   └── student.zip                  原始压缩包
├── output/                          跑出来的图表与结果（已随仓库提供一份）
└── 分析报告.docx                     中文课程报告（封面学号与指导老师姓名已隐去）
```

## 数据来源与许可

数据来自 UCI Machine Learning Repository 的 [Student Performance Data Set](https://archive.ics.uci.edu/dataset/320/student+performance)（P. Cortez 与 A. Silva，2008），依 CC BY 4.0 分发。

引用：

> Cortez, P., & Silva, A. (2008). Using data mining to predict secondary school student performance. In *Proceedings of 5th FUture BUsiness TEChnology Conference (FUBUTEC 2008)*, pp. 5–12.

分析代码以 MIT 发布。
