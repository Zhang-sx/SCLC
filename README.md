# SCLC
SCLC code
# ===================== 加载必要的包 =====================
library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(broom)
library(ggplot2)
library(gridExtra)
library(grid)
library(tableone) # 添加tableone包用于基线表

# ===================== 数据准备 =====================
huaxi_data <- read_excel("C:/Users/张圣欣/Desktop/最终重新整合数据12.6.xlsx")

# ===================== 重新分析数据，确保正确的参考组 =====================
# 数据准备
huaxi_data$`PFS months` <- as.numeric(huaxi_data$`PFS months`)
huaxi_data$status_num <- ifelse(is.na(huaxi_data$status), 0, 1)

# 关键：正确设置因子水平和参考组
# 根据你的预期，TRT应该是保护因素，所以我们应该以Non-TRT为参考组
# 这意味着HR < 1表示TRT组的风险低于Non-TRT组
huaxi_data$TRT <- factor(huaxi_data$`TRT`,
                                     levels = c(2, 1),  # Here we change the order of levels
                                     labels = c("Non-TRT", "TRT"))


huaxi_data$TRT <- factor(huaxi_data$`cTRT_30cGy`,
                         levels = c(1, 2),  # Here we change the order of levels
                         labels = c("≤30Gy", "> 30Gy"))


huaxi_data$TRT <- factor(huaxi_data$`cTRT_initial_cycle`,
                         levels = c(2, 1),  # Here we change the order of levels
                         labels = c(">4C", "≤ 4C"))



analysis_data <- huaxi_data %>%
  filter(!is.na(`PFS months`), 
         !is.na(TRT),
         !is.na(status_num))

# 创建生存对象
surv_obj <- Surv(time = analysis_data$`PFS months`, 
                 event = analysis_data$status_num)

# ===================== 重新进行单因素Cox回归 =====================
univ_cox <- coxph(surv_obj ~ TRT, data = analysis_data)
univ_summary <- summary(univ_cox)

# 提取结果
univ_hr <- exp(coef(univ_cox))
univ_ci <- exp(confint(univ_cox))
univ_p <- univ_summary$coefficients[,"Pr(>|z|)"]

# 检查参考组
cat("参考组:", levels(analysis_data$TRT)[1], "\n")
cat("HR表示:", levels(analysis_data$TRT)[2], "vs", 
    levels(analysis_data$TRT)[1], "\n")

univ_results <- data.frame(
  Comparison = paste(levels(analysis_data$TRT)[2], "vs", 
                     levels(analysis_data$TRT)[1]),
  HR = round(univ_hr, 3),
  CI_lower = round(univ_ci[1], 3),
  CI_upper = round(univ_ci[2], 3),
  P_value = ifelse(univ_p < 0.001, "<0.001", 
                   format(round(univ_p, 3), nsmall = 3)),
  stringsAsFactors = FALSE
)

cat("\n=== 单因素 Cox 回归分析结果 ===\n")
print(univ_results)


# 格式化单因素分析结果字符串
univ_formatted <- sprintf("%.2f (%.2f-%.2f)", 
                          univ_results$HR, 
                          univ_results$CI_lower, 
                          univ_results$CI_upper)

# 创建最终的单因素分析结果
univ_final <- data.frame(
  Comparison = univ_results$Comparison,
  HR_95CI = univ_formatted,
  P_value = univ_results$P_value,
  stringsAsFactors = FALSE
)

cat("\n=== 单因素 Cox 回归分析结果（格式化） ===\n")
print(univ_final)
cat("\n格式: HR (95%CI) =", univ_formatted, ", P =", univ_results$P_value, "\n")





# 去除缺失值
analysis_data <- huaxi_data %>%
  filter(!is.na(`PFS months`), 
         !is.na(TRT))

# ===================== 生存分析 =====================
# 创建生存对象
surv_obj <- Surv(time = analysis_data$`PFS months`, 
                 event = analysis_data$status_num)

# 创建生存对象
surv_obj <- Surv(time = analysis_data$`OS months`, 
                 event = analysis_data$status_OS)

# 计算生存曲线
km_fit <- survfit(surv_obj ~ TRT, data = analysis_data)


# 1. Log-rank检验
survdiff_result <- survdiff(surv_obj ~ TRT, data = analysis_data)
pval <- 1 - pchisq(survdiff_result$chisq, length(survdiff_result$n) - 1)
pval_text <- ifelse(pval < 0.001, "P < 0.001", 
                    paste("P =", format(round(pval, 3), nsmall = 3)))

# 2. 中位生存时间
median_survival <- surv_median(km_fit)
cat("\n中位生存时间（月）:\n")
print(median_survival)


# ===================== 重新进行多因素Cox回归 =====================
# 创建其他临床变量（根据你的实际列名调整）
# 假设你的数据中有以下列，如果没有请调整

# 创建年龄分组（如果原始数据中没有）
# 创建年龄分组（如果原始数据中没有）



# 创建年龄分组（如果原始数据中没有）
if (!"Age_group" %in% colnames(analysis_data)) {
  analysis_data$Age_group <- factor(analysis_data$Age, 
                                    levels = c(1, 2, 3),
                                    labels = c("45-60", "60-75", "75+"))
}

# 创建性别变量（如果原始数据中没有）
if (!"Sex_factor" %in% colnames(analysis_data)) {
  analysis_data$Sex_factor <- factor(analysis_data$Sex,
                                     levels = c(0, 1),
                                     labels = c("Male", "Female"))
}


if (!"Smoking_factor" %in% colnames(analysis_data)) {
  analysis_data$Smoking_factor <- factor(analysis_data$Smoking,
                                         levels = c(0, 1),
                                         labels = c("No smoking", "smoking"))
}

if (!"drinking_factor" %in% colnames(analysis_data)) {
  analysis_data$drinking_factor <- factor(analysis_data$drinking,
                                          levels = c(0, 1),
                                          labels = c("No drinking", "drinking"))
}



if (!"Family_factor" %in% colnames(analysis_data)) {
  analysis_data$Family_factor <- factor(analysis_data$Family,
                                        levels = c(0, 1),
                                        labels = c("No family history", "family history"))
}


if (!"BMI_factor" %in% colnames(analysis_data)) {
  analysis_data$BMI_factor <- factor(analysis_data$BMI,
                                     levels = c(0, 1),
                                     labels = c("BMI <25", "BMI≥25"))
}



if (!"T_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$T_stage_factor <- factor(analysis_data$T_stage,
                                         levels = c(0, 1),
                                         labels = c("T1-T2", "T3-T4"))
}


if (!"N_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$N_stage_factor <- factor(analysis_data$N_stage,
                                         levels = c(0, 1),
                                         labels = c("N1-N2", "N3-N4"))
}



if (!"M_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$M_stage_factor <- factor(analysis_data$M_stage,
                                         levels = c(0, 1),
                                         labels = c("M0", "M1"))
}

# 创建PS评分变量（如果原始数据中没有）
if (!"PS_factor" %in% colnames(analysis_data)) {
  analysis_data$PS_factor <- factor(analysis_data$PS,
                                    levels = c(0, 1),
                                    labels = c("0-1", "≥2"))
}




# 创建Response评分变量（如果原始数据中没有）
if (!"Response_factor" %in% colnames(analysis_data)) {
  analysis_data$Response_factor <- factor(analysis_data$Response,
                                          levels = c(0, 1),
                                          labels = c("PR/CR", "SD"))
}



# 创建Liver转移变量
if (!"Liver_factor" %in% colnames(analysis_data)) {
  analysis_data$Liver_factor <- factor(analysis_data$Liver,
                                       levels = c(0, 1),
                                       labels = c("No liver metastasis", "Liver metastasis"))
}



# 创建Brain转移变量
if (!"Brain_factor" %in% colnames(analysis_data)) {
  analysis_data$Brain_factor <- factor(analysis_data$Brain,
                                       levels = c(0, 1),
                                       labels = c("No brain metastasis", "Brain metastasis"))
}

# 创建Bone转移变量
if (!"Bone_factor" %in% colnames(analysis_data)) {
  analysis_data$Bone_factor <- factor(analysis_data$Bone,
                                      levels = c(0, 1),
                                      labels = c("No bone metastasis", "Bone  metastasis"))
}



# 创建转移灶数量变量
if (!"Metastatic_factor" %in% colnames(analysis_data)) {
  analysis_data$Metastatic_factor <- factor(analysis_data$Metastatic,
                                            levels = c(0, 1),
                                            labels = c("≤1", ">1"))
}

# 创建AJCC变量
if (!"AJCC_factor" %in% colnames(analysis_data)) {
  analysis_data$AJCC_factor <- factor(analysis_data$AJCC,
                                      levels = c(0, 1),
                                      labels = c("III", "IV"))
}


# 创建PCI变量
if (!"PCI_factor" %in% colnames(analysis_data)) {
  analysis_data$PCI_factor <- factor(analysis_data$PCI,
                                     levels = c(0, 1),
                                     labels = c("Non-PCI", "PCI"))
}




if (!"Immunocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunocycle_factor <- factor(analysis_data$Immunocycle,
                                             levels = c(0, 1, 2),
                                             labels = c("Immunotherapy ≤ 6C", "Immunotherapy > 6C", "Unknown"))
}


if (!"Immunomaintenance_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenance_factor <- factor(analysis_data$Immunomaintenance,
                                                   levels = c(0, 1),
                                                   labels = c("No immunomaintenance", "Immunomaintenance"))
}

if (!"Immunomaintenancecycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenancecycle_factor <- factor(analysis_data$Immunomaintenancecycle,
                                                        levels = c(0, 1),
                                                        labels = c("Immunomaintenancecycle ≤ 6C", "Immunomaintenancecycle > 6C"))
}


if (!"Chemocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Chemocycle_factor <- factor(analysis_data$Chemocycle,
                                            levels = c(0, 1),
                                            labels = c("Chemotherapy ≤ 4C", "Chemotherapy >4C"))
}


if (!"Radiodose_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiodose_factor <- factor(analysis_data$Radiodose,
                                           levels = c(0, 1, 2),
                                           labels = c("≤30cGy", "30-60cGy", "60cGy"))
}


if (!"Thoracic_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$Thoracic_relapse_factor <- factor(analysis_data$Thoracic_relapse,
                                                  levels = c(0, 1),
                                                  labels = c("No Thoracic_relapse", "Thoracic_relapse"))
}



if (!"cTRT_initial_cycle_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$cTRT_initial_cycle_factor <- factor(analysis_data$cTRT_initial_cycle,
                                                    levels = c(1, 2),
                                                    labels = c("cTRT initial cycle ≤ 4C", "cTRT initial cycle > 4C"))
}


# 多因素 Cox 回归（调整年龄、性别、PS评分等）
multiv_cox <- coxph(surv_obj ~  Treatment_plans + Age_group  + Sex_factor  + Smoking_factor + drinking_factor + PS_factor + Family_factor
                      + Family_factor +BMI_factor  + Liver_factor
                     + Brain_factor + Bone_factor + PCI_factor+ Metastatic_factor+ AJCC_factor +
                        Immunocycle_factor,
                    data = analysis_data)



# 显示多因素分析结果
print("多因素 Cox 回归分析结果:")
print(summary(multiv_cox))

# 整理多因素分析结果
multiv_results <- tidy(multiv_cox, conf.int = TRUE, exponentiate = TRUE)
print("多因素 Cox 回归分析结果表格:")
print(multiv_results)


# ===================== 提取并格式化结果 =====================

# 函数：格式化HR结果
format_hr_result <- function(hr, ci_low, ci_high, p_value) {
  hr_formatted <- sprintf("%.2f (%.2f-%.2f)", hr, ci_low, ci_high)
  
  if (p_value < 0.001) {
    p_formatted <- "<0.001"
  } else {
    p_formatted <- sprintf("%.3f", p_value)
  }
  
  return(list(HR_CI = hr_formatted, P = p_formatted))
}


# 提取多因素分析中Treatment_plans的结果
# 假设多因素分析中Treatment_plansTRT是变量名
multiv_treatment <- multiv_results[grep("Treatment_plans", multiv_results$term), ]

# 格式化多因素结果
if (nrow(multiv_treatment) > 0) {
  multiv_formatted <- format_hr_result(
    hr = multiv_treatment$estimate[1],
    ci_low = multiv_treatment$conf.low[1],
    ci_high = multiv_treatment$conf.high[1],
    p_value = multiv_treatment$p.value[1]
  )
  
  cat("\n=== 多因素分析: Treatment_plans ===\n")
  cat(sprintf("HR (95%% CI): %s\n", multiv_formatted$HR_CI))
  cat(sprintf("P值: %s\n", multiv_formatted$P))
} else {
  cat("\n警告: 多因素分析中未找到Treatment_plans变量\n")
}




# ===================== 数据准备部分（保持不变） =====================
# 确保 PFS months 是数值型
huaxi_data$`PFS months` <- as.numeric(huaxi_data$`PFS months`)

# 创建生存状态变量
huaxi_data$status_num <- ifelse(is.na(huaxi_data$status), 0, 1)

# 处理 Treatment plans 列
huaxi_data$TRT <- factor(huaxi_data$`Treatment plans`,
                                     levels = c(1, 2),
                                     labels = c("<60","≥60"))

# 去除缺失值
analysis_data <- huaxi_data %>%
  filter(!is.na(`PFS months`), 
         !is.na(Treatment_plans))

# ===================== 生存分析 =====================
# 创建生存对象
surv_obj <- Surv(time = analysis_data$`PFS months`, 
                 event = analysis_data$status_num)

# 计算生存曲线
km_fit <- survfit(surv_obj ~ Treatment_plans, data = analysis_data)

# ===================== 统计结果（用于添加到图中） =====================
# 1. Log-rank检验
survdiff_result <- survdiff(surv_obj ~ Treatment_plans, data = analysis_data)
pval <- 1 - pchisq(survdiff_result$chisq, length(survdiff_result$n) - 1)
pval_text <- ifelse(pval < 0.001, "P < 0.001", 
                    paste("P =", format(round(pval, 3), nsmall = 3)))

# 2. 中位生存时间
median_survival <- surv_median(km_fit)
cat("\n中位生存时间（月）:\n")
print(median_survival)

# ===================== 智能确定X轴截断点（保持不变） =====================
find_truncation_point <- function(km_fit) {
  surv_summary <- summary(km_fit)
  time_points <- surv_summary$time
  n_risk <- surv_summary$n.risk
  strata <- surv_summary$strata
  
  strata_levels <- unique(strata)
  min_times <- numeric(length(strata_levels))
  
  for (i in seq_along(strata_levels)) {
    idx <- which(strata == strata_levels[i])
    low_risk_idx <- idx[which(n_risk[idx] <= 2)[1]]
    if (!is.na(low_risk_idx)) {
      min_times[i] <- time_points[low_risk_idx]
    } else {
      min_times[i] <- max(time_points[idx])
    }
  }
  
  trunc_point <- min(min_times)
  if (trunc_point < 12) trunc_point <- 12
  return(trunc_point)
}

truncation_point <- find_truncation_point(km_fit)
cat("建议的截断时间点（月）:", truncation_point, "\n")

max_time <- max(analysis_data$`PFS months`, na.rm = TRUE)
cat("实际最大时间（月）:", max_time, "\n")

x_max <- min(ceiling(truncation_point/6) * 6, ceiling(max_time/6) * 6)
if (truncation_point < max_time * 0.7) {
  x_limit <- ceiling(truncation_point/6) * 6
} else {
  x_limit <- x_max
}

if (x_limit < 12) x_limit <- 12
cat("最终使用的X轴最大值（月）:", x_limit, "\n")
x_breaks <- seq(0, x_limit, by = 6)

# ===================== 专业绘图参数 =====================
my_colors <- c("#2E86AB", "#A23B72")

# ===================== 绘制生存曲线 =====================
surv_plot <- ggsurvplot(
  km_fit, 
  data = analysis_data,
  
  # 核心参数
  pval = FALSE,  # 不使用默认p值，后面手动添加
  
  # 图形样式
  conf.int = FALSE,
  risk.table = TRUE,
  risk.table.title = "Number at risk",
  risk.table.col = "strata",
  risk.table.fontsize = 4,
  risk.table.height = 0.22,
  risk.table.y.text = FALSE,
  
  # 主题和配色
  ggtheme = theme_classic(base_size = 12),
  palette = my_colors,
  surv.median.line = "none",  # 不使用默认的中位线
  censor = TRUE,
  censor.shape = "|",
  censor.size = 2.5,
  
  # 标签和图例
  legend.labs = levels(analysis_data$Treatment_plans),
  legend.title = "",
  legend = c(0.75, 0.88),  # 左上角
  
  # 坐标轴
  xlab = "Months",
  ylab = "Progression-Free Survival",
  
  # 时间范围
  xlim = c(0, x_limit),
  break.time.by = 6,
  
  # 表格主题
  tables.theme = theme_classic(base_size = 10) +
    theme(
      axis.title.x = element_blank(),
      axis.line.x = element_line(),
      axis.ticks.x = element_line(),
      axis.text.x = element_text(size = 9, color = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(size = 10, face = "bold", hjust = 0)
    )
)

# ===================== 精细调整图形 =====================
# 1. 调整主图
surv_plot$plot <- surv_plot$plot +
  # Y轴设置
  scale_y_continuous(
    breaks = seq(0, 1, 0.25),
    labels = c("0%", "25%", "50%", "75%", "100%"),
    limits = c(-0.05, 1.05),
    expand = c(0, 0)
  ) +
  # X轴设置
  scale_x_continuous(
    breaks = x_breaks,
    labels = x_breaks,
    expand = c(0.02, 0)
  ) +
  # 添加50%生存率的左半部分水平线
  geom_segment(
    x = 0, xend = max(median_survival$median),  # 从0到最大中位生存时间
    y = 0.5, yend = 0.5,
    color = "black", 
    linetype = "dashed", 
    linewidth = 0.5, 
    alpha = 1
  ) +
  
  # 添加Non cTRT组的下半部分垂直线
  geom_segment(
    x = median_survival$median[1], xend = median_survival$median[1],
    y = 0, yend = 0.5,  # 从底部到50%生存率
    color = my_colors[1], 
    linetype = "dashed", 
    linewidth = 0.5, 
    alpha = 0.7
  ) +
  # 添加cTRT组的下半部分垂直线
  geom_segment(
    x = median_survival$median[2], xend = median_survival$median[2],
    y = 0, yend = 0.5,  # 从底部到50%生存率
    color = my_colors[2], 
    linetype = "dashed", 
    linewidth = 0.5, 
    alpha = 0.7
  ) +
  # 手动添加p值（左下角）
  annotate("text", 
           x = 2, 
           y = 0.1, 
           label = pval_text,
           size = 4.5,
           hjust = 0) +
  # 添加中位时间标签到虚线
  annotate("text", 
           x = median_survival$median[1], 
           y = 0.55, 
           label = paste0(round(median_survival$median[1], 1), "m"),
           color = my_colors[1],
           size = 3,
           hjust = -0.1) +
  annotate("text", 
           x = median_survival$median[2], 
           y = 0.55, 
           label = paste0(round(median_survival$median[2], 1), "m"),
           color = my_colors[2],
           size = 3,
           hjust = -0.1) +
  # 主题调整
  theme(
    axis.title.x = element_text(face = "bold", size = 11, margin = margin(t = 8)),
    axis.title.y = element_text(face = "bold", size = 11, margin = margin(r = 8)),
    axis.text = element_text(size = 10, color = "black"),
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black"),
    legend.text = element_text(size = 10),
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.3),
    legend.key = element_rect(fill = "white"),
    legend.margin = margin(2, 5, 2, 5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 25, 5, 10, "pt")  # 增加右侧边距
  )


# 2. 调整风险表
surv_plot$table <- surv_plot$table +
  scale_x_continuous(
    breaks = x_breaks,
    labels = x_breaks,
    expand = c(0.02, 0)
  ) +
  theme(
    axis.text.x = element_text(size = 9, color = "black"),
    axis.line.x = element_line(color = "black", linewidth = 0.5),
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(size = 10, face = "bold", hjust = 0)
  )

# 3. 调整图形组合的边距
surv_plot$table$theme$plot.margin <- margin(0, 25, 5, 20, "pt")

# ===================== 输出图形 =====================
print(surv_plot)

# ===================== 输出统计摘要 =====================
cat("\n=== 生存分析统计摘要 ===\n")
cat("\n1. Log-rank检验:\n")
cat(pval_text, "\n")
cat("\n2. 中位生存时间:\n")
cat(paste0("Non cTRT: ", round(median_survival$median[1], 1), "m"), "\n")
cat(paste0("cTRT: ", round(median_survival$median[2], 1), "m"), "\n")





analysis_data <- read_excel("C:/Users/张圣欣/Desktop/最终重新整合数据12.6.xlsx")

# ===================== 基线表导出代码=====================

# 创建变量并检查它们是否存在
if (!"TRT_factor" %in% colnames(analysis_data)) {
  analysis_data$TRT_factor <- factor(analysis_data$TRT, 
                                     levels = c(2, 1),
                                     labels = c("No-TRT", "TRT"))
}

# 创建年龄分组（如果原始数据中没有）
if (!"Age_group" %in% colnames(analysis_data)) {
  analysis_data$Age_group <- factor(analysis_data$Age, 
                                    levels = c(1, 2, 3),
                                    labels = c("45-60", "60-75", "75+"))
}

# 创建性别变量（如果原始数据中没有）
if (!"Sex_factor" %in% colnames(analysis_data)) {
  analysis_data$Sex_factor <- factor(analysis_data$Sex,
                                     levels = c(0, 1),
                                     labels = c("Male", "Female"))
}


if (!"Smoking_factor" %in% colnames(analysis_data)) {
  analysis_data$Smoking_factor <- factor(analysis_data$Smoking,
                                         levels = c(0, 1),
                                         labels = c("No smoking", "smoking"))
}

if (!"drinking_factor" %in% colnames(analysis_data)) {
  analysis_data$drinking_factor <- factor(analysis_data$drinking,
                                          levels = c(0, 1),
                                          labels = c("No drinking", "drinking"))
}



if (!"Family_factor" %in% colnames(analysis_data)) {
  analysis_data$Family_factor <- factor(analysis_data$Family,
                                        levels = c(0, 1),
                                        labels = c("No family history", "family history"))
}


if (!"BMI_factor" %in% colnames(analysis_data)) {
  analysis_data$BMI_factor <- factor(analysis_data$BMI,
                                     levels = c(0, 1),
                                     labels = c("BMI <25", "BMI≥25"))
}



if (!"T_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$T_stage_factor <- factor(analysis_data$T_stage,
                                         levels = c(0, 1),
                                         labels = c("T1-T2", "T3-T4"))
}


if (!"N_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$N_stage_factor <- factor(analysis_data$N_stage,
                                         levels = c(0, 1),
                                         labels = c("N1-N2", "N3-N4"))
}



if (!"M_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$M_stage_factor <- factor(analysis_data$M_stage,
                                         levels = c(0, 1),
                                         labels = c("M0", "M1"))
}

# 创建PS评分变量（如果原始数据中没有）
if (!"PS_factor" %in% colnames(analysis_data)) {
  analysis_data$PS_factor <- factor(analysis_data$PS,
                                    levels = c(0, 1),
                                    labels = c("0-1", "≥2"))
}




# 创建Response评分变量（如果原始数据中没有）
if (!"Response_factor" %in% colnames(analysis_data)) {
  analysis_data$Response_factor <- factor(analysis_data$Response,
                                          levels = c(0, 1),
                                          labels = c("PR/CR", "SD"))
}



# 创建Liver转移变量
if (!"Liver_factor" %in% colnames(analysis_data)) {
  analysis_data$Liver_factor <- factor(analysis_data$Liver,
                                       levels = c(0, 1),
                                       labels = c("No liver metastasis", "Liver metastasis"))
}



# 创建Brain转移变量
if (!"Brain_factor" %in% colnames(analysis_data)) {
  analysis_data$Brain_factor <- factor(analysis_data$Brain,
                                       levels = c(0, 1),
                                       labels = c("No brain metastasis", "Brain metastasis"))
}

# 创建Bone转移变量
if (!"Bone_factor" %in% colnames(analysis_data)) {
  analysis_data$Bone_factor <- factor(analysis_data$Bone,
                                      levels = c(0, 1),
                                      labels = c("No bone metastasis", "Bone  metastasis"))
}



# 创建转移灶数量变量
if (!"Metastatic_factor" %in% colnames(analysis_data)) {
  analysis_data$Metastatic_factor <- factor(analysis_data$Metastatic,
                                            levels = c(0, 1),
                                            labels = c("≤1", ">1"))
}

# 创建AJCC变量
if (!"AJCC_factor" %in% colnames(analysis_data)) {
  analysis_data$AJCC_factor <- factor(analysis_data$AJCC,
                                      levels = c(0, 1),
                                      labels = c("III", "IV"))
}


# 创建PCI变量
if (!"PCI_factor" %in% colnames(analysis_data)) {
  analysis_data$PCI_factor <- factor(analysis_data$PCI,
                                     levels = c(0, 1),
                                     labels = c("Non-PCI", "PCI"))
}




if (!"Immunocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunocycle_factor <- factor(analysis_data$Immunocycle,
                                             levels = c(0, 1),
                                             labels = c("Immunotherapy ≤ 6C", "Immunotherapy > 6C"))
}



if (!"Immunoagent_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunoagent_factor <- factor(analysis_data$Immunoagent,
                                             levels = c(1, 2, 3, 4),
                                             labels = c("Atezolizumab", "Serplulimab",
                                                        "Durvalumab", "Adebrelimab"
                                                        ))
}



if (!"Immunomaintenance_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenance_factor <- factor(analysis_data$Immunomaintenance,
                                                   levels = c(0, 1),
                                                   labels = c("No immunomaintenance", "Immunomaintenance"))
}


if (!"Immunomaintenancecycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenancecycle_factor <- factor(analysis_data$Immunomaintenancecycle,
                                                        levels = c(0, 1, 2),
                                                        labels = c("Immunomaintenancecycle ≤ 6C", "Immunomaintenancecycle > 6C",
                                                                   "Unknown"))
}


if (!"Chemocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Chemocycle_factor <- factor(analysis_data$Chemocycle,
                                            levels = c(0, 1),
                                            labels = c("Chemotherapy ≤ 4C", "Chemotherapy >4C"))
}







if (!"Thoracic_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$Thoracic_relapse_factor <- factor(analysis_data$Thoracic_relapse,
                                                  levels = c(0, 1),
                                                  labels = c("No Thoracic_relapse", "Thoracic_relapse"))
}


if (!"Myelosuppression_factor" %in% colnames(analysis_data)) {
  analysis_data$Myelosuppression_factor <- factor(analysis_data$Myelosuppression,
                                                  levels = c(0, 1, 2),
                                                  labels = c("Grade I/II", "Grade III/IV","No happen"))
}


if (!"Abnormal_Liver_Function_factor" %in% colnames(analysis_data)) {
  analysis_data$Abnormal_Liver_Function_factor <- factor(analysis_data$Abnormal_Liver_Function,
                                                         levels = c(0, 1, 2),
                                                         labels = c("Grade I/II", "Grade III/IV","No happen"))
}

if (!"Abnormal_Coagulation_factor" %in% colnames(analysis_data)) {
  analysis_data$Abnormal_Coagulation_factor <- factor(analysis_data$Abnormal_Coagulation,
                                                      levels = c(0, 1, 2),
                                                      labels = c("Grade I/II", "Grade III/IV","No happen"))
}

if (!"Pulmonary_Infection_factor" %in% colnames(analysis_data)) {
  analysis_data$Pulmonary_Infection_factor <- factor(analysis_data$Pulmonary_Infection,
                                                     levels = c(0, 1, 2),
                                                     labels = c("Grade I/II", "Grade III/IV","No happen"))
}

if (!"Radiation_Pneumonitis_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiation_Pneumonitis_factor <- factor(analysis_data$Radiation_Pneumonitis,
                                                       levels = c(0, 1, 2),
                                                       labels = c("Grade I/II", "Grade III/IV","No happen"))
}


if (!"Radiation_Esophagitis_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiation_Esophagitis_factor <- factor(analysis_data$Radiation_Esophagitis,
                                                       levels = c(0, 1, 2),
                                                       labels = c("Grade I/II", "Grade III/IV","No happen"))
}


if (!"Immune_Pneumonitis_factor" %in% colnames(analysis_data)) {
  analysis_data$Immune_Pneumonitis_factor <- factor(analysis_data$Immune_Pneumonitis,
                                                    levels = c(0, 1, 2),
                                                    labels = c("Grade I/II", "Grade III/IV","No happen"))
}


if (!"Immune_Myocarditis_factor" %in% colnames(analysis_data)) {
  analysis_data$Immune_Myocarditis_factor <- factor(analysis_data$Immune_Myocarditis,
                                                    levels = c(0, 1, 2),
                                                    labels = c("Grade I/II", "Grade III/IV","No happen"))
}

if (!"Immune_Thyroiditis_factor" %in% colnames(analysis_data)) {
  analysis_data$Immune_Thyroiditis_factor <- factor(analysis_data$Immune_Thyroiditis,
                                                    levels = c(0, 1, 2),
                                                    labels = c("Grade I/II", "Grade III/IV","No happen"))
}

if (!"Immune_Rash_factor" %in% colnames(analysis_data)) {
  analysis_data$Immune_Rash_factor <- factor(analysis_data$Immune_Rash,
                                             levels = c(0, 1, 2),
                                             labels = c("Grade I/II", "Grade III/IV","No happen"))
}


if (!"relapse_lesion_factor" %in% colnames(analysis_data)) {
  analysis_data$relapse_lesion_factor <- factor(analysis_data$relapse_lesion,
                                                levels = c(1, 2, 3, 4, 5, 6, 7),
                                                labels = c("Thoracic relapse", 
                                                           "Brain relapse", 
                                                           "Hepatic relapse", 
                                                           "Bone relapse", 
                                                           "Adrenal relapse", 
                                                           "Relapse in other organs", 
                                                           "No relapse/Lost to follow-up"))
}


if (!"Extrathoracic_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$Extrathoracic_relapse_factor <- factor(analysis_data$Extrathoracic_relapse,
                                                levels = c(2, 3, 4, 5, 6, 7),
                                                labels = c(
                                                           "Brain relapse", 
                                                           "Hepatic relapse", 
                                                           "Bone relapse", 
                                                           "Adrenal relapse", 
                                                           "Relapse in other organs", 
                                                           "No relapse/Lost to follow-up"))
}


if (!"Radiodose_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiodose_factor <- factor(analysis_data$Radiodose, # 这里需要先有Radiodose_num这个数值分类变量
                                           levels = c(1, 2, 3, 4, 5),
                                           labels = c(
                                             "Palliative/Low-Dose (≤30Gy/≤10f)",
                                             "Moderate-Dose Definitive (~45-50Gy)",
                                             "Standard-Dose Definitive (~60Gy/30f)",
                                             "High-Dose Definitive (≥66Gy)",
                                             "Individualized/Other"
                                           ))
}

if (!"Radiotech_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiotech_factor <- factor(analysis_data$Radiotech,
                                           levels = c(1, 2, 3, 4, 5, 6),
                                           labels = c("VMAT", 
                                                      "VMAT+IGRT", 
                                                      "IMRT", 
                                                      "IMRT+IGRT", 
                                                      "SBRT", 
                                                      "Not reported"
                                           ))
}











# ===================== 创建 variable_labels 变量 =====================

# ===================== 基线表生成代码（改进版） =====================

# 创建变量标签
variable_labels <- c(
  "TRT_factor" = "TRT",
  "Age_group" = "Age group",
  "Sex_factor" = "Sex",
  "Smoking_factor" = "Smoking",
  "drinking_factor" = "Drinking",
  "Family_factor" = "Family history",
  "BMI_factor" = "BMI",
  "T_stage_factor" = "T stage",
  "N_stage_factor" = "N stage",
  "M_stage_factor" = "M stage",
  "PS_factor" = "PS score",
  "Response_factor" = "Response",
  "Liver_factor" = "Liver metastasis",
  "Brain_factor" = "Brain metastasis",
  "Bone_factor" = "Bone metastasis",
  "Metastatic_factor" = "Metastatic number",
  "AJCC_factor" = "AJCC stage",
  "PCI_factor" = "PCI",
  "Immunocycle_factor" = "Immunotherapy cycle",
  "Immunoagent_factor" = "Immunoagent type",
  "Immunomaintenance_factor" = "Immunotherapy maintenance",
  "Immunomaintenancecycle_factor" = "Immunotherapy maintenance cycle",
  "Chemocycle_factor" = "Chemotherapy cycle",
  "Thoracic_relapse_factor" = "Thoracic relapse",
  "Myelosuppression_factor" = "Myelosuppression",
  "Abnormal_Liver_Function_factor" = "Abnormal_Liver_Function",
  "Abnormal_Coagulation_factor" = "Abnormal_Coagulation",
  "Pulmonary_Infection_factor" = "Pulmonary_Infection",
  "Radiation_Pneumonitis_factor" = "Radiation_Pneumonitis",
  "Radiation_Esophagitis_factor" = "Radiation_Esophagitis",
  "Immune_Pneumonitis_factor" = "Immune_Pneumonitis",
  "Immune_Myocarditis_factor" = "Immune_Myocarditis",
  "Immune_Thyroiditis_factor" = "Immune_Thyroiditis",
  "Immune_Rash_factor" = "Immune_Rash",
  "relapse_lesion_factor" = "relapse lesion",
  "Extrathoracic_relapse_factor"= "Extrathoracic relapse",
  "Radiodose_factor"= "Radiodose",
  "Radiotech_factor"= "Radiotech"
  
)

# ===================== 创建汇总表 =====================

# 创建汇总表
summary_table <- data.frame(
  变量 = character(),
  组别 = character(),
  "No-cTRT (n)" = character(),
  "cTRT (n)" = character(),
  总体 = character(),
  "P值" = character(),
  stringsAsFactors = FALSE
)

# 记录使用的统计检验方法
stats_methods <- list()

# ===================== 辅助函数：智能P值计算 =====================
calculate_p_value <- function(cross_tab) {
  # 确保交叉表至少2x2
  if (nrow(cross_tab) < 2 || ncol(cross_tab) < 2) {
    return(list(p.value = NA, method = "不适用"))
  }
  
  # 计算行和列的总和
  row_sums <- rowSums(cross_tab)
  col_sums <- colSums(cross_tab)
  total <- sum(cross_tab)
  
  # 计算期望频数
  expected <- outer(row_sums, col_sums) / total
  
  # 计算小于5的期望频数的比例
  prop_small <- sum(expected < 5) / length(expected)
  
  # 对于小样本或期望频数小的情况，使用费希尔精确检验
  # 标准：如果总样本量<40，或有任意单元格期望频数<1，或有超过20%的单元格期望频数<5
  if (total < 40 || any(expected < 1) || prop_small > 0.2) {
    # 尝试费希尔精确检验
    fisher_result <- tryCatch({
      test_result <- fisher.test(cross_tab)
      list(p.value = test_result$p.value, method = "费希尔精确检验")
    }, error = function(e) {
      # 如果费希尔精确检验失败，尝试卡方检验（使用模拟）
      chi_result <- tryCatch({
        test_result <- chisq.test(cross_tab, simulate.p.value = TRUE, B = 10000)
        list(p.value = test_result$p.value, method = "卡方检验（模拟）")
      }, error = function(e2) {
        list(p.value = NA, method = "检验失败")
      })
    })
    
    if (!is.na(fisher_result$p.value)) {
      return(fisher_result)
    }
  }
  
  # 对于大样本且期望频数满足条件的情况，使用卡方检验
  chi_result <- tryCatch({
    # 对于2x2表格，可以使用连续性校正
    if (nrow(cross_tab) == 2 && ncol(cross_tab) == 2) {
      test_result <- chisq.test(cross_tab, correct = TRUE)  # 使用耶茨连续性校正
      method_name <- "卡方检验（连续性校正）"
    } else {
      test_result <- chisq.test(cross_tab, correct = FALSE)  # 不使用连续性校正
      method_name <- "卡方检验"
    }
    list(p.value = test_result$p.value, method = method_name)
  }, error = function(e) {
    list(p.value = NA, method = "检验失败")
  })
  
  return(chi_result)
}

# ===================== 主循环：分析每个变量 =====================

# 对每个变量进行分析
for (var_name in names(variable_labels)) {
  if (!var_name %in% colnames(analysis_data)) {
    cat(sprintf("跳过: 变量 '%s' 不存在于数据中\n", var_name))
    next
  }
  
  # 创建交叉表（排除缺失值）
  cross_tab <- table(analysis_data[[var_name]], analysis_data$TRT_factor, useNA = "no")
  
  # 移除全为0的行
  row_sums <- rowSums(cross_tab)
  if (any(row_sums == 0)) {
    cross_tab <- cross_tab[row_sums > 0, , drop = FALSE]
  }
  
  # 检查交叉表维度
  if (nrow(cross_tab) < 2 || ncol(cross_tab) < 2) {
    cat(sprintf("跳过: 变量 '%s' 的交叉表维度不合适\n", var_name))
    next
  }
  
  # 获取总体分布
  overall_tab <- table(analysis_data[[var_name]], useNA = "no")
  
  # 确定列名
  actual_colnames <- colnames(cross_tab)
  if (length(actual_colnames) >= 2) {
    no_trt_col <- actual_colnames[1]  # 假设第一列是No-cTRT
    trt_col <- actual_colnames[2]      # 假设第二列是cTRT
  } else {
    cat(sprintf("跳过: 变量 '%s' 的列数不足\n", var_name))
    next
  }
  
  # 计算百分比
  if (sum(cross_tab[, no_trt_col]) > 0) {
    percent_no_trt <- round(prop.table(cross_tab[, no_trt_col]) * 100, 1)
  } else {
    percent_no_trt <- rep(0, nrow(cross_tab))
  }
  
  if (sum(cross_tab[, trt_col]) > 0) {
    percent_trt <- round(prop.table(cross_tab[, trt_col]) * 100, 1)
  } else {
    percent_trt <- rep(0, nrow(cross_tab))
  }
  
  if (sum(overall_tab) > 0) {
    percent_overall <- round(prop.table(overall_tab) * 100, 1)
  } else {
    percent_overall <- rep(0, nrow(cross_tab))
  }
  
  # 计算P值
  test_result <- calculate_p_value(cross_tab)
  p_val_raw <- test_result$p.value
  method_used <- test_result$method
  
  # 格式化P值 - 根据您的示例调整
  if (!is.na(p_val_raw)) {
    if (p_val_raw < 0.001) {
      p_val_display <- "<0.001"
    } else if (p_val_raw > 0.999) {
      # 对于非常接近1的P值，显示具体的值，而不是>0.999
      # 根据您的示例，显示为0.999而不是>0.999
      p_val_display <- ifelse(p_val_raw >= 0.9995, "0.999", sprintf("%.3f", p_val_raw))
    } else {
      # 常规情况，显示3位小数
      p_val_display <- sprintf("%.3f", p_val_raw)
      
      # 避免显示1.000，如果四舍五入后是1.000，改为0.999
      if (p_val_display == "1.000") {
        p_val_display <- "0.999"
      }
    }
  } else {
    p_val_display <- "NA"
  }
  
  # 记录统计方法
  stats_methods[[variable_labels[[var_name]]]] <- method_used
  
  # 对每个水平添加到表格
  for (i in 1:nrow(cross_tab)) {
    level_name <- rownames(cross_tab)[i]
    
    # 组合计数和百分比
    no_trt_str <- sprintf("%d (%.1f%%)", cross_tab[i, no_trt_col], percent_no_trt[i])
    trt_str <- sprintf("%d (%.1f%%)", cross_tab[i, trt_col], percent_trt[i])
    
    # 匹配总体统计
    if (level_name %in% names(overall_tab)) {
      overall_str <- sprintf("%d (%.1f%%)", overall_tab[level_name], percent_overall[level_name])
    } else {
      overall_str <- "0 (0.0%)"
    }
    
    # 只在第一个水平显示变量名和P值
    if (i == 1) {
      summary_table <- rbind(summary_table, 
                             data.frame(
                               变量 = variable_labels[[var_name]],
                               组别 = level_name,
                               "No-cTRT (n)" = no_trt_str,
                               "cTRT (n)" = trt_str,
                               总体 = overall_str,
                               "P值" = p_val_display,
                               stringsAsFactors = FALSE
                             )
      )
    } else {
      summary_table <- rbind(summary_table, 
                             data.frame(
                               变量 = "",
                               组别 = level_name,
                               "No-cTRT (n)" = no_trt_str,
                               "cTRT (n)" = trt_str,
                               总体 = overall_str,
                               "P值" = "",
                               stringsAsFactors = FALSE
                             )
      )
    }
  }
  
  # 添加空行分隔不同变量
  empty_row <- data.frame(
    变量 = "",
    组别 = "",
    "No-cTRT (n)" = "",
    "cTRT (n)" = "",
    总体 = "",
    "P值" = "",
    stringsAsFactors = FALSE
  )
  
  summary_table <- rbind(summary_table, empty_row)
}

# ===================== 输出结果 =====================

# 移除最后的空行（如果有）
if (nrow(summary_table) > 0 && all(summary_table[nrow(summary_table), ] == "")) {
  summary_table <- summary_table[-nrow(summary_table), ]
}

# 打印汇总表
cat("\n===================== 详细基线汇总表 =====================\n")
print(summary_table, row.names = FALSE)

# 打印统计方法摘要
cat("\n===================== 统计检验方法摘要 =====================\n")
if (length(stats_methods) > 0) {
  methods_df <- data.frame(
    变量 = names(stats_methods),
    检验方法 = unlist(stats_methods)
  )
  print(methods_df, row.names = FALSE)
}

# 保存汇总表
output_path <- "C:/Users/张圣欣/Desktop/detailed_baseline_summary.csv"
write.csv(summary_table, output_path, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("\n表格已保存到: %s\n", output_path))


# ===================== 可选：生成三线表格式 =====================
# 如果您需要生成用于论文的三线表，可以添加以下代码
cat("\n===================== 三线表格式示例 =====================\n")
cat("变量\t组别\tNo-cTRT (n)\tcTRT (n)\t总体\tP值\n")
for (i in 1:min(20, nrow(summary_table))) {  # 只显示前20行作为示例
  row <- summary_table[i, ]
  cat(sprintf("%s\t%s\t%s\t%s\t%s\t%s\n", 
              row$变量, row$组别, row$No.cTRT..n., 
              row$cTRT..n., row$总体, row$P值))
}



# ===================== 单因素筛选分析（将单因素p<0.05自动纳入多因素并导出excel=====================

analysis_data <- read_excel("C:/Users/张圣欣/Desktop/最终重新整合数据12.6.xlsx")

if (!"TRT30Gy_factor" %in% colnames(analysis_data)) {
  analysis_data$TRT30Gy_factor <- factor(analysis_data$cTRT_30cGy, 
                                     levels = c(1, 2),
                                     labels = c("≤30Gy", "> 30Gy"))
}


if (!"TRT4C_factor" %in% colnames(analysis_data)) {
  analysis_data$TRT4C_factor <- factor(analysis_data$cTRT_initial_cycle, 
                                         levels = c(1, 2),
                                         labels = c("≤ 4C", ">4C"))
}




# 创建年龄分组（如果原始数据中没有）
if (!"Age_group" %in% colnames(analysis_data)) {
  analysis_data$Age_group <- factor(analysis_data$Age, 
                                    levels = c(1, 2, 3),
                                    labels = c("45-60", "60-75", "75+"))
}

# 创建性别变量（如果原始数据中没有）
if (!"Sex_factor" %in% colnames(analysis_data)) {
  analysis_data$Sex_factor <- factor(analysis_data$Sex,
                                     levels = c(0, 1),
                                     labels = c("Male", "Female"))
}


if (!"Smoking_factor" %in% colnames(analysis_data)) {
  analysis_data$Smoking_factor <- factor(analysis_data$Smoking,
                                         levels = c(0, 1),
                                         labels = c("No smoking", "smoking"))
}

if (!"drinking_factor" %in% colnames(analysis_data)) {
  analysis_data$drinking_factor <- factor(analysis_data$drinking,
                                          levels = c(0, 1),
                                          labels = c("No drinking", "drinking"))
}



if (!"Family_factor" %in% colnames(analysis_data)) {
  analysis_data$Family_factor <- factor(analysis_data$Family,
                                        levels = c(0, 1),
                                        labels = c("No family history", "family history"))
}


if (!"BMI_factor" %in% colnames(analysis_data)) {
  analysis_data$BMI_factor <- factor(analysis_data$BMI,
                                     levels = c(0, 1),
                                     labels = c("BMI <25", "BMI≥25"))
}



if (!"T_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$T_stage_factor <- factor(analysis_data$T_stage,
                                         levels = c(0, 1),
                                         labels = c("T1-T2", "T3-T4"))
}


if (!"N_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$N_stage_factor <- factor(analysis_data$N_stage,
                                         levels = c(0, 1),
                                         labels = c("N1-N2", "N3-N4"))
}



if (!"M_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$M_stage_factor <- factor(analysis_data$M_stage,
                                         levels = c(0, 1),
                                         labels = c("M0", "M1"))
}

# 创建PS评分变量（如果原始数据中没有）
if (!"PS_factor" %in% colnames(analysis_data)) {
  analysis_data$PS_factor <- factor(analysis_data$PS,
                                    levels = c(0, 1),
                                    labels = c("0-1", "≥2"))
}




# 创建Response评分变量（如果原始数据中没有）
if (!"Response_factor" %in% colnames(analysis_data)) {
  analysis_data$Response_factor <- factor(analysis_data$Response,
                                          levels = c(0, 1),
                                          labels = c("PR/CR", "SD"))
}



# 创建Liver转移变量
if (!"Liver_factor" %in% colnames(analysis_data)) {
  analysis_data$Liver_factor <- factor(analysis_data$Liver,
                                       levels = c(0, 1),
                                       labels = c("No liver metastasis", "Liver metastasis"))
}



# 创建Brain转移变量
if (!"Brain_factor" %in% colnames(analysis_data)) {
  analysis_data$Brain_factor <- factor(analysis_data$Brain,
                                       levels = c(0, 1),
                                       labels = c("No brain metastasis", "Brain metastasis"))
}

# 创建Bone转移变量
if (!"Bone_factor" %in% colnames(analysis_data)) {
  analysis_data$Bone_factor <- factor(analysis_data$Bone,
                                      levels = c(0, 1),
                                      labels = c("No bone metastasis", "Bone  metastasis"))
}



# 创建转移灶数量变量
if (!"Metastatic_factor" %in% colnames(analysis_data)) {
  analysis_data$Metastatic_factor <- factor(analysis_data$Metastatic,
                                            levels = c(0, 1),
                                            labels = c("≤1", ">1"))
}

# 创建AJCC变量
if (!"AJCC_factor" %in% colnames(analysis_data)) {
  analysis_data$AJCC_factor <- factor(analysis_data$AJCC,
                                      levels = c(0, 1),
                                      labels = c("III", "IV"))
}


# 创建PCI变量
if (!"PCI_factor" %in% colnames(analysis_data)) {
  analysis_data$PCI_factor <- factor(analysis_data$PCI,
                                     levels = c(0, 1),
                                     labels = c("Non-PCI", "PCI"))
}




if (!"Immunocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunocycle_factor <- factor(analysis_data$Immunocycle,
                                             levels = c(0, 1),
                                             labels = c("Immunotherapy ≤ 6C", "Immunotherapy > 6C"))
}



if (!"Immunoagent_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunoagent_factor <- factor(analysis_data$Immunoagent,
                                             levels = c(1, 2, 3, 4),
                                             labels = c("Atezolizumab", "Serplulimab",
                                                        "Durvalumab", "Adebrelimab"))
}



if (!"Immunomaintenance_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenance_factor <- factor(analysis_data$Immunomaintenance,
                                                   levels = c(0, 1),
                                                   labels = c("No immunomaintenance", "Immunomaintenance"))
}

if (!"Immunomaintenancecycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenancecycle_factor <- factor(analysis_data$Immunomaintenancecycle,
                                                        levels = c(0, 1, 2),
                                                        labels = c("Immunomaintenancecycle ≤ 6C", "Immunomaintenancecycle > 6C",
                                                                   "Unknown"))
}


if (!"Chemocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Chemocycle_factor <- factor(analysis_data$Chemocycle,
                                            levels = c(0, 1),
                                            labels = c("Chemotherapy ≤ 4C", "Chemotherapy >4C"))
}





if (!"Thoracic_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$Thoracic_relapse_factor <- factor(analysis_data$Thoracic_relapse,
                                                  levels = c(0, 1),
                                                  labels = c("No Thoracic_relapse", "Thoracic_relapse"))
}



if (!"Radiodose_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiodose_factor <- factor(analysis_data$Radiodose, # 这里需要先有Radiodose_num这个数值分类变量
                                           levels = c(1, 2, 3, 4, 5),
                                           labels = c(
                                             "Palliative/Low-Dose (≤30Gy/≤10f)",
                                             "Moderate-Dose Definitive (~45-50Gy)",
                                             "Standard-Dose Definitive (~60Gy/30f)",
                                             "High-Dose Definitive (≥66Gy)",
                                             "Individualized/Other"
                                           ))
}

if (!"Radiotech_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiotech_factor <- factor(analysis_data$Radiotech,
                                           levels = c(1, 2, 3, 4, 5, 6),
                                           labels = c("VMAT", 
                                                      "VMAT+IGRT", 
                                                      "IMRT", 
                                                      "IMRT+IGRT", 
                                                      "SBRT", 
                                                      "Not reported"
                                           ))
}





if (!"GLR_factor" %in% colnames(analysis_data)) {
  analysis_data$GLR_factor <- factor(analysis_data$GLR,
                                     levels = c(0, 1, 2),
                                     labels = c("GLR ≤2.7", "GLR >2.7","unknown"))
}


if (!"Hyponatremia_factor" %in% colnames(analysis_data)) {
  analysis_data$Hyponatremia_factor <- factor(analysis_data$Hyponatremia,
                                              levels = c(0, 1),
                                              labels = c("No-Hyponatremia", "Hyponatremia"))
}


if (!"LDH_factor" %in% colnames(analysis_data)) {
  analysis_data$LDH_factor <- factor(analysis_data$LDH,
                                     levels = c(0, 1, 2),
                                     labels = c("LDH≤250", "LDH >250","unknown"))
}

if (!"NLR_factor" %in% colnames(analysis_data)) {
  analysis_data$NLR_factor <- factor(analysis_data$NLR,
                                     levels = c(0, 1, 2),
                                     labels = c("NLR≤3", "NLR>3","unknown" ))
}







# ===================== 单因素Cox回归分析（每个变量对预后的独立影响） =====================

# 首先确保有生存数据
cat("\n=== 开始单因素Cox回归分析 ===\n")

# 定义要进行单因素分析的变量（现在包含治疗分组变量）
single_factor_vars <- c(
  "Radiodose_factor",
  "TRT4C_factor",
  "Age_group",                 # 年龄分组
  "Sex_factor",                # 性别
  "Smoking_factor",            # 吸烟状态
  "drinking_factor",           # 饮酒状态
  "Family_factor",             # 家族史
  "BMI_factor",                # BMI分组
  "T_stage_factor",            # T分期
  "N_stage_factor",            # N分期
  "M_stage_factor",            # M分期
  "PS_factor",                 # PS评分
  "Response_factor",           # 治疗反应
  "Liver_factor",              # 肝转移
  "Brain_factor",              # 脑转移
  "Bone_factor",               # 骨转移
  "Metastatic_factor",         # 转移灶数量
  "AJCC_factor",               # AJCC分期
  "PCI_factor",                # 预防性全脑放疗
  "Immunocycle_factor",        # 免疫治疗周期
  "Immunoagent_factor",        # 免疫药物
  "Immunomaintenance_factor",  # 免疫维持治疗
  "Immunomaintenancecycle_factor",  # 免疫维持治疗周期
  "Chemocycle_factor",         # 化疗周期
  "Thoracic_relapse_factor",   # 胸部复发
  "GLR_factor",                # 修复：移除后面的空格
  "Hyponatremia_factor",       # 低钠血症
  "LDH_factor",                # LDH
  "NLR_factor",                # 修复：移除后面的空格
  "Radiotech_factor"
)

# ===================== 创建变量标签字典（用于输出结果） =====================
variable_labels <- c(
  "Radiodose_factor"= "Radiodose",
  "TRT4C_factor" = "cTRT_initial_time",
  "TRT_factor" = "治疗分组",
  "Age_group" = "年龄分组",
  "Sex_factor" = "性别",
  "Smoking_factor" = "吸烟状态",
  "drinking_factor" = "饮酒状态",
  "Family_factor" = "家族史",
  "BMI_factor" = "BMI分组",
  "T_stage_factor" = "T分期",
  "N_stage_factor" = "N分期",
  "M_stage_factor" = "M分期",
  "PS_factor" = "PS评分",
  "Response_factor" = "治疗反应",
  "Liver_factor" = "肝转移",
  "Brain_factor" = "脑转移",
  "Bone_factor" = "骨转移",
  "Metastatic_factor" = "转移灶数量",
  "AJCC_factor" = "AJCC分期",
  "PCI_factor" = "预防性全脑放疗",
  "Immunocycle_factor" = "免疫治疗周期",
  "Immunoagent_factor" = "免疫药物类型",        # 添加缺失的标签
  "Immunomaintenance_factor" = "免疫维持治疗",
  "Immunomaintenancecycle_factor" = "免疫维持治疗周期",
  "Chemocycle_factor" = "化疗周期",
  "Thoracic_relapse_factor" = "胸部复发",
  "GLR_factor" = "GLR",
  "Hyponatremia_factor" = "低钠血症",
  "LDH_factor" = "LDH",
  "NLR_factor" = "NLR",
  "Radiotech_factor"= "Radiotech"
)

# 检查哪些变量在analysis_data中不存在
existing_vars <- single_factor_vars[single_factor_vars %in% colnames(analysis_data)]
if (length(existing_vars) != length(single_factor_vars)) {
  missing_vars <- setdiff(single_factor_vars, existing_vars)
  cat("\n警告: 以下变量在analysis_data中不存在:\n")
  cat(paste(missing_vars, collapse = ", "))
  cat("\n将使用实际存在的", length(existing_vars), "个变量进行分析\n")
}

cat("总共", length(existing_vars), "个变量需要进行单因素分析\n")

# 创建存储结果的列表
univariate_results <- list()

# 循环对每个变量进行单因素Cox回归分析
for (var in existing_vars) {
  cat(sprintf("\n分析变量: %s (%s)\n", var, variable_labels[[var]]))
  
  # 检查变量是否有足够的非缺失值
  valid_data <- analysis_data[!is.na(analysis_data[[var]]), ]
  
  if (nrow(valid_data) < 10) {
    cat(sprintf("  变量%s样本量不足，跳过\n", var))
    next
  }
  
  # 创建生存对象（PFS/OS）
  surv_obj_single <- Surv(time = valid_data$`OS months`, 
                          event = valid_data$status_OS)
  
  # 创建公式：变量单独对生存的影响
  formula_str <- paste0("surv_obj_single ~ ", var)
  
  # 执行单因素Cox回归
  cox_model_single <- tryCatch({
    coxph(as.formula(formula_str), data = valid_data)
  }, error = function(e) {
    cat(sprintf("  变量%s的Cox模型拟合失败: %s\n", var, e$message))
    return(NULL)
  })
  
  if (!is.null(cox_model_single)) {
    # 提取结果
    cox_summary <- summary(cox_model_single)
    
    # 获取系数数量
    n_coef <- length(coef(cox_model_single))
    
    if (n_coef == 1) {
      # 二分类变量（只有1个系数）
      hr <- exp(coef(cox_model_single))
      ci <- exp(confint(cox_model_single))
      p_value <- cox_summary$coefficients[1, 5]
      
      # 获取变量标签和水平
      var_label <- variable_labels[[var]]
      level_names <- levels(valid_data[[var]])
      
      if (length(level_names) == 2) {
        # 二分类变量：报告第2水平 vs 第1水平
        comparison <- paste(level_names[2], "vs", level_names[1])
        
        result <- data.frame(
          变量 = var_label,
          水平 = comparison,
          HR = round(hr, 3),
          CI_下限 = round(ci[1], 3),
          CI_上限 = round(ci[2], 3),
          P值 = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
          stringsAsFactors = FALSE
        )
        
        univariate_results[[length(univariate_results) + 1]] <- result
        cat(sprintf("  分析完成: %s\n", comparison))
      }
    } else if (n_coef > 1) {
      # 多分类变量（3个或更多水平，有多个系数）
      var_label <- variable_labels[[var]]
      level_names <- levels(valid_data[[var]])
      
      # 对于每个非参考水平（第2、3...水平）
      for (i in 1:n_coef) {
        hr <- exp(coef(cox_model_single)[i])
        ci <- exp(confint(cox_model_single)[i, ])
        p_value <- cox_summary$coefficients[i, 5]
        
        # 比较：第i+1个水平 vs 第1个水平（参考水平）
        if (i + 1 <= length(level_names)) {
          comparison <- paste(level_names[i + 1], "vs", level_names[1])
        } else {
          comparison <- paste("Level", i + 1, "vs Level 1")
        }
        
        result <- data.frame(
          变量 = ifelse(i == 1, var_label, ""),  # 只在第一行显示变量名
          水平 = comparison,
          HR = round(hr, 3),
          CI_下限 = round(ci[1], 3),
          CI_上限 = round(ci[2], 3),
          P值 = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
          stringsAsFactors = FALSE
        )
        
        univariate_results[[length(univariate_results) + 1]] <- result
      }
      cat(sprintf("  分析完成: %d个水平比较\n", n_coef))
    } else if (n_coef == 0) {
      # 可能只有一个水平的变量
      cat(sprintf("  变量%s只有一个水平，无法进行Cox回归\n", var))
    }
  }
}

# 检查是否有分析结果
if (length(univariate_results) == 0) {
  cat("\n警告: 没有成功完成任何单因素分析\n")
  stop("单因素分析失败，请检查数据和变量")
}

# 合并所有单因素分析结果
univariate_df <- do.call(rbind, univariate_results)

# 添加HR (95% CI)格式化列
univariate_df$HR_95CI <- sprintf("%.2f (%.2f-%.2f)", 
                                 univariate_df$HR, 
                                 univariate_df$CI_下限, 
                                 univariate_df$CI_上限)

# 重新排列列顺序
univariate_final <- univariate_df[, c("变量", "水平", "HR", "CI_下限", "CI_上限", "HR_95CI", "P值")]


cat("\n=== 单因素Cox回归分析结果 ===\n")
print(univariate_final)

# ===================== 自动识别显著变量并进行多因素分析 =====================

# 提取P值小于0.05的显著变量
cat("\n=== 识别单因素分析中显著的变量(P < 0.05) ===\n")

# 提取P值的数值形式
extract_p_value <- function(p_text) {
  if (is.na(p_text)) return(NA)
  if (p_text == "<0.001") {
    return(0.0001)
  } else {
    return(as.numeric(p_text))
  }
}

# 应用函数提取P值
p_values_numeric <- sapply(univariate_final$P值, extract_p_value)

# 找出P值小于0.05的行
significant_rows <- which(p_values_numeric < 0.05)

if (length(significant_rows) > 0) {
  # 获取显著的变量名（注意：多分类变量可能有多行，但只有第一行有变量名）
  significant_vars <- univariate_final[significant_rows, ]
  
  # 提取变量名（对于多分类变量的后续行，需要向前填充）
  for (i in 1:nrow(significant_vars)) {
    if (significant_vars$变量[i] == "") {
      # 向前查找最近的非空变量名
      for (j in i:1) {
        if (significant_vars$变量[j] != "") {
          significant_vars$变量[i] <- significant_vars$变量[j]
          break
        }
      }
    }
  }
  
  # 获取唯一的显著变量名
  unique_sig_vars <- unique(significant_vars$变量)
  
  cat("发现", length(unique_sig_vars), "个显著变量:\n")
  for (i in 1:length(unique_sig_vars)) {
    cat(sprintf("%d. %s\n", i, unique_sig_vars[i]))
  }
  
  # ===================== 创建多因素Cox回归模型 =====================
  cat("\n=== 开始多因素Cox回归分析 ===\n")
  
  # 创建反向映射：从变量标签到变量名
  label_to_var <- list()
  for (var_name in names(variable_labels)) {
    label <- variable_labels[[var_name]]
    label_to_var[[label]] <- var_name
  }
  
  # 准备多因素分析的变量
  multiv_var_names <- c()
  
  for (label in unique_sig_vars) {
    if (label %in% names(label_to_var)) {
      var_name <- label_to_var[[label]]
      if (var_name %in% colnames(analysis_data)) {
        multiv_var_names <- c(multiv_var_names, var_name)
        cat(sprintf("添加变量: %s -> %s\n", label, var_name))
      }
    }
  }
  
  # 添加TRT_factor到多因素分析中（即使它不是显著的）
  if (!"Radiodose_factor" %in% multiv_var_names) {
    multiv_var_names <- c("Radiodose_factor", multiv_var_names)
    cat("添加主要研究变量: Radiodose_factor\n")
  }
  
  cat("\n多因素分析包含的变量:", paste(multiv_var_names, collapse = ", "), "\n")
  
  # 创建包含所有必需变量的完整数据集
  cat("\n正在准备多因素分析数据集...\n")
  
  # 选择需要的变量列
  required_vars <- c("OS months", "status_OS", multiv_var_names)
  
  # 检查哪些变量在数据集中存在
  available_vars <- required_vars[required_vars %in% colnames(analysis_data)]
  missing_vars <- setdiff(required_vars, available_vars)
  
  if (length(missing_vars) > 0) {
    cat("警告: 以下变量在数据集中不存在:", paste(missing_vars, collapse = ", "), "\n")
    cat("将使用可用的变量进行分析\n")
  }
  
  # 创建分析数据集（删除缺失值）
  multiv_data <- analysis_data[, available_vars]
  
  # 删除任何变量的缺失值
  complete_cases <- complete.cases(multiv_data)
  multiv_data_complete <- multiv_data[complete_cases, ]
  
  cat("原始数据行数:", nrow(analysis_data), "\n")
  cat("完整数据行数（无缺失值）:", nrow(multiv_data_complete), "\n")
  cat("删除了", nrow(analysis_data) - nrow(multiv_data_complete), "行有缺失值的数据\n")
  
  # 检查每个变量的样本量
  cat("\n各变量在完整数据集中的分布:\n")
  for (var in multiv_var_names) {
    if (var %in% colnames(multiv_data_complete)) {
      if (is.factor(multiv_data_complete[[var]])) {
        freq_table <- table(multiv_data_complete[[var]])
        cat(sprintf("%s: ", var))
        for (i in 1:length(freq_table)) {
          cat(names(freq_table)[i], "=", freq_table[i])
          if (i < length(freq_table)) cat(", ")
        }
        cat("\n")
      } else {
        cat(sprintf("%s: 数值型变量, 范围 [%.2f, %.2f]\n", 
                    var, min(multiv_data_complete[[var]], na.rm = TRUE),
                    max(multiv_data_complete[[var]], na.rm = TRUE)))
      }
    }
  }
  
  # 构建多因素公式
  formula_multiv <- as.formula(paste("Surv(`OS months`, status_OS) ~", 
                                     paste(multiv_var_names, collapse = " + ")))
  
  # 执行多因素Cox回归
  cat("\n正在拟合多因素Cox回归模型...\n")
  multiv_cox <- tryCatch({
    coxph(formula_multiv, data = multiv_data_complete)
  }, error = function(e) {
    cat("多因素Cox回归失败:", e$message, "\n")
    
    # 尝试诊断问题
    cat("\n尝试诊断问题...\n")
    
    # 检查每个变量是否有足够的变异
    for (var in multiv_var_names) {
      if (var %in% colnames(multiv_data_complete)) {
        if (is.factor(multiv_data_complete[[var]])) {
          freq <- table(multiv_data_complete[[var]])
          if (any(freq == 0)) {
            cat(sprintf("警告: 变量 %s 有空的水平: %s\n", 
                        var, paste(names(freq)[freq == 0], collapse = ", ")))
          }
          if (length(freq) < 2) {
            cat(sprintf("警告: 变量 %s 只有一个水平，无法用于Cox回归\n", var))
          }
        }
      }
    }
    
    return(NULL)
  })
  
  if (!is.null(multiv_cox)) {
    multiv_summary <- summary(multiv_cox)
    
    cat("\n=== 多因素Cox回归分析结果 ===\n")
    print(multiv_summary)
    
    # 提取多因素分析结果
    multiv_coef <- coef(multiv_cox)
    multiv_hr <- exp(multiv_coef)
    multiv_ci <- exp(confint(multiv_cox))
    multiv_p <- multiv_summary$coefficients[, "Pr(>|z|)"]
    
    # 创建多因素分析结果表格
    multiv_results <- data.frame(
      变量 = character(),
      水平 = character(),
      HR = numeric(),
      CI_下限 = numeric(),
      CI_上限 = numeric(),
      HR_95CI = character(),
      P值 = character(),
      stringsAsFactors = FALSE
    )
    
    # 处理每个变量
    for (i in 1:length(multiv_var_names)) {
      var_name <- multiv_var_names[i]
      
      # 查找这个变量在多因素结果中的位置
      var_in_results <- grep(paste0("^", var_name), names(multiv_coef))
      
      if (length(var_in_results) > 0) {
        for (j in var_in_results) {
          # 获取变量在数据中的水平
          if (var_name %in% colnames(multiv_data_complete)) {
            var_data <- multiv_data_complete[[var_name]]
            if (is.factor(var_data)) {
              level_names <- levels(var_data)
              
              # 确定比较的水平
              if (length(level_names) == 2) {
                # 二分类变量
                comparison <- paste(level_names[2], "vs", level_names[1])
              } else if (length(level_names) > 2) {
                # 多分类变量：需要确定是哪个水平与参考水平比较
                coef_name <- names(multiv_coef)[j]
                # 从系数名中提取水平信息
                level_match <- regmatches(coef_name, regexpr(paste(level_names, collapse="|"), coef_name))
                if (length(level_match) > 0) {
                  comparison <- paste(level_match, "vs", level_names[1])
                } else {
                  comparison <- names(multiv_coef)[j]
                }
              } else {
                comparison <- names(multiv_coef)[j]
              }
            } else {
              comparison <- var_name
            }
          } else {
            comparison <- names(multiv_coef)[j]
          }
          
          # 创建结果行
          result_row <- data.frame(
            变量 = ifelse(j == var_in_results[1], variable_labels[[var_name]], ""),
            水平 = comparison,
            HR = round(multiv_hr[j], 3),
            CI_下限 = round(multiv_ci[j, 1], 3),
            CI_上限 = round(multiv_ci[j, 2], 3),
            HR_95CI = sprintf("%.2f (%.2f-%.2f)", 
                              round(multiv_hr[j], 2), 
                              round(multiv_ci[j, 1], 2), 
                              round(multiv_ci[j, 2], 2)),
            P值 = ifelse(multiv_p[j] < 0.001, "<0.001", sprintf("%.3f", multiv_p[j])),
            stringsAsFactors = FALSE
          )
          
          multiv_results <- rbind(multiv_results, result_row)
        }
      }
    }
    
    cat("\n=== 多因素Cox回归分析结果（格式化） ===\n")
    print(multiv_results)
    
    # ===================== 导出分析结果 =====================
    
    # 安装并加载openxlsx包用于导出Excel
    if (!require(openxlsx)) {
      install.packages("openxlsx")
      library(openxlsx)
    }
    
    # 创建一个新的工作簿
    wb <- createWorkbook()
    
    # 添加单因素分析结果
    addWorksheet(wb, "单因素分析_OS")
    writeData(wb, sheet = "单因素分析_OS", univariate_final, startRow = 1)
    
    # 添加多因素分析结果
    addWorksheet(wb, "多因素分析_OS")
    writeData(wb, sheet = "多因素分析_OS", multiv_results, startRow = 1)
    
    # 添加完整多因素数据集信息
    addWorksheet(wb, "多因素数据集信息")
    dataset_info <- data.frame(
      项目 = c("原始数据行数", "完整数据行数", "删除行数", "使用变量数"),
      值 = c(nrow(analysis_data), 
            nrow(multiv_data_complete), 
            nrow(analysis_data) - nrow(multiv_data_complete),
            length(multiv_var_names))
    )
    writeData(wb, sheet = "多因素数据集信息", dataset_info, startRow = 1)
    
    # 保存工作簿
    output_file <- "C:/Users/张圣欣/Desktop/Cox回归分析结果.xlsx"
    saveWorkbook(wb, output_file, overwrite = TRUE)
    
    cat(sprintf("\n分析结果已保存到: %s\n", output_file))
    cat("文件中包含以下工作表:\n")
    cat("1. 单因素分析_PFS - 单因素Cox回归结果\n")
    cat("2. 多因素分析_PFS - 多因素Cox回归结果\n")
    cat("3. 多因素数据集信息 - 数据清洗和样本量信息\n")
    
  } else {
    cat("\n多因素Cox回归分析失败\n")
    
    # 尝试使用更简单的方法：逐步回归
    cat("\n尝试使用逐步回归方法...\n")
    
    # 创建完整的生存对象
    surv_obj_full <- Surv(time = multiv_data_complete$`PFS months`, 
                          event = multiv_data_complete$status)
    
    # 使用逐步回归
    try_stepwise <- tryCatch({
      # 创建包含所有变量的完整模型
      full_formula <- as.formula(paste("surv_obj_full ~", paste(multiv_var_names, collapse = " + ")))
      full_model <- coxph(full_formula, data = multiv_data_complete)
      
      # 逐步回归（向后）
      step_model <- step(full_model, direction = "backward", trace = 0)
      
      cat("逐步回归模型摘要:\n")
      print(summary(step_model))
      
    }, error = function(e) {
      cat("逐步回归也失败:", e$message, "\n")
      return(NULL)
    })
  }
  
} else {
  cat("\n没有发现显著的变量(P < 0.05)，跳过多因素分析\n")
}




# ===================== 亚组分析（添加事件数/总人数列） =====================
analysis_data <- read_excel("C:/Users/张圣欣/Desktop/最终重新整合数据12.6.xlsx")

# 检查生存数据变量是否存在
cat("检查生存数据变量是否存在:\n")
cat("PFS_time:", "PFS_time" %in% colnames(analysis_data), "\n")
cat("PFS_event:", "PFS_event" %in% colnames(analysis_data), "\n")
cat("OS_time:", "OS_time" %in% colnames(analysis_data), "\n")
cat("OS_event:", "OS_event" %in% colnames(analysis_data), "\n")

# 根据实际数据情况调整生存时间和状态变量名称
if ("PFS_time" %in% colnames(analysis_data) && "PFS_event" %in% colnames(analysis_data)) {
  analysis_data$PFS_time_var <- analysis_data$PFS_time
  analysis_data$PFS_event_var <- analysis_data$PFS_event
  cat("使用PFS_time和PFS_event作为PFS数据\n")
} else if ("PFS months" %in% colnames(analysis_data) && "status_num" %in% colnames(analysis_data)) {
  analysis_data$PFS_time_var <- analysis_data$`PFS months`
  analysis_data$PFS_event_var <- analysis_data$status_num
  cat("使用PFS months和status_num作为PFS数据\n")
}

if ("OS_time" %in% colnames(analysis_data) && "OS_event" %in% colnames(analysis_data)) {
  analysis_data$OS_time_var <- analysis_data$OS_time
  analysis_data$OS_event_var <- analysis_data$OS_event
  cat("使用OS_time和OS_event作为OS数据\n")
} else if ("OS months" %in% colnames(analysis_data) && "status_num" %in% colnames(analysis_data)) {
  analysis_data$OS_time_var <- analysis_data$`OS months`
  analysis_data$OS_event_var <- analysis_data$status_num
  cat("使用OS months和status_num作为OS数据\n")
}




if (!"Radiodose_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiodose_factor <- factor(analysis_data$Radiodose, # 这里需要先有Radiodose_num这个数值分类变量
                                           levels = c(1, 2, 3, 4, 5),
                                           labels = c(
                                             "Palliative/Low-Dose (≤30Gy/≤10f)",
                                             "Moderate-Dose Definitive (~45-50Gy)",
                                             "Standard-Dose Definitive (~60Gy/30f)",
                                             "High-Dose Definitive (≥66Gy)",
                                             "Individualized/Other"
                                           ))
}


if (!"TRT4C_factor" %in% colnames(analysis_data)) {
  analysis_data$TRT4C_factor <- factor(analysis_data$cTRT_initial_cycle, 
                                       levels = c(1, 2),
                                       labels = c("≤ 4C", ">4C"))
}


if (!"Radiotech_factor" %in% colnames(analysis_data)) {
  analysis_data$Radiotech_factor <- factor(analysis_data$Radiotech,
                                           levels = c(1, 2, 3, 4, 5, 6),
                                           labels = c("VMAT", 
                                                      "VMAT+IGRT", 
                                                      "IMRT", 
                                                      "IMRT+IGRT", 
                                                      "SBRT", 
                                                      "Not reported"
                                           ))
}





# 创建年龄分组（如果原始数据中没有）
if (!"Age_group" %in% colnames(analysis_data)) {
  analysis_data$Age_group <- factor(analysis_data$Age, 
                                    levels = c(1, 2, 3),
                                    labels = c("45-60", "60-75", "75+"))
}

# 创建性别变量（如果原始数据中没有）
if (!"Sex_factor" %in% colnames(analysis_data)) {
  analysis_data$Sex_factor <- factor(analysis_data$Sex,
                                     levels = c(0, 1),
                                     labels = c("Male", "Female"))
}


if (!"Smoking_factor" %in% colnames(analysis_data)) {
  analysis_data$Smoking_factor <- factor(analysis_data$Smoking,
                                         levels = c(0, 1),
                                         labels = c("No smoking", "smoking"))
}

if (!"drinking_factor" %in% colnames(analysis_data)) {
  analysis_data$drinking_factor <- factor(analysis_data$drinking,
                                          levels = c(0, 1),
                                          labels = c("No drinking", "drinking"))
}



if (!"Family_factor" %in% colnames(analysis_data)) {
  analysis_data$Family_factor <- factor(analysis_data$Family,
                                        levels = c(0, 1),
                                        labels = c("No family history", "family history"))
}


if (!"BMI_factor" %in% colnames(analysis_data)) {
  analysis_data$BMI_factor <- factor(analysis_data$BMI,
                                     levels = c(0, 1),
                                     labels = c("BMI <25", "BMI≥25"))
}



if (!"T_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$T_stage_factor <- factor(analysis_data$T_stage,
                                         levels = c(0, 1),
                                         labels = c("T1-T2", "T3-T4"))
}


if (!"N_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$N_stage_factor <- factor(analysis_data$N_stage,
                                         levels = c(0, 1),
                                         labels = c("N1-N2", "N3-N4"))
}



if (!"M_stage_factor" %in% colnames(analysis_data)) {
  analysis_data$M_stage_factor <- factor(analysis_data$M_stage,
                                         levels = c(0, 1),
                                         labels = c("M0", "M1"))
}

# 创建PS评分变量（如果原始数据中没有）
if (!"PS_factor" %in% colnames(analysis_data)) {
  analysis_data$PS_factor <- factor(analysis_data$PS,
                                    levels = c(0, 1),
                                    labels = c("0-1", "≥2"))
}




# 创建Response评分变量（如果原始数据中没有）
if (!"Response_factor" %in% colnames(analysis_data)) {
  analysis_data$Response_factor <- factor(analysis_data$Response,
                                          levels = c(0, 1),
                                          labels = c("PR/CR", "SD"))
}



# 创建Liver转移变量
if (!"Liver_factor" %in% colnames(analysis_data)) {
  analysis_data$Liver_factor <- factor(analysis_data$Liver,
                                       levels = c(0, 1),
                                       labels = c("No liver metastasis", "Liver metastasis"))
}



# 创建Brain转移变量
if (!"Brain_factor" %in% colnames(analysis_data)) {
  analysis_data$Brain_factor <- factor(analysis_data$Brain,
                                       levels = c(0, 1),
                                       labels = c("No brain metastasis", "Brain metastasis"))
}

# 创建Bone转移变量
if (!"Bone_factor" %in% colnames(analysis_data)) {
  analysis_data$Bone_factor <- factor(analysis_data$Bone,
                                      levels = c(0, 1),
                                      labels = c("No bone metastasis", "Bone  metastasis"))
}



# 创建转移灶数量变量
if (!"Metastatic_factor" %in% colnames(analysis_data)) {
  analysis_data$Metastatic_factor <- factor(analysis_data$Metastatic,
                                            levels = c(0, 1),
                                            labels = c("≤1", ">1"))
}

# 创建AJCC变量
if (!"AJCC_factor" %in% colnames(analysis_data)) {
  analysis_data$AJCC_factor <- factor(analysis_data$AJCC,
                                      levels = c(0, 1),
                                      labels = c("III", "IV"))
}


# 创建PCI变量
if (!"PCI_factor" %in% colnames(analysis_data)) {
  analysis_data$PCI_factor <- factor(analysis_data$PCI,
                                     levels = c(0, 1),
                                     labels = c("Non-PCI", "PCI"))
}




if (!"Immunocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunocycle_factor <- factor(analysis_data$Immunocycle,
                                             levels = c(0, 1),
                                             labels = c("Immunotherapy ≤ 6C", "Immunotherapy > 6C"))
}



if (!"Immunoagent_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunoagent_factor <- factor(analysis_data$Immunoagent,
                                             levels = c(1, 2, 3, 4),
                                             labels = c("Atezolizumab", "Serplulimab",
                                                        "Durvalumab", "Adebrelimab"))
}



if (!"Immunomaintenance_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenance_factor <- factor(analysis_data$Immunomaintenance,
                                                   levels = c(0, 1),
                                                   labels = c("No immunomaintenance", "Immunomaintenance"))
}

if (!"Immunomaintenancecycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Immunomaintenancecycle_factor <- factor(analysis_data$Immunomaintenancecycle,
                                                        levels = c(0, 1, 2),
                                                        labels = c("Immunomaintenancecycle ≤ 6C", "Immunomaintenancecycle > 6C",
                                                                   "Unknown"))
}


if (!"Chemocycle_factor" %in% colnames(analysis_data)) {
  analysis_data$Chemocycle_factor <- factor(analysis_data$Chemocycle,
                                            levels = c(0, 1),
                                            labels = c("Chemotherapy ≤ 4C", "Chemotherapy >4C"))
}





if (!"Thoracic_relapse_factor" %in% colnames(analysis_data)) {
  analysis_data$Thoracic_relapse_factor <- factor(analysis_data$Thoracic_relapse,
                                                  levels = c(0, 1),
                                                  labels = c("No Thoracic_relapse", "Thoracic_relapse"))
}






if (!"GLR_factor" %in% colnames(analysis_data)) {
  analysis_data$GLR_factor <- factor(analysis_data$GLR,
                                     levels = c(0, 1, 2),
                                     labels = c("GLR ≤2.7", "GLR >2.7","unknown"))
}


if (!"Hyponatremia_factor" %in% colnames(analysis_data)) {
  analysis_data$Hyponatremia_factor <- factor(analysis_data$Hyponatremia,
                                              levels = c(0, 1),
                                              labels = c("No-Hyponatremia", "Hyponatremia"))
}


if (!"LDH_factor" %in% colnames(analysis_data)) {
  analysis_data$LDH_factor <- factor(analysis_data$LDH,
                                     levels = c(0, 1, 2),
                                     labels = c("LDH≤250", "LDH >250","unknown"))
}

if (!"NLR_factor" %in% colnames(analysis_data)) {
  analysis_data$NLR_factor <- factor(analysis_data$NLR,
                                     levels = c(0, 1, 2),
                                     labels = c("NLR≤3", "NLR>3","unknown" ))
}







# ===================== 定义亚组分析函数（添加事件数/总人数） =====================
perform_subgroup_analysis_with_events <- function(data, time_var, event_var, endpoint_name) {
  cat(sprintf("\n=== 开始%s亚组分析（包含事件数/总人数） ===\n", endpoint_name))
  
  # 定义需要进行亚组分析的变量
  subgroup_vars <- c(
    "Radiodose_factor",          # 治疗分组
    "Radiotech_factor",
    "TRT4C_factor",
    "Age_group",                 # 年龄分组
    "Sex_factor",                # 性别
    "Smoking_factor",            # 吸烟状态
    "drinking_factor",           # 饮酒状态
    "Family_factor",             # 家族史
    "BMI_factor",                # BMI分组
    "T_stage_factor",            # T分期
    "N_stage_factor",            # N分期
    "M_stage_factor",            # M分期
    "PS_factor",                 # PS评分
    "Response_factor",           # 治疗反应
    "Liver_factor",              # 肝转移
    "Brain_factor",              # 脑转移
    "Bone_factor",               # 骨转移
    "Metastatic_factor",         # 转移灶数量
    "AJCC_factor",               # AJCC分期
    "PCI_factor",                # 预防性全脑放疗
    "Immunocycle_factor",        # 免疫治疗周期
    "Immunoagent_factor",        # 免疫药物
    "Immunomaintenance_factor",  # 免疫维持治疗
    "Immunomaintenancecycle_factor",  # 免疫维持治疗周期
    "Chemocycle_factor",         # 化疗周期
    "Thoracic_relapse_factor",   # 胸部复发
    "GLR_factor",                # GLR
    "Hyponatremia_factor",       # 低钠血症
    "LDH_factor",                # LDH
    "NLR_factor",                # NLR
  )
  
  # 只保留实际存在的变量
  existing_vars <- subgroup_vars[subgroup_vars %in% colnames(data)]
  cat("实际存在的亚组变量:", paste(existing_vars, collapse = ", "), "\n")
  
  # 创建空列表存储结果
  subgroup_results <- list()
  interaction_results <- list()
  
  # 循环进行每个亚组的Cox回归分析
  for (var in existing_vars) {
    cat(sprintf("\n  分析亚组: %s\n", var))
    
    # 获取该变量的所有水平（排除NA）
    var_levels <- unique(data[[var]])
    var_levels <- var_levels[!is.na(var_levels)]
    
    # 对每个水平进行分析
    for (level in var_levels) {
      # 筛选该亚组的数据
      subgroup_data <- data[!is.na(data[[var]]) & data[[var]] == level, ]
      
      # 检查样本量
      if (nrow(subgroup_data) < 10) {
        cat(sprintf("    水平: %s - 样本量不足，跳过\n", level))
        next
      }
      
      # 检查两组样本量
      group_counts <- table(subgroup_data$TRT_factor)
      if (length(group_counts) < 2 || any(group_counts < 5)) {
        cat(sprintf("    水平: %s - 分组样本量不足，跳过\n", level))
        next
      }
      
      # 计算每个组的事件数
      # cTRT组事件数
      trt_events <- sum(subgroup_data[subgroup_data$TRT_factor == "cTRT", ][[event_var]], na.rm = TRUE)
      trt_total <- group_counts["cTRT"]
      trt_events_patients <- sprintf("%d/%d", trt_events, trt_total)
      
      # No-cTRT组事件数
      no_trt_events <- sum(subgroup_data[subgroup_data$TRT_factor == "No-cTRT", ][[event_var]], na.rm = TRUE)
      no_trt_total <- group_counts["No-cTRT"]
      no_trt_events_patients <- sprintf("%d/%d", no_trt_events, no_trt_total)
      
      # 创建生存对象
      surv_obj_sub <- Surv(time = subgroup_data[[time_var]], 
                           event = subgroup_data[[event_var]])
      
      # 单因素Cox回归（仅包含TRT_factor）
      cox_model <- tryCatch({
        coxph(surv_obj_sub ~ TRT_factor, data = subgroup_data)
      }, error = function(e) {
        cat(sprintf("    水平: %s - Cox模型拟合失败: %s\n", level, e$message))
        return(NULL)
      })
      
      if (!is.null(cox_model)) {
        # 提取结果
        cox_summary <- summary(cox_model)
        hr <- exp(coef(cox_model))
        ci <- exp(confint(cox_model))
        p_value <- cox_summary$coefficients[1, 5]
        
        # 计算中位生存时间
        km_fit_sub <- survfit(surv_obj_sub ~ TRT_factor, data = subgroup_data)
        median_surv <- surv_median(km_fit_sub)
        
        # 获取变量标签
        var_label <- var
        
        # 存储结果 - 现在包含事件数/总人数
        result <- data.frame(
          亚组变量 = var_label,
          亚组水平 = as.character(level),
          TRT组_事件数_总人数 = trt_events_patients,
          NoTRT组_事件数_总人数 = no_trt_events_patients,
          TRT组样本量 = as.numeric(trt_total),
          NoTRT组样本量 = as.numeric(no_trt_total),
          TRT组事件数 = as.numeric(trt_events),
          NoTRT组事件数 = as.numeric(no_trt_events),
          总样本量 = nrow(subgroup_data),
          HR值 = round(hr, 3),
          CI下限 = round(ci[1], 3),
          CI上限 = round(ci[2], 3),
          P值 = ifelse(p_value < 0.001, "<0.001", 
                      sprintf("%.3f", p_value)),
          TRT组中位生存时间 = ifelse(!is.na(median_surv$median[2]), 
                              round(median_surv$median[2], 1), 
                              ifelse(!is.na(median_surv$median[1]), 
                                     round(median_surv$median[1], 1), NA)),
          NoTRT组中位生存时间 = ifelse(!is.na(median_surv$median[1]), 
                                round(median_surv$median[1], 1), NA),
          终点 = endpoint_name,
          stringsAsFactors = FALSE
        )
        
        # 添加HR的95%CI字符串
        result$HR_95CI <- sprintf("%.2f (%.2f-%.2f)", result$HR值, result$CI下限, result$CI上限)
        
        subgroup_results[[length(subgroup_results) + 1]] <- result
        cat(sprintf("    水平: %s - 分析完成 (cTRT: %s, No-cTRT: %s)\n", 
                    level, trt_events_patients, no_trt_events_patients))
      }
    }
    
    # 计算交互作用
    if (nrow(data[!is.na(data[[var]]), ]) >= 20) {
      temp_data <- data[!is.na(data[[var]]), ]
      # 将因子变量转换为数值
      temp_data$interaction_var <- as.numeric(factor(temp_data[[var]]))
      
      surv_obj_temp <- Surv(time = temp_data[[time_var]], 
                            event = temp_data[[event_var]])
      
      interaction_model <- tryCatch({
        coxph(surv_obj_temp ~ TRT_factor * interaction_var, 
              data = temp_data)
      }, error = function(e) {
        return(NULL)
      })
      
      if (!is.null(interaction_model)) {
        cox_summary <- summary(interaction_model)
        # 检查交互项是否存在
        if ("TRT_factorcTRT:interaction_var" %in% rownames(cox_summary$coefficients)) {
          interaction_p <- cox_summary$coefficients["TRT_factorcTRT:interaction_var", "Pr(>|z|)"]
          
          if (!is.na(interaction_p)) {
            var_label <- var
            
            interaction_result <- data.frame(
              亚组变量 = var_label,
              交互作用P值 = ifelse(interaction_p < 0.001, "<0.001", 
                              sprintf("%.3f", interaction_p)),
              终点 = endpoint_name,
              stringsAsFactors = FALSE
            )
            interaction_results[[length(interaction_results) + 1]] <- interaction_result
          }
        }
      }
    }
  }
  
  # 合并结果
  if (length(subgroup_results) > 0) {
    subgroup_df <- do.call(rbind, subgroup_results)
  } else {
    subgroup_df <- NULL
  }
  
  if (length(interaction_results) > 0) {
    interaction_df <- do.call(rbind, interaction_results)
  } else {
    interaction_df <- NULL
  }
  
  return(list(subgroup_df = subgroup_df, interaction_df = interaction_df))
}

# ===================== 计算总体分析结果（添加事件数/总人数） =====================
calculate_overall_result_with_events <- function(data, time_var, event_var, endpoint_name) {
  cat(sprintf("\n=== 计算%s总体分析结果（包含事件数/总人数） ===\n", endpoint_name))
  
  # 创建生存对象
  surv_obj <- Surv(time = data[[time_var]], 
                   event = data[[event_var]])
  
  # 单因素Cox回归
  cox_model <- coxph(surv_obj ~ TRT_factor, data = data)
  cox_summary <- summary(cox_model)
  
  # 提取结果
  hr <- exp(coef(cox_model))
  ci <- exp(confint(cox_model))
  p_value <- cox_summary$coefficients[1, 5]
  
  # 计算中位生存时间
  km_fit <- survfit(surv_obj ~ TRT_factor, data = data)
  median_surv <- surv_median(km_fit)
  
  # 计算样本量和事件数
  overall_n <- nrow(data)
  no_trt_data <- data[data$Radiodose_factor == "No-cTRT", ]
  trt_data <- data[data$Radiodose_factor == "cTRT", ]
  
  no_trt_n <- nrow(no_trt_data)
  trt_n <- nrow(trt_data)
  
  no_trt_events <- sum(no_trt_data[[event_var]], na.rm = TRUE)
  trt_events <- sum(trt_data[[event_var]], na.rm = TRUE)
  
  no_trt_events_patients <- sprintf("%d/%d", no_trt_events, no_trt_n)
  trt_events_patients <- sprintf("%d/%d", trt_events, trt_n)
  
  # 格式化HR
  hr_formatted <- sprintf("%.2f (%.2f-%.2f)", round(hr, 3), round(ci[1], 3), round(ci[2], 3))
  
  # 创建总体结果
  overall_result <- data.frame(
    亚组变量 = "总体分析",
    亚组水平 = "全部患者",
    TRT组_事件数_总人数 = trt_events_patients,
    NoTRT组_事件数_总人数 = no_trt_events_patients,
    TRT组样本量 = trt_n,
    NoTRT组样本量 = no_trt_n,
    TRT组事件数 = trt_events,
    NoTRT组事件数 = no_trt_events,
    总样本量 = overall_n,
    HR值 = round(hr, 3),
    CI下限 = round(ci[1], 3),
    CI上限 = round(ci[2], 3),
    P值 = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
    TRT组中位生存时间 = ifelse(length(median_surv$median) >= 2, 
                        round(median_surv$median[2], 1), 
                        ifelse(length(median_surv$median) >= 1, 
                               round(median_surv$median[1], 1), NA)),
    NoTRT组中位生存时间 = ifelse(length(median_surv$median) >= 1, 
                          round(median_surv$median[1], 1), NA),
    终点 = endpoint_name,
    HR_95CI = hr_formatted,
    stringsAsFactors = FALSE
  )
  
  return(list(overall_result = overall_result, hr_formatted = hr_formatted))
}

# ===================== 执行PFS和OS亚组分析（包含事件数/总人数） =====================

# 检查PFS变量是否存在
if (exists("PFS_time_var", where = analysis_data) && exists("PFS_event_var", where = analysis_data)) {
  # 执行PFS亚组分析
  pfs_results <- perform_subgroup_analysis_with_events(
    data = analysis_data, 
    time_var = "PFS_time_var", 
    event_var = "PFS_event_var", 
    endpoint_name = "PFS"
  )
  
  # 计算PFS总体结果
  pfs_overall <- calculate_overall_result_with_events(
    data = analysis_data,
    time_var = "PFS_time_var",
    event_var = "PFS_event_var",
    endpoint_name = "PFS"
  )
  
  # 合并PFS总体结果和亚组结果
  if (!is.null(pfs_results$subgroup_df)) {
    pfs_final <- rbind(pfs_overall$overall_result, pfs_results$subgroup_df)
  } else {
    pfs_final <- pfs_overall$overall_result
  }
  
  pfs_interaction <- pfs_results$interaction_df
} else {
  cat("警告: PFS变量不存在，跳过PFS亚组分析\n")
  pfs_final <- NULL
  pfs_interaction <- NULL
}

# 检查OS变量是否存在
if (exists("OS_time_var", where = analysis_data) && exists("OS_event_var", where = analysis_data)) {
  # 执行OS亚组分析
  os_results <- perform_subgroup_analysis_with_events(
    data = analysis_data, 
    time_var = "OS_time_var", 
    event_var = "OS_event_var", 
    endpoint_name = "OS"
  )
  
  # 计算OS总体结果
  os_overall <- calculate_overall_result_with_events(
    data = analysis_data,
    time_var = "OS_time_var",
    event_var = "OS_event_var",
    endpoint_name = "OS"
  )
  
  # 合并OS总体结果和亚组结果
  if (!is.null(os_results$subgroup_df)) {
    os_final <- rbind(os_overall$overall_result, os_results$subgroup_df)
  } else {
    os_final <- os_overall$overall_result
  }
  
  os_interaction <- os_results$interaction_df
} else {
  cat("警告: OS变量不存在，跳过OS亚组分析\n")
  os_final <- NULL
  os_interaction <- NULL
}

# ===================== 导出到Excel =====================
# 加载openxlsx包
if (!require(openxlsx)) {
  install.packages("openxlsx")
  library(openxlsx)
}

# 创建工作簿
wb <- createWorkbook()

# 创建样式
style_header <- createStyle(fontSize = 11, fontColour = "black", 
                            halign = "center", valign = "center",
                            textDecoration = "bold",
                            border = "TopBottomLeftRight",
                            borderStyle = "thin",
                            fgFill = "#D9E1F2")

style_data <- createStyle(fontSize = 10, halign = "center", 
                          valign = "center",
                          border = "TopBottomLeftRight",
                          borderStyle = "thin")

style_highlight <- createStyle(fontSize = 10, halign = "center", 
                               valign = "center", fontColour = "red",
                               border = "TopBottomLeftRight",
                               borderStyle = "thin")

# 添加PFS亚组分析结果
if (!is.null(pfs_final)) {
  addWorksheet(wb, "PFS亚组分析")
  writeData(wb, sheet = "PFS亚组分析", pfs_final, 
            startRow = 1, startCol = 1)
  
  # 设置列宽
  setColWidths(wb, sheet = "PFS亚组分析", 
               cols = 1:ncol(pfs_final), 
               widths = c(15, 20, 15, 15, 12, 12, 12, 12, 10, 8, 8, 8, 8, 15, 15, 8, 15))
  
  # 应用样式
  addStyle(wb, sheet = "PFS亚组分析", style = style_header,
           rows = 1, cols = 1:ncol(pfs_final), gridExpand = TRUE)
  
  addStyle(wb, sheet = "PFS亚组分析", style = style_data,
           rows = 2:(nrow(pfs_final) + 1), cols = 1:ncol(pfs_final),
           gridExpand = TRUE)
  
  # 对P值小于0.05的行进行高亮
  for (i in 2:(nrow(pfs_final) + 1)) {
    p_value_text <- pfs_final$P值[i-1]
    if (p_value_text != "<0.001" && !is.na(as.numeric(p_value_text))) {
      if (as.numeric(p_value_text) < 0.05) {
        addStyle(wb, sheet = "PFS亚组分析", style = style_highlight,
                 rows = i, cols = 13, gridExpand = FALSE)  # P值在第13列
      }
    } else if (p_value_text == "<0.001") {
      addStyle(wb, sheet = "PFS亚组分析", style = style_highlight,
               rows = i, cols = 13, gridExpand = FALSE)
    }
  }
}

# 添加PFS交互作用检验结果
if (!is.null(pfs_interaction) && nrow(pfs_interaction) > 0) {
  addWorksheet(wb, "PFS交互作用检验")
  writeData(wb, sheet = "PFS交互作用检验", pfs_interaction, 
            startRow = 1, startCol = 1)
  
  setColWidths(wb, sheet = "PFS交互作用检验", 
               cols = 1:ncol(pfs_interaction), 
               widths = c(20, 15, 8))
  
  addStyle(wb, sheet = "PFS交互作用检验", style = style_header,
           rows = 1, cols = 1:ncol(pfs_interaction), gridExpand = TRUE)
  
  addStyle(wb, sheet = "PFS交互作用检验", style = style_data,
           rows = 2:(nrow(pfs_interaction) + 1), 
           cols = 1:ncol(pfs_interaction), gridExpand = TRUE)
  
  # 对显著交互作用进行高亮
  for (i in 2:(nrow(pfs_interaction) + 1)) {
    p_value_text <- pfs_interaction$交互作用P值[i-1]
    if (p_value_text != "<0.001" && !is.na(as.numeric(p_value_text))) {
      if (as.numeric(p_value_text) < 0.05) {
        addStyle(wb, sheet = "PFS交互作用检验", style = style_highlight,
                 rows = i, cols = 2, gridExpand = FALSE)
      }
    } else if (p_value_text == "<0.001") {
      addStyle(wb, sheet = "PFS交互作用检验", style = style_highlight,
               rows = i, cols = 2, gridExpand = FALSE)
    }
  }
}

# 添加OS亚组分析结果
if (!is.null(os_final)) {
  addWorksheet(wb, "OS亚组分析")
  writeData(wb, sheet = "OS亚组分析", os_final, 
            startRow = 1, startCol = 1)
  
  # 设置列宽
  setColWidths(wb, sheet = "OS亚组分析", 
               cols = 1:ncol(os_final), 
               widths = c(15, 20, 15, 15, 12, 12, 12, 12, 10, 8, 8, 8, 8, 15, 15, 8, 15))
  
  # 应用样式
  addStyle(wb, sheet = "OS亚组分析", style = style_header,
           rows = 1, cols = 1:ncol(os_final), gridExpand = TRUE)
  
  addStyle(wb, sheet = "OS亚组分析", style = style_data,
           rows = 2:(nrow(os_final) + 1), cols = 1:ncol(os_final),
           gridExpand = TRUE)
  
  # 对P值小于0.05的行进行高亮
  for (i in 2:(nrow(os_final) + 1)) {
    p_value_text <- os_final$P值[i-1]
    if (p_value_text != "<0.001" && !is.na(as.numeric(p_value_text))) {
      if (as.numeric(p_value_text) < 0.05) {
        addStyle(wb, sheet = "OS亚组分析", style = style_highlight,
                 rows = i, cols = 13, gridExpand = FALSE)  # P值在第13列
      }
    } else if (p_value_text == "<0.001") {
      addStyle(wb, sheet = "OS亚组分析", style = style_highlight,
               rows = i, cols = 13, gridExpand = FALSE)
    }
  }
}

# 添加OS交互作用检验结果
if (!is.null(os_interaction) && nrow(os_interaction) > 0) {
  addWorksheet(wb, "OS交互作用检验")
  writeData(wb, sheet = "OS交互作用检验", os_interaction, 
            startRow = 1, startCol = 1)
  
  setColWidths(wb, sheet = "OS交互作用检验", 
               cols = 1:ncol(os_interaction), 
               widths = c(20, 15, 8))
  
  addStyle(wb, sheet = "OS交互作用检验", style = style_header,
           rows = 1, cols = 1:ncol(os_interaction), gridExpand = TRUE)
  
  addStyle(wb, sheet = "OS交互作用检验", style = style_data,
           rows = 2:(nrow(os_interaction) + 1), 
           cols = 1:ncol(os_interaction), gridExpand = TRUE)
  
  # 对显著交互作用进行高亮
  for (i in 2:(nrow(os_interaction) + 1)) {
    p_value_text <- os_interaction$交互作用P值[i-1]
    if (p_value_text != "<0.001" && !is.na(as.numeric(p_value_text))) {
      if (as.numeric(p_value_text) < 0.05) {
        addStyle(wb, sheet = "OS交互作用检验", style = style_highlight,
                 rows = i, cols = 2, gridExpand = FALSE)
      }
    } else if (p_value_text == "<0.001") {
      addStyle(wb, sheet = "OS交互作用检验", style = style_highlight,
               rows = i, cols = 2, gridExpand = FALSE)
    }
  }
}

# 创建合并的简化结果表
if (!is.null(pfs_final) || !is.null(os_final)) {
  addWorksheet(wb, "合并简化结果")
  
  # 创建简化表格 - 包含事件数/总人数
  simple_tables <- list()
  
  if (!is.null(pfs_final)) {
    # 选择关键列用于简化结果
    pfs_simple <- pfs_final[, c("亚组变量", "亚组水平", 
                                "TRT组_事件数_总人数", "NoTRT组_事件数_总人数",
                                "HR_95CI", "P值", 
                                "TRT组中位生存时间", "NoTRT组中位生存时间")]
    pfs_simple$终点 <- "PFS"
    colnames(pfs_simple) <- c("亚组", "水平", "cTRT组 (事件/总人数)", "No-cTRT组 (事件/总人数)", 
                              "HR (95%CI)", "P值", "cTRT组中位生存(月)", "No-cTRT组中位生存(月)", "终点")
    
    # 重新排列列
    pfs_simple <- pfs_simple[, c("终点", "亚组", "水平", 
                                 "cTRT组 (事件/总人数)", "No-cTRT组 (事件/总人数)",
                                 "HR (95%CI)", "P值", 
                                 "cTRT组中位生存(月)", "No-cTRT组中位生存(月)")]
    simple_tables[["PFS"]] <- pfs_simple
  }
  
  if (!is.null(os_final)) {
    # 选择关键列用于简化结果
    os_simple <- os_final[, c("亚组变量", "亚组水平", 
                              "TRT组_事件数_总人数", "NoTRT组_事件数_总人数",
                              "HR_95CI", "P值", 
                              "TRT组中位生存时间", "NoTRT组中位生存时间")]
    os_simple$终点 <- "OS"
    colnames(os_simple) <- c("亚组", "水平", "cTRT组 (事件/总人数)", "No-cTRT组 (事件/总人数)", 
                             "HR (95%CI)", "P值", "cTRT组中位生存(月)", "No-cTRT组中位生存(月)", "终点")
    
    # 重新排列列
    os_simple <- os_simple[, c("终点", "亚组", "水平", 
                               "cTRT组 (事件/总人数)", "No-cTRT组 (事件/总人数)",
                               "HR (95%CI)", "P值", 
                               "cTRT组中位生存(月)", "No-cTRT组中位生存(月)")]
    simple_tables[["OS"]] <- os_simple
  }
  
  # 合并所有简化表
  if (length(simple_tables) > 0) {
    combined_simple <- do.call(rbind, simple_tables)
    
    writeData(wb, sheet = "合并简化结果", combined_simple, 
              startRow = 1, startCol = 1)
    
    setColWidths(wb, sheet = "合并简化结果", 
                 cols = 1:ncol(combined_simple), 
                 widths = c(8, 15, 20, 20, 20, 20, 8, 15, 15))
    
    addStyle(wb, sheet = "合并简化结果", style = style_header,
             rows = 1, cols = 1:ncol(combined_simple), gridExpand = TRUE)
    
    addStyle(wb, sheet = "合并简化结果", style = style_data,
             rows = 2:(nrow(combined_simple) + 1), cols = 1:ncol(combined_simple),
             gridExpand = TRUE)
  }
}

# 添加说明工作表
addWorksheet(wb, "说明")
instructions <- data.frame(
  项目 = c("文件说明", "PFS亚组分析", "OS亚组分析", "合并简化结果", 
         "事件数/总人数", "使用说明"),
  内容 = c(
    "本Excel文件包含了PFS和OS的亚组分析结果，包含事件数/总人数",
    "包含PFS的详细亚组分析结果，包括事件数/总人数、HR、95%CI、P值和中位生存时间",
    "包含OS的详细亚组分析结果，包括事件数/总人数、HR、95%CI、P值和中位生存时间",
    "PFS和OS亚组分析的简化合并结果，包含事件数/总人数，便于快速查看",
    "事件数/总人数：分子为发生终点事件的患者数，分母为该组总患者数。例如：20/29表示29名患者中有20人发生事件",
    "1. P值<0.05的结果已用红色高亮显示\n2. HR<1表示cTRT组风险低于No-cTRT组\n3. 事件数/总人数列显示了每个亚组中每个治疗组的事件发生情况"
  )
)

writeData(wb, sheet = "说明", instructions, startRow = 1, startCol = 1)
setColWidths(wb, sheet = "说明", cols = 1:2, widths = c(15, 50))

# 保存Excel文件
excel_file <- "C:/Users/张圣欣/Desktop/亚组分析_修正版.xlsx"
saveWorkbook(wb, excel_file, overwrite = TRUE)

# ===================== 输出分析摘要 =====================
cat("\n===================== 亚组分析完成 =====================\n")

# 加载必要的包
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)

# 获取桌面路径
get_desktop_path <- function() {
  if (.Platform$OS.type == "windows") {
    desktop_path <- file.path(Sys.getenv("USERPROFILE"), "Desktop")
    if (!dir.exists(desktop_path)) {
      desktop_path <- file.path(Sys.getenv("USERPROFILE"), "桌面")
    }
  } else {
    desktop_path <- file.path(Sys.getenv("HOME"), "Desktop")
    if (!dir.exists(desktop_path)) {
      desktop_path <- file.path(Sys.getenv("HOME"), "桌面")
    }
  }
  return(desktop_path)
}

# 设置工作目录到桌面
desktop_path <- get_desktop_path()
cat("桌面路径:", desktop_path, "\n")
setwd(desktop_path)

# 读取Excel文件
file_path <- file.path(desktop_path, "总Cox_Regression_Analysis_Results.xlsx")

# 检查文件是否存在
if (!file.exists(file_path)) {
  cat("错误: 文件未找到。请确保文件在桌面或提供完整路径。\n")
  stop("文件未找到")
}

cat("正在读取文件...\n")

# 方法2：直接读取已知范围（根据您的文件结构）
cat("\n方法2: 直接读取已知范围...\n")

# OS部分范围：根据您提供的文件内容
os_data <- read_excel(file_path, sheet = "Multivariable Analysis Details", 
                      range = "A2:G18", col_names = FALSE)
colnames(os_data) <- c("变量", "水平", "多因素_HR", "多因素_CI_下限", 
                       "多因素_CI_上限", "多因素_P值", "多因素_HR_95CI")

# PFS部分范围：根据您提供的文件内容
pfs_data <- read_excel(file_path, sheet = "Multivariable Analysis Details", 
                       range = "A22:G40", col_names = FALSE)
colnames(pfs_data) <- c("变量", "水平", "多因素_HR", "多因素_CI_下限", 
                        "多因素_CI_上限", "多因素_P值", "多因素_HR_95CI")

# 清理数据
clean_data <- function(data) {
  # 移除完全为NA的行
  data <- data[!apply(is.na(data), 1, all), ]
  
  # 转换为数值型
  data$多因素_HR <- as.numeric(data$多因素_HR)
  data$多因素_CI_下限 <- as.numeric(data$多因素_CI_下限)
  data$多因素_CI_上限 <- as.numeric(data$多因素_CI_上限)
  data$多因素_P值 <- as.numeric(data$多因素_P值)
  
  return(data)
}

os_data_clean <- clean_data(os_data)
pfs_data_clean <- clean_data(pfs_data)

cat("\nOS数据清理后行数:", nrow(os_data_clean), "\n")
cat("OS变量列表:\n")
print(os_data_clean$变量)

cat("\nPFS数据清理后行数:", nrow(pfs_data_clean), "\n")
cat("PFS变量列表:\n")
print(pfs_data_clean$变量)

# E-value计算函数
calculate_evalue <- function(hr, ci_lower = NULL, ci_upper = NULL) {
  if (is.na(hr) || hr <= 0) {
    return(list(e_value_point = NA, e_value_ci = NA))
  }
  
  # 如果HR < 1，取倒数
  hr_for_calc <- ifelse(hr >= 1, hr, 1/hr)
  
  # 计算E-value点估计
  e_value_point <- hr_for_calc + sqrt(hr_for_calc * (hr_for_calc - 1))
  
  # 计算置信区间的E-value
  e_value_ci <- NA
  if (hr >= 1 && !is.na(ci_lower) && ci_lower > 0) {
    ci_lower_for_calc <- ci_lower
    e_value_ci <- ci_lower_for_calc + sqrt(ci_lower_for_calc * (ci_lower_for_calc - 1))
  } else if (hr < 1 && !is.na(ci_upper) && ci_upper > 0) {
    ci_upper_for_calc <- 1/ci_upper
    e_value_ci <- ci_upper_for_calc + sqrt(ci_upper_for_calc * (ci_upper_for_calc - 1))
  }
  
  return(list(e_value_point = e_value_point, e_value_ci = e_value_ci))
}

# 分析E-value
analyze_evalues <- function(data, outcome_type) {
  results <- data.frame()
  
  cat("\n正在分析", outcome_type, "数据，共有", nrow(data), "行\n")
  
  for (i in 1:nrow(data)) {
    row <- data[i, ]
    
    # 检查是否为有效数据
    if (!is.na(row$多因素_HR) && !is.na(row$多因素_P值) && 
        !is.na(row$多因素_CI_下限) && !is.na(row$多因素_CI_上限)) {
      
      # 检查是否显著
      if (row$多因素_P值 < 0.05) {
        
        evalue_result <- calculate_evalue(
          row$多因素_HR, 
          row$多因素_CI_下限, 
          row$多因素_CI_上限
        )
        
        direction <- ifelse(row$多因素_HR < 1, "Protective", "Harmful")
        
        result_row <- data.frame(
          Outcome = outcome_type,
          Variable = row$变量,
          Level = row$水平,
          HR = row$多因素_HR,
          CI_lower = row$多因素_CI_下限,
          CI_upper = row$多因素_CI_上限,
          P_value = row$多因素_P值,
          Direction = direction,
          E_value_point = evalue_result$e_value_point,
          E_value_CI = evalue_result$e_value_ci,
          stringsAsFactors = FALSE
        )
        
        results <- rbind(results, result_row)
        cat("  已添加: ", row$变量, " - HR =", row$多因素_HR, 
            ", P =", row$多因素_P值, "\n")
      }
    }
  }
  
  cat(outcome_type, "分析完成，找到", nrow(results), "个显著变量\n")
  return(results)
}

# 执行分析
os_evalues <- analyze_evalues(os_data_clean, "OS")
pfs_evalues <- analyze_evalues(pfs_data_clean, "PFS")

# 显示结果
cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("E-VALUE ANALYSIS FOR MULTIVARIABLE COX REGRESSION\n")
cat(rep("=", 80), "\n\n", sep = "")

cat("OVERALL SURVIVAL (OS) ANALYSIS:\n")
cat(rep("-", 40), "\n", sep = "")
if (nrow(os_evalues) > 0) {
  print(os_evalues)
} else {
  cat("No significant variables found for OS\n")
}

cat("\n\nPROGRESSION-FREE SURVIVAL (PFS) ANALYSIS:\n")
cat(rep("-", 40), "\n", sep = "")
if (nrow(pfs_evalues) > 0) {
  print(pfs_evalues)
} else {
  cat("No significant variables found for PFS\n")
}

# 创建格式化表格
create_pretty_table <- function(data) {
  if (nrow(data) == 0) {
    return(NULL)
  }
  
  pretty_table <- data %>%
    mutate(
      `HR (95% CI)` = sprintf("%.2f (%.2f-%.2f)", HR, CI_lower, CI_upper),
      `P-value` = ifelse(P_value < 0.001, "<0.001", 
                         ifelse(P_value < 0.01, sprintf("%.3f", P_value),
                                sprintf("%.3f", P_value))),
      `E-value (point)` = sprintf("%.2f", E_value_point),
      `E-value (CI)` = sprintf("%.2f", E_value_CI),
      Interpretation = case_when(
        E_value_point < 1.5 ~ "Weak evidence",
        E_value_point < 2.0 ~ "Moderate evidence",
        E_value_point < 3.0 ~ "Strong evidence",
        TRUE ~ "Very strong evidence"
      )
    ) %>%
    select(
      Outcome, Variable, Level, `HR (95% CI)`, `P-value`, 
      Direction, `E-value (point)`, `E-value (CI)`, Interpretation
    )
  
  return(pretty_table)
}

# 生成美观表格
os_pretty <- create_pretty_table(os_evalues)
pfs_pretty <- create_pretty_table(pfs_evalues)

# 打印美观表格
if (!is.null(os_pretty)) {
  cat("\n\nFORMATTED OS RESULTS:\n")
  cat(rep("-", 40), "\n", sep = "")
  print(os_pretty, row.names = FALSE)
}

if (!is.null(pfs_pretty)) {
  cat("\n\nFORMATTED PFS RESULTS:\n")
  cat(rep("-", 40), "\n", sep = "")
  print(pfs_pretty, row.names = FALSE)
}

# 保存结果到桌面
save_results_to_desktop <- function(os_results, pfs_results, filename) {
  desktop_path <- get_desktop_path()
  full_path <- file.path(desktop_path, filename)
  
  # 创建工作簿
  wb <- list()
  
  # 添加OS结果
  if (!is.null(os_results) && nrow(os_results) > 0) {
    wb[["OS_Evalues"]] <- os_results
    cat("\n已添加OS工作表\n")
  }
  
  # 添加PFS结果
  if (!is.null(pfs_results) && nrow(pfs_results) > 0) {
    wb[["PFS_Evalues"]] <- pfs_results
    cat("已添加PFS工作表\n")
  }
  
  # 添加解释说明
  interpretation <- data.frame(
    Category = c("E-value Interpretation", "E-value < 1.5", "E-value 1.5-2.0", 
                 "E-value 2.0-3.0", "E-value > 3.0", "Note"),
    Description = c(
      "Minimum strength of association an unmeasured confounder would need to explain away the observed association",
      "Weak evidence - small unmeasured confounding could explain association",
      "Moderate evidence - moderate unmeasured confounding needed",
      "Strong evidence - substantial unmeasured confounding needed",
      "Very strong evidence - large unmeasured confounding needed",
      "For protective factors (HR < 1), E-value is calculated on the reciprocal of HR (1/HR)"
    )
  )
  wb[["Interpretation_Guide"]] <- interpretation
  
  # 保存工作簿
  write_xlsx(wb, full_path)
  cat(sprintf("\n结果已保存到桌面: %s\n", full_path))
  
  return(full_path)
}

# 保存结果
saved_file <- save_results_to_desktop(os_pretty, pfs_pretty, "Evalue_Analysis_Complete.xlsx")

# 特别关注TRT结果
cat("\n")
cat(rep("*", 80), "\n", sep = "")
cat("SPECIAL ATTENTION: TRT (cTRT vs No-cTRT) ANALYSIS\n")
cat(rep("*", 80), "\n", sep = "")

# 检查TRT在OS中的结果
trt_os <- os_evalues[grepl("TRT", os_evalues$Variable, ignore.case = TRUE), ]
if (nrow(trt_os) > 0) {
  cat("\nTRT在OS分析中的结果:\n")
  for (i in 1:nrow(trt_os)) {
    trt <- trt_os[i, ]
    cat(sprintf("  %s: %s\n", trt$Variable, trt$Level))
    cat(sprintf("    HR = %.2f (95%% CI: %.2f-%.2f), P = %.3f\n", 
                trt$HR, trt$CI_lower, trt$CI_upper, trt$P_value))
    cat(sprintf("    E-value点估计 = %.2f\n", trt$E_value_point))
    cat(sprintf("    E-value置信区间 = %.2f\n", trt$E_value_CI))
    
    # 计算需要多少未测量的混杂因素来解释结果
    cat("    解释: ")
    if (trt$E_value_point < 1.5) {
      cat("弱证据 - 较小的未测量混杂因素可能解释此关联\n")
    } else if (trt$E_value_point < 2.0) {
      cat("中等证据 - 需要中等程度的未测量混杂因素\n")
    } else if (trt$E_value_point < 3.0) {
      cat("强证据 - 需要大量的未测量混杂因素\n")
    } else {
      cat("非常强的证据 - 需要非常大的未测量混杂因素\n")
    }
  }
} else {
  cat("\n警告: 未在OS分析中找到TRT的显著结果\n")
  cat("请检查原始数据中TRT的p值是否<0.05\n")
}

# 检查TRT在PFS中的结果
trt_pfs <- pfs_evalues[grepl("TRT", pfs_evalues$Variable, ignore.case = TRUE), ]
if (nrow(trt_pfs) > 0) {
  cat("\nTRT在PFS分析中的结果:\n")
  for (i in 1:nrow(trt_pfs)) {
    trt <- trt_pfs[i, ]
    cat(sprintf("  %s: %s\n", trt$Variable, trt$Level))
    cat(sprintf("    HR = %.2f (95%% CI: %.2f-%.2f), P = %.3f\n", 
                trt$HR, trt$CI_lower, trt$CI_upper, trt$P_value))
    cat(sprintf("    E-value点估计 = %.2f\n", trt$E_value_point))
    cat(sprintf("    E-value置信区间 = %.2f\n", trt$E_value_CI))
  }
} else {
  cat("\nTRT在PFS分析中不显著或未找到\n")
}

# 创建汇总报告
cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("SUMMARY REPORT\n")
cat(rep("=", 80), "\n\n", sep = "")

cat(sprintf("OS显著变量总数: %d\n", nrow(os_evalues)))
cat(sprintf("PFS显著变量总数: %d\n", nrow(pfs_evalues)))

if (nrow(os_evalues) > 0) {
  cat("\nOS变量E-value排名:\n")
  os_ranked <- os_evalues %>%
    arrange(desc(E_value_point))
  
  for (i in 1:nrow(os_ranked)) {
    var <- os_ranked[i, ]
    cat(sprintf("%2d. %-20s E-value = %5.2f (HR = %5.2f, P = %6.3f)\n", 
                i, var$Variable, var$E_value_point, var$HR, var$P_value))
  }
}

if (nrow(pfs_evalues) > 0) {
  cat("\nPFS变量E-value排名:\n")
  pfs_ranked <- pfs_evalues %>%
    arrange(desc(E_value_point))
  
  for (i in 1:nrow(pfs_ranked)) {
    var <- pfs_ranked[i, ]
    cat(sprintf("%2d. %-20s E-value = %5.2f (HR = %5.2f, P = %6.3f)\n", 
                i, var$Variable, var$E_value_point, var$HR, var$P_value))
  }
}

cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("ANALYSIS COMPLETE\n")
cat(rep("=", 80), "\n", sep = "")

cat("\n文件已保存:\n")
cat("1. Evalue_Analysis_Complete.xlsx - 包含完整E-value分析结果\n")
cat("\n请注意检查TRT (cTRT vs No-cTRT) 的结果，这是您最重要的变量。\n")

# 如果仍然没有TRT结果，提供手动计算方法
if (nrow(trt_os) == 0) {
  cat("\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("手动计算TRT的E-value:\n")
  cat("根据您提供的数据，TRT的HR = 0.48, 95%% CI: 0.24-0.95, P = 0.034\n\n")
  
  # 手动计算
  hr <- 0.48
  ci_lower <- 0.24
  ci_upper <- 0.95
  
  # 由于HR < 1，取倒数
  hr_for_calc <- 1/hr  # 2.0833
  ci_upper_for_calc <- 1/ci_lower  # 4.1667
  
  e_value_point <- hr_for_calc + sqrt(hr_for_calc * (hr_for_calc - 1))
  e_value_ci <- ci_upper_for_calc + sqrt(ci_upper_for_calc * (ci_upper_for_calc - 1))
  
  cat(sprintf("计算过程:\n"))
  cat(sprintf("1. HR = %.2f < 1，取倒数: 1/%.2f = %.4f\n", hr, hr, hr_for_calc))
  cat(sprintf("2. E-value点估计 = %.4f + sqrt(%.4f × %.4f) = %.4f + %.4f = %.2f\n", 
              hr_for_calc, hr_for_calc, hr_for_calc-1, hr_for_calc, 
              sqrt(hr_for_calc*(hr_for_calc-1)), e_value_point))
  cat(sprintf("3. 置信区间E-value: 使用CI上限的倒数\n"))
  cat(sprintf("   1/%.2f = %.4f\n", ci_lower, ci_upper_for_calc))
  cat(sprintf("   E-value(CI) = %.4f + sqrt(%.4f × %.4f) = %.2f\n", 
              ci_upper_for_calc, ci_upper_for_calc, ci_upper_for_calc-1, e_value_ci))
  
  cat(sprintf("\nTRT的E-value结果:\n"))
  cat(sprintf("  E-value点估计 = %.2f\n", e_value_point))
  cat(sprintf("  E-value置信区间 = %.2f\n", e_value_ci))
  cat(sprintf("  解释: 非常强的证据 (E-value > 3.0)\n"))
  cat("        需要非常大的未测量混杂因素才能解释观察到的关联\n")
}

# 额外检查：查看原始数据中TRT的确切值
cat("\n")
cat(rep("-", 80), "\n", sep = "")
cat("检查原始数据中的TRT行:\n")

# 在OS数据中查找TRT
trt_in_os_raw <- os_data_clean[grepl("TRT", os_data_clean$变量, ignore.case = TRUE) | 
                                 grepl("TRT", os_data_clean$水平, ignore.case = TRUE), ]

if (nrow(trt_in_os_raw) > 0) {
  cat("\n在OS原始数据中找到TRT:\n")
  print(trt_in_os_raw)
  
  # 检查p值
  if (!is.na(trt_in_os_raw$多因素_P值[1]) && trt_in_os_raw$多因素_P值[1] < 0.05) {
    cat("\nTRT在OS中是显著的，但可能没有被正确分析。\n")
    cat("可能的原因：HR或CI值格式问题。\n")
    
    # 尝试手动计算
    hr <- trt_in_os_raw$多因素_HR[1]
    ci_lower <- trt_in_os_raw$多因素_CI_下限[1]
    ci_upper <- trt_in_os_raw$多因素_CI_上限[1]
    
    if (!is.na(hr) && !is.na(ci_lower) && !is.na(ci_upper)) {
      cat(sprintf("从原始数据提取的值：HR=%.2f, CI下限=%.2f, CI上限=%.2f, P=%.3f\n",
                  hr, ci_lower, ci_upper, trt_in_os_raw$多因素_P值[1]))
      
      evalue_result <- calculate_evalue(hr, ci_lower, ci_upper)
      cat(sprintf("计算得到的E-value: 点估计=%.2f, 置信区间=%.2f\n",
                  evalue_result$e_value_point, evalue_result$e_value_ci))
    }
  }
} else {
  cat("在OS原始数据中未找到TRT\n")
}



# ===================== 加载必要的包 =====================
library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(broom)
library(ggplot2)
library(gridExtra)
library(grid)
library(tableone)

analysis_data <- read_excel("C:/Users/张圣欣/Desktop/最终重新整合数据12.6.xlsx")

# ===================== 修改因子标签（去除空格） =====================

# 1. 创建低钠血症变量
analysis_data$Hyponatremia <- factor(analysis_data$Hyponatremia,
                                     levels = c(0, 1),
                                     labels = c("No_Hyponatremia", "Hyponatremia"))

# 2. 创建LDH变量
analysis_data$LDH_category <- factor(analysis_data$LDH,
                                     levels = c(0, 1, 2),
                                     labels = c("LDH_leq_250", "LDH_gt_250", "unknown"))

# 3. 创建NLR变量
analysis_data$NLR_category <- factor(analysis_data$NLR,
                                     levels = c(0, 1, 2),
                                     labels = c("NLR_leq_3", "NLR_gt_3", "unknown"))

# 4. 创建cTRT变量（二分类）
analysis_data$cTRT_binary <- ifelse(analysis_data$TRT == 1, 1, 0)  # 1=cTRT, 0=No-cTRT

# ===================== 辅助函数：安全提取系数 =====================

safe_extract_coef <- function(model, pattern) {
  # 获取所有系数名称
  coef_names <- names(coef(model))
  
  # 查找匹配的系数
  matched <- grep(pattern, coef_names, value = TRUE)
  
  if (length(matched) == 0) {
    cat("警告：未找到匹配的系数，可用系数为:\n")
    print(coef_names)
    return(NULL)
  } else if (length(matched) > 1) {
    cat("警告：找到多个匹配的系数:\n")
    print(matched)
    return(NULL)
  } else {
    return(matched)
  }
}

# ===================== 方法1：单变量逻辑回归（未调整） =====================

# 低钠血症与cTRT的关联
if ("Hyponatremia" %in% colnames(analysis_data)) {
  model_hyponatremia_unadj <- glm(cTRT_binary ~ Hyponatremia, 
                                  data = analysis_data, 
                                  family = binomial)
  
  # 先查看系数名称
  cat("\n低钠血症模型系数名称:\n")
  print(names(coef(model_hyponatremia_unadj)))
  
  # 安全提取系数名称
  hyponatremia_coef_name <- safe_extract_coef(model_hyponatremia_unadj, "HyponatremiaHyponatremia")
  
  if (!is.null(hyponatremia_coef_name)) {
    hyponatremia_or <- exp(coef(model_hyponatremia_unadj)[hyponatremia_coef_name])
    hyponatremia_ci <- exp(confint(model_hyponatremia_unadj)[hyponatremia_coef_name, ])
    
    cat("\n=== 低钠血症与cTRT的关联（未调整） ===\n")
    cat(sprintf("OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                hyponatremia_or, hyponatremia_ci[1], hyponatremia_ci[2]))
    cat("横坐标RR_UX值（近似于OR）:", round(hyponatremia_or, 2), "\n")
  }
}

# LDH与cTRT的关联
if ("LDH_category" %in% colnames(analysis_data)) {
  model_ldh_unadj <- glm(cTRT_binary ~ LDH_category, 
                         data = analysis_data, 
                         family = binomial)
  
  # 先查看系数名称
  cat("\nLDH模型系数名称:\n")
  print(names(coef(model_ldh_unadj)))
  
  # 安全提取系数名称 - 尝试多种可能的模式
  ldh_coef_name <- NULL
  patterns <- c("LDH_categoryLDH_gt_250", "LDH_categoryLDH.gt.250", "LDH_category.*gt")
  
  for (pattern in patterns) {
    ldh_coef_name <- safe_extract_coef(model_ldh_unadj, pattern)
    if (!is.null(ldh_coef_name)) break
  }
  
  if (!is.null(ldh_coef_name)) {
    ldh_or <- exp(coef(model_ldh_unadj)[ldh_coef_name])
    ldh_ci <- exp(confint(model_ldh_unadj)[ldh_coef_name, ])
    
    cat("\n=== LDH与cTRT的关联（未调整） ===\n")
    cat(sprintf("OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                ldh_or, ldh_ci[1], ldh_ci[2]))
    cat("横坐标RR_UX值（近似于OR）:", round(ldh_or, 2), "\n")
  }
}

# NLR与cTRT的关联
if ("NLR_category" %in% colnames(analysis_data)) {
  model_nlr_unadj <- glm(cTRT_binary ~ NLR_category, 
                         data = analysis_data, 
                         family = binomial)
  
  # 先查看系数名称
  cat("\nNLR模型系数名称:\n")
  print(names(coef(model_nlr_unadj)))
  
  # 安全提取系数名称 - 尝试多种可能的模式
  nlr_coef_name <- NULL
  patterns <- c("NLR_categoryNLR_gt_3", "NLR_categoryNLR.gt.3", "NLR_category.*gt")
  
  for (pattern in patterns) {
    nlr_coef_name <- safe_extract_coef(model_nlr_unadj, pattern)
    if (!is.null(nlr_coef_name)) break
  }
  
  if (!is.null(nlr_coef_name)) {
    nlr_or <- exp(coef(model_nlr_unadj)[nlr_coef_name])
    nlr_ci <- exp(confint(model_nlr_unadj)[nlr_coef_name, ])
    
    cat("\n=== NLR与cTRT的关联（未调整） ===\n")
    cat(sprintf("OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                nlr_or, nlr_ci[1], nlr_ci[2]))
    cat("横坐标RR_UX值（近似于OR）:", round(nlr_or, 2), "\n")
  }
}

# ===================== 创建其他调整变量 =====================

# 如果这些变量不存在，需要先创建
# 这里只是示例，你需要根据你的实际数据创建这些变量

# 创建年龄分组
if (!"Age_group" %in% colnames(analysis_data)) {
  analysis_data$Age_group <- factor(analysis_data$Age, 
                                    levels = c(1, 2, 3),
                                    labels = c("45-60", "60-75", "75+"))
}

# 创建性别变量
if (!"Sex_factor" %in% colnames(analysis_data)) {
  analysis_data$Sex_factor <- factor(analysis_data$Sex,
                                     levels = c(0, 1),
                                     labels = c("Male", "Female"))
}

# 创建吸烟变量
if (!"Smoking_factor" %in% colnames(analysis_data)) {
  analysis_data$Smoking_factor <- factor(analysis_data$Smoking,
                                         levels = c(0, 1),
                                         labels = c("No_smoking", "Smoking"))
}

# 创建饮酒变量
if (!"drinking_factor" %in% colnames(analysis_data)) {
  analysis_data$drinking_factor <- factor(analysis_data$drinking,
                                          levels = c(0, 1),
                                          labels = c("No_drinking", "Drinking"))
}

# 创建PS评分变量
if (!"PS_factor" %in% colnames(analysis_data)) {
  analysis_data$PS_factor <- factor(analysis_data$PS,
                                    levels = c(0, 1),
                                    labels = c("0-1", "≥2"))
}

# 创建更多变量...（根据你的需要）

# ===================== 方法2：多变量逻辑回归（调整其他因素） =====================

# 由于调整模型可能更复杂，我们先简化处理，只使用关键的几个调整变量

# 低钠血症与cTRT的关联（调整后）
if ("Hyponatremia" %in% colnames(analysis_data) && 
    all(c("Age_group", "Sex_factor", "Smoking_factor") %in% colnames(analysis_data))) {
  
  model_hyponatremia_adj <- glm(cTRT_binary ~ Hyponatremia + Age_group + Sex_factor + Smoking_factor, 
                                data = analysis_data, 
                                family = binomial)
  
  # 先查看系数名称
  cat("\n调整后低钠血症模型系数名称:\n")
  print(names(coef(model_hyponatremia_adj)))
  
  hyponatremia_coef_name_adj <- safe_extract_coef(model_hyponatremia_adj, "HyponatremiaHyponatremia")
  
  if (!is.null(hyponatremia_coef_name_adj)) {
    hyponatremia_adj_or <- exp(coef(model_hyponatremia_adj)[hyponatremia_coef_name_adj])
    hyponatremia_adj_ci <- exp(confint(model_hyponatremia_adj)[hyponatremia_coef_name_adj, ])
    
    cat("\n=== 低钠血症与cTRT的关联（调整后） ===\n")
    cat(sprintf("调整后OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                hyponatremia_adj_or, hyponatremia_adj_ci[1], hyponatremia_adj_ci[2]))
    cat("横坐标RR_UX值（调整后的OR）:", round(hyponatremia_adj_or, 2), "\n")
  }
}

# LDH与cTRT的关联（调整后）
if ("LDH_category" %in% colnames(analysis_data) && 
    all(c("Age_group", "Sex_factor", "Smoking_factor") %in% colnames(analysis_data))) {
  
  model_ldh_adj <- glm(cTRT_binary ~ LDH_category + Age_group + Sex_factor + Smoking_factor, 
                       data = analysis_data, 
                       family = binomial)
  
  # 先查看系数名称
  cat("\n调整后LDH模型系数名称:\n")
  print(names(coef(model_ldh_adj)))
  
  # 安全提取系数名称
  ldh_coef_name_adj <- NULL
  patterns_adj <- c("LDH_categoryLDH_gt_250", "LDH_categoryLDH.gt.250", "LDH_category.*gt")
  
  for (pattern in patterns_adj) {
    ldh_coef_name_adj <- safe_extract_coef(model_ldh_adj, pattern)
    if (!is.null(ldh_coef_name_adj)) break
  }
  
  if (!is.null(ldh_coef_name_adj)) {
    ldh_adj_or <- exp(coef(model_ldh_adj)[ldh_coef_name_adj])
    ldh_adj_ci <- exp(confint(model_ldh_adj)[ldh_coef_name_adj, ])
    
    cat("\n=== LDH与cTRT的关联（调整后） ===\n")
    cat(sprintf("调整后OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                ldh_adj_or, ldh_adj_ci[1], ldh_adj_ci[2]))
    cat("横坐标RR_UX值（调整后的OR）:", round(ldh_adj_or, 2), "\n")
  }
}

# NLR与cTRT的关联（调整后）
if ("NLR_category" %in% colnames(analysis_data) && 
    all(c("Age_group", "Sex_factor", "Smoking_factor") %in% colnames(analysis_data))) {
  
  model_nlr_adj <- glm(cTRT_binary ~ NLR_category + Age_group + Sex_factor + Smoking_factor, 
                       data = analysis_data, 
                       family = binomial)
  
  # 先查看系数名称
  cat("\n调整后NLR模型系数名称:\n")
  print(names(coef(model_nlr_adj)))
  
  # 安全提取系数名称
  nlr_coef_name_adj <- NULL
  patterns_adj <- c("NLR_categoryNLR_gt_3", "NLR_categoryNLR.gt.3", "NLR_category.*gt")
  
  for (pattern in patterns_adj) {
    nlr_coef_name_adj <- safe_extract_coef(model_nlr_adj, pattern)
    if (!is.null(nlr_coef_name_adj)) break
  }
  
  if (!is.null(nlr_coef_name_adj)) {
    nlr_adj_or <- exp(coef(model_nlr_adj)[nlr_coef_name_adj])
    nlr_adj_ci <- exp(confint(model_nlr_adj)[nlr_coef_name_adj, ])
    
    cat("\n=== NLR与cTRT的关联（调整后） ===\n")
    cat(sprintf("调整后OR (95%% CI): %.2f (%.2f-%.2f)\n", 
                nlr_adj_or, nlr_adj_ci[1], nlr_adj_ci[2]))
    cat("横坐标RR_UX值（调整后的OR）:", round(nlr_adj_or, 2), "\n")
  }
}

# ===================== 如果调整模型失败，使用未调整的值 =====================

# 初始化变量
hyponatremia_adj_or_final <- NA
ldh_adj_or_final <- NA
nlr_adj_or_final <- NA

# 如果调整模型成功，使用调整后的值，否则使用未调整的值
if (exists("hyponatremia_adj_or")) {
  hyponatremia_adj_or_final <- hyponatremia_adj_or
} else if (exists("hyponatremia_or")) {
  hyponatremia_adj_or_final <- hyponatremia_or
}

if (exists("ldh_adj_or")) {
  ldh_adj_or_final <- ldh_adj_or
} else if (exists("ldh_or")) {
  ldh_adj_or_final <- ldh_or
}

if (exists("nlr_adj_or")) {
  nlr_adj_or_final <- nlr_adj_or
} else if (exists("nlr_or")) {
  nlr_adj_or_final <- nlr_or
}

# ===================== 提取横坐标值用于E-value图 =====================

# 根据JAMA文章，他们使用的是调整后的关联
# 所以我们使用调整后的OR作为横坐标值
rr_ux_values <- data.frame(
  Variable = c("Hyponatremia", "LDH >250", "NLR >3"),
  RR_UX_adj = c(round(hyponatremia_adj_or_final, 2), 
                round(ldh_adj_or_final, 2), 
                round(nlr_adj_or_final, 2)),
  stringsAsFactors = FALSE
)

# 如果任何值是NA，使用合理的默认值（基于文献或经验）
for (i in 1:nrow(rr_ux_values)) {
  if (is.na(rr_ux_values$RR_UX_adj[i])) {
    # 默认值：如果无法计算，使用1.0（无关联）
    rr_ux_values$RR_UX_adj[i] <- 1.0
    cat(sprintf("警告：%s的RR_UX值无法计算，使用默认值1.0\n", rr_ux_values$Variable[i]))
  }
}

cat("\n=== 用于E-value图的横坐标值（调整后OR） ===\n")
print(rr_ux_values)

# ===================== 创建用于E-value图的数据 =====================

# 获取纵坐标值（从你的E-value分析表格）
os_hr_values <- data.frame(
  Variable = c("Hyponatremia", "LDH >250", "NLR >3"),
  RR_UY_OS = c(1.72, 2.02, 1.59),
  stringsAsFactors = FALSE
)

pfs_hr_values <- data.frame(
  Variable = c("Hyponatremia", "LDH >250", "NLR >3"),
  RR_UY_PFS = c(1.72, 1.92, 1.52),
  stringsAsFactors = FALSE
)

# 合并数据
os_prognostic_data <- merge(rr_ux_values, os_hr_values, by = "Variable")
pfs_prognostic_data <- merge(rr_ux_values, pfs_hr_values, by = "Variable")

# 添加分组信息
os_prognostic_data$Group <- "Other"
pfs_prognostic_data$Group <- "Other"

cat("\n=== OS预后因素数据（用于E-value图） ===\n")
print(os_prognostic_data)

cat("\n=== PFS预后因素数据（用于E-value图） ===\n")
print(pfs_prognostic_data)

# 重命名列以匹配E-value图函数
os_prognostic_factors <- os_prognostic_data %>%
  rename(RR_UX = RR_UX_adj,
         RR_UY = RR_UY_OS)

pfs_prognostic_factors <- pfs_prognostic_data %>%
  rename(RR_UX = RR_UX_adj,
         RR_UY = RR_UY_PFS)

cat("\n=== 最终用于E-value图的OS数据 ===\n")
print(os_prognostic_factors)

cat("\n=== 最终用于E-value图的PFS数据 ===\n")
print(pfs_prognostic_factors)










# 清除所有对象（包括旧函数）
rm(list = ls())

# ===================== 加载必要的包 =====================
library(ggplot2)

# ===================== 设置颜色方案 =====================
colors <- c(
  "cTRT" = "#E41A1C",           # 红色：cTRT E值点
  "Other" = "#377EB8",          # 蓝色：已知预后因素
  "Hypothetical" = "#984EA3",   # 紫色：假设未测量混杂
  "Curve" = "#6C757D"           # 灰色：E值曲线
)

# ===================== 创建E-value敏感性分析图 =====================
create_evalue_plot <- function(outcome_type = "OS") {
  
  # 根据结局类型设置参数
  if (outcome_type == "OS") {
    hr_ctrt <- 0.54
    hr_ci_lower <- 0.37
    hr_ci_upper <- 0.79
    e_value_point <- 3.11
    e_value_ci <- 1.83
    plot_title <- "E-value Sensitivity Analysis: cTRT vs No-cTRT on Overall Survival (OS)"
    
    # OS的预后因素数据
    prognostic_factors <- data.frame(
      Variable = c("Hyponatremia", "LDH >250", "NLR >3"),
      Group = "Other",
      RR_UX = c(0.40, 0.81, 1.32),  # 横坐标：与cTRT的关联强度
      RR_UY = c(1.72, 2.02, 1.59)   # 纵坐标：与OS的关联强度（HR）
    )
    
  } else if (outcome_type == "PFS") {
    hr_ctrt <- 0.57
    hr_ci_lower <- 0.39
    hr_ci_upper <- 0.83
    e_value_point <- 2.92
    e_value_ci <- 1.69
    plot_title <- "E-value Sensitivity Analysis: cTRT vs No-cTRT on Progression-Free Survival (PFS)"
    
    # PFS的预后因素数据
    prognostic_factors <- data.frame(
      Variable = c("Hyponatremia", "LDH >250", "NLR >3"),
      Group = "Other",
      RR_UX = c(0.40, 0.81, 1.32),  # 横坐标：与cTRT的关联强度（相同）
      RR_UY = c(1.72, 1.92, 1.52)   # 纵坐标：与PFS的关联强度（HR）
    )
    
  } else {
    stop("outcome_type must be 'OS' or 'PFS'")
  }
  
  # ===================== 计算E值曲线 =====================
  
  # 1. 基于点估计HR的E值曲线（实线）
  hr_display <- 1/hr_ctrt  # 保护性效应取倒数
  rr_ux <- seq(1.01, 8, length.out = 500)  # 从1.01开始避免除以0
  rr_uy <- (hr_display * (rr_ux - 1)) / (rr_ux - hr_display)
  curve_data <- data.frame(RR_UX = rr_ux, RR_UY = rr_uy)
  
  # 2. 基于HR置信区间上限的E值曲线（虚线）
  hr_display_ci <- 1/hr_ci_upper  # 使用置信区间上限
  rr_uy_ci <- (hr_display_ci * (rr_ux - 1)) / (rr_ux - hr_display_ci)
  curve_data_ci <- data.frame(RR_UX = rr_ux, RR_UY = rr_uy_ci)
  
  # ===================== 创建数据点 =====================
  
  # cTRT的E值点
  ctrt_point <- data.frame(
    Variable = "cTRT E-value",
    Group = "cTRT",
    RR_UX = e_value_point,
    RR_UY = e_value_point
  )
  
  # 假设的未测量混杂因素
  hypothetical_point <- data.frame(
    Variable = "Hypothetical",
    Group = "Hypothetical",
    RR_UX = 2.5,
    RR_UY = 5.0
  )
  
  # ===================== 创建图形 =====================
  
  p <- ggplot() +
    
    # 1. E值曲线（点估计） - 实线
    geom_line(data = curve_data, aes(x = RR_UX, y = RR_UY), 
              color = colors["Curve"], linewidth = 1.2, linetype = "solid") +
    
    # 2. E值曲线（CI上限） - 虚线
    geom_line(data = curve_data_ci, aes(x = RR_UX, y = RR_UY), 
              color = colors["Curve"], linewidth = 1.0, linetype = "dashed",
              alpha = 0.7) +
    
    # 3. 参考线
    geom_hline(yintercept = 1, linetype = "dashed", 
               color = "#ADB5BD", linewidth = 0.5) +
    geom_vline(xintercept = 1, linetype = "dashed", 
               color = "#ADB5BD", linewidth = 0.5) +
    geom_abline(slope = 1, intercept = 0, linetype = "dotted", 
                color = "#CED4DA", linewidth = 0.4, alpha = 0.6) +
    
    # 4. 数据点
    # 已知预后因素点
    geom_point(data = prognostic_factors,
               aes(x = RR_UX, y = RR_UY, fill = Group),
               shape = 21, size = 5, color = "white", stroke = 1) +
    # cTRT E值点
    geom_point(data = ctrt_point,
               aes(x = RR_UX, y = RR_UY, fill = Group),
               shape = 21, size = 8, color = "white", stroke = 1.5) +
    # 假设混杂因素点
    geom_point(data = hypothetical_point,
               aes(x = RR_UX, y = RR_UY),
               shape = 8, size = 5, color = colors["Hypothetical"]) +
    
    # 5. 标签
    geom_text(data = prognostic_factors,
              aes(x = RR_UX, y = RR_UY, 
                  label = paste0(Variable, "\n(", 
                                 format(round(RR_UX, 2), nsmall = 2), ", ", 
                                 format(round(RR_UY, 2), nsmall = 2), ")")),
              size = 3.0, hjust = 0.5, vjust = -1.0, lineheight = 0.85,
              color = colors["Other"]) +
    
    geom_text(data = ctrt_point,
              aes(x = RR_UX, y = RR_UY, 
                  label = paste0("cTRT E-value\n(", e_value_point, ", ", e_value_point, ")")),
              size = 3.2, hjust = 0.5, vjust = 1.8, fontface = "bold",
              color = colors["cTRT"], lineheight = 0.9) +
    
    geom_text(data = hypothetical_point,
              aes(x = RR_UX, y = RR_UY, 
                  label = paste0("Hypothetical confounder\n(", 
                                 RR_UX, ", ", RR_UY, ")")),
              size = 2.9, hjust = 0.5, vjust = -1.2, lineheight = 0.85,
              color = colors["Hypothetical"]) +
    
    # 6. 坐标轴设置
    scale_x_continuous(
      name = "Risk ratio for exposure-confounder relationship\n(Association between confounder and cTRT treatment)",
      limits = c(0.3, 6.5),
      breaks = c(0.3, 0.5, 1, 2, 3, 4, 5, 6),
      expand = expansion(mult = c(0.02, 0.05)),
      labels = function(x) {
        sapply(x, function(val) {
          if (val == 1) "1.0"
          else if (val == 0.3) "0.3"
          else if (val == 0.5) "0.5"
          else sprintf("%.1f", val)
        })
      }
    ) +
    
    scale_y_continuous(
      name = "Risk ratio for outcome-confounder relationship\n(Association between confounder and survival outcome)",
      limits = c(0.3, 6.5),
      breaks = c(0.3, 0.5, 1, 2, 3, 4, 5, 6),
      expand = expansion(mult = c(0.02, 0.05)),
      labels = function(x) {
        sapply(x, function(val) {
          if (val == 1) "1.0"
          else if (val == 0.3) "0.3"
          else if (val == 0.5) "0.5"
          else sprintf("%.1f", val)
        })
      }
    ) +
    
    # 7. 颜色和图例
    scale_fill_manual(
      name = "Legend:",
      values = colors[c("cTRT", "Other")],
      breaks = c("cTRT", "Other"),
      labels = c("cTRT E-value point", "Other measured prognostic factors"),
      guide = guide_legend(
        override.aes = list(
          shape = c(21, 21),
          size = c(4, 3),
          fill = c(colors["cTRT"], colors["Other"]),
          color = "white"
        ),
        nrow = 1
      )
    ) +
    
    # 8. 主题设置
    theme_minimal() +
    theme(
      plot.background = element_rect(fill = "#F8F9FA", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      panel.grid.major = element_line(color = "#E9ECEF", linewidth = 0.3),
      panel.grid.minor = element_line(color = "#F1F3F5", linewidth = 0.2),
      panel.border = element_rect(color = "#DEE2E6", fill = NA, linewidth = 0.5),
      
      plot.title = element_text(
        hjust = 0.5, 
        face = "bold", 
        size = 14,
        margin = margin(b = 15)
      ),
      axis.title = element_text(size = 11, face = "plain", color = "#495057"),
      axis.text = element_text(size = 10, color = "#6C757D"),
      axis.line = element_line(color = "#ADB5BD", linewidth = 0.3),
      
      legend.position = "top",
      legend.title = element_text(size = 10, face = "bold", color = "#495057"),
      legend.text = element_text(size = 9, color = "#495057"),
      legend.key = element_rect(fill = "transparent", color = NA),
      legend.key.size = unit(0.6, "cm"),
      legend.margin = margin(t = 0, b = 10, l = 0, r = 0),
      legend.spacing.x = unit(0.2, "cm"),
      
      plot.margin = margin(20, 20, 20, 20)
    ) +
    
    ggtitle(plot_title) +
    
    # 9. 主要注释框
    annotate("rect", xmin = 4.0, xmax = 6.2, ymin = 5.0, ymax = 6.4,
             fill = "white", color = "#DEE2E6", alpha = 0.95, linewidth = 0.5) +
    
    annotate("text", x = 4.1, y = 6.2, 
             label = paste0("Adjusted HR = ", hr_ctrt, 
                            " (", hr_ci_lower, "-", hr_ci_upper, ")"),
             size = 3.5, hjust = 0, fontface = "bold", color = "#212529") +
    
    annotate("text", x = 4.1, y = 5.8, 
             label = paste0("E-value (point) = ", e_value_point),
             size = 3.5, hjust = 0, fontface = "bold", color = colors["cTRT"]) +
    
    annotate("text", x = 4.1, y = 5.4, 
             label = paste0("E-value (CI) = ", e_value_ci),
             size = 3.5, hjust = 0, fontface = "plain", color = "#6C757D") +
    
    # 10. 曲线说明框
    annotate("rect", xmin = 1.5, xmax = 4.0, ymin = 4.6, ymax = 5.8,
             fill = "white", color = "#DEE2E6", alpha = 0.95, linewidth = 0.5) +
    
    annotate("text", x = 1.6, y = 5.6, 
             label = "Solid curve: Minimum strength of unmeasured",
             size = 2.9, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 1.6, y = 5.3, 
             label = "confounding needed to explain away",
             size = 2.9, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 1.6, y = 5.0, 
             label = paste0("point estimate (HR = ", hr_ctrt, ")"),
             size = 2.9, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 1.6, y = 4.7, 
             label = "Dashed curve: For HR 95% CI upper bound",
             size = 2.9, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    # 11. 图例说明框
    annotate("rect", xmin = 0.35, xmax = 2.0, ymin = 4.8, ymax = 6.2,
             fill = "white", color = "#DEE2E6", alpha = 0.95, linewidth = 0.5) +
    
    annotate("text", x = 0.4, y = 6.0, 
             label = "Interpreting the E-value plot:",
             size = 3.0, hjust = 0, fontface = "bold", color = "#212529") +
    
    annotate("text", x = 0.4, y = 5.7, 
             label = "• X-axis: Risk ratio for how strongly",
             size = 2.8, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 0.4, y = 5.4, 
             label = "  a confounder is associated with",
             size = 2.8, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 0.4, y = 5.1, 
             label = "  receiving cTRT (exposure)",
             size = 2.8, hjust = 0, color = "#495057", lineheight = 0.9) +
    
    annotate("text", x = 0.4, y = 4.8, 
             label = "• Y-axis: Risk ratio for how strongly",
             size = 2.8, hjust = 0, color = "#495057", lineheight = 0.9)
  
  return(p)
}

# ===================== 生成图形 =====================

# 生成OS图形
os_plot <- create_evalue_plot("OS")

# 生成PFS图形
pfs_plot <- create_evalue_plot("PFS")

# 显示图形
print(os_plot)
print(pfs_plot)

# 保存图形
ggsave("Evalue_Sensitivity_OS.png", os_plot, width = 11, height = 8.5, dpi = 300)
ggsave("Evalue_Sensitivity_PFS.png", pfs_plot, width = 11, height = 8.5, dpi = 300)









