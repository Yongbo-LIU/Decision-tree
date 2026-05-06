# ============================================================
# 濒危植物未来状态预测 - 决策树（综合威胁评分版）
# 目标：将三个威胁因子合并为 Threat_Score，构建可解释的决策树
# ============================================================

# 加载包
library(readxl)
library(dplyr)
library(rpart)
library(rpart.plot)
library(caret)

# 1. 读取数据
data_raw <- read_excel("../data.xlsx")
data_raw[data_raw == ""] <- NA

cat("原始数据行数：", nrow(data_raw), "\n")
table(data_raw$Status_Change, useNA = "ifany")

# 2. 数据预处理：填充缺失值 + 创建综合威胁评分
# 定义中位数填充函数
med_fill <- function(x) {
  ifelse(is.na(x), median(x, na.rm = TRUE), x)
}

data_processed <- data_raw %>%
  mutate(
    # ----- 目标变量 -----
    Status_Change = factor(Status_Change, levels = c("down", "keep", "up")),
    
    # ----- 威胁变量处理：合并为综合威胁评分 -----
    # 分别判断三个威胁是否存在（1=存在，0=不存在或缺失）
    Threat_Intrinsic_bin = ifelse(!is.na(Threat_Intrinsic), 1, 0),
    Threat_Biotic_bin    = ifelse(!is.na(Threat_Biotic), 1, 0),
    Threat_Human_bin     = ifelse(!is.na(Threat_Human), 1, 0),
    Threat_Score = Threat_Intrinsic_bin + Threat_Biotic_bin + Threat_Human_bin,
    
    # ----- 数值型变量填充缺失 -----
    AOO_filled = med_fill(AOO),
    EOO_filled = med_fill(EOO),
    Current_individuals_filled = med_fill(Current_individuals),
    Current_populations_filled = med_fill(Current_populations),
    Current_habitats_filled = med_fill(Current_habitats),
    New_habitats_filled = med_fill(New_habitats),
    Disappeared_habitats_filled = med_fill(Disappeared_habitats),
    
    # 历史数据若缺失设为0（无记录）
    History_populations_filled = ifelse(is.na(History_populations), 0, History_populations),
    History_individuals_filled = ifelse(is.na(History_individuals), 0, History_individuals),
    History_habitats_filled = ifelse(is.na(History_habitats), 0, History_habitats),
    
    # 保护区二值
    In_Reserve_num = ifelse(In_Reserve == "Y", 1, 0),
    
    # ----- 派生变量（变化率、比例）-----
    # 种群数和个体数变化率（分母0时设为1）
    Pop_change = ifelse(History_populations_filled > 0, 
                        Current_populations_filled / History_populations_filled, 1),
    Ind_change = ifelse(History_individuals_filled > 0, 
                        Current_individuals_filled / History_individuals_filled, 1),
    
    # 新栖息地比例、消失栖息地比例（分母0时设为0）
    New_hab_ratio = ifelse(Current_habitats_filled > 0, 
                           New_habitats_filled / Current_habitats_filled, 0),
    Lost_hab_ratio = ifelse(History_habitats_filled > 0, 
                            Disappeared_habitats_filled / History_habitats_filled, 0)
  ) %>%
  # 选择用于建模的变量
  select(
    Status_Change,
    AOO_filled, EOO_filled,
    Current_individuals_filled, Current_populations_filled,
    Pop_change, Ind_change,
    New_hab_ratio, Lost_hab_ratio,
    Threat_Score,
    In_Reserve_num
  ) %>%
  # 删除目标变量缺失的行（实际无）
  filter(!is.na(Status_Change))

# 检查是否还有缺失值（若有则用简单填充，确保无NA）
if (any(is.na(data_processed))) {
  cat("警告：仍有缺失值，将删除含缺失的行\n")
  data_processed <- na.omit(data_processed)
}

cat("\n最终建模样本数：", nrow(data_processed), "\n")
summary(data_processed)

# 3. 决策树建模（使用交叉验证选择最佳 cp）
set.seed(123)

# 先用一个较大的树，观察 cp 表
tree_big <- rpart(
  Status_Change ~ .,
  data = data_processed,
  method = "class",
  control = rpart.control(minsplit = 5, minbucket = 3, cp = 0, maxdepth = 6)
)

printcp(tree_big)
plotcp(tree_big)

# 选择 1-SE 规则下的 cp 值（也可手动设定，如 cp=0.02）
# 这里使用 1-SE 规则
cp_table <- printcp(tree_big)
min_xerror <- which.min(cp_table[, "xerror"])
se <- cp_table[min_xerror, "xstd"]
min_error <- cp_table[min_xerror, "xerror"]
candidate <- cp_table[cp_table[, "xerror"] <= min_error + se, ]
best_cp <- max(candidate[, "CP"])
cat("\n最佳 cp（1-SE规则）：", best_cp, "\n")

# 若最佳 cp 太大导致树过简，可手动选择较小值（如 0.02）
# 这里我们根据实际需要，如果 best_cp > 0.05，则手动设为 0.02
if (best_cp > 0.05) best_cp <- 0.02

# 最终决策树
tree_final <- rpart(
  Status_Change ~ .,
  data = data_processed,
  method = "class",
  control = rpart.control(minsplit = 5, minbucket = 3, cp = best_cp, maxdepth = 5)
)

# 4. 输出结果
cat("\n========== 决策树模型 ==========\n")
print(tree_final)

# 变量重要性
cat("\n========== 变量重要性 ==========\n")
print(tree_final$variable.importance)

# 可视化决策树
pdf("decision_tree_final.pdf", width = 12, height = 8)
rpart.plot(tree_final, type = 4, extra = 101, fallen.leaves = TRUE,
           main = paste("Decision tree"))
dev.off()
# 在 R 控制台显示
rpart.plot(tree_final, type = 4, extra = 101, fallen.leaves = TRUE)

# 5. 交叉验证评估（使用 caret 包）
train_control <- trainControl(method = "cv", number = 5)
cv_tree <- train(
  Status_Change ~ .,
  data = data_processed,
  method = "rpart",
  trControl = train_control,
  tuneGrid = expand.grid(cp = best_cp)
)
cat("\n折交叉验证准确率：", cv_tree$results$Accuracy, "\n")

# 6. 输出决策规则（可读文本）
cat("\n========== 决策规则 ==========\n")
rpart.rules(tree_final, cover = TRUE)

# 保存模型
saveRDS(tree_final, "decision_tree_model.rds")

# 保存data
write.csv(data_processed, "data_processed.csv", row.names = FALSE)
