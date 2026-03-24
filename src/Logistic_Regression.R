##### 데이터 불러오기 #####
med <- read.csv("med_all_pre.csv")

# 구별키
id_vars <- c("HHID", "DATE_Y")

# 종속변수 factor 변환
target_vars <- c("H_OOP", "log_H_OOP", "H_OOP_group") # 로지스틱 회귀에서는 H_OOP_group만 사용
med$H_OOP_group <- as.factor(med$H_OOP_group) 

# 수치형 설명변수 정규화
convert_vars <- c("total_inpatient_use", "total_outpatient_use", 
                  "total_emergency_use", "n_insurance",
                  "health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other")
med[convert_vars] <- lapply(med[convert_vars], function(x) as.numeric(as.character(x)))

numeric_vars <- c("H_INC_TOT", "PROP", "max_age",
                  "avg_walk_days", "total_premium", "total_claimed",
                  "exercise_ratio", "heavy_drinker_ratio",
                  "avg_stress", "avg_self_health", "female_ratio", "household_size",
                  "health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other",
                  "total_inpatient_use", "total_outpatient_use", "total_emergency_use", "n_insurance")
med[numeric_vars] <- scale(med[numeric_vars]) # 스케일링 

# 범주형 설명변수 factor 변환
factor_vars <- c("REGION1", "CUSTM_BENF2_D", "max_edu",
                 "has_disabled", "has_chronic", "has_smoker", "has_depression",
                 "has_unmet_need", "has_regular_provider","has_silson")
med[factor_vars] <- lapply(med[factor_vars], as.factor)

##### 0단계 EDA ##### 

# 1. 수치형 변수 분포 (히스토그램)
vars <- numeric_vars
chunks <- split(vars, ceiling(seq_along(vars) / 6))

for (chunk in chunks) {
  par(mfrow = c(2, 3))  # 한 번에 6개씩
  for (col in chunk) {
    hist(med[[col]], main = paste("Histogram of", col),
         xlab = col, col = "lightblue", breaks = 30)
  }
  readline("엔터를 누르면 다음 그래프로 넘어갑니다 > ")
}

# 2. 범주형 변수 분포 (barplot)
cat_vars <- factor_vars
chunks <- split(cat_vars, ceiling(seq_along(cat_vars) / 6))

for (chunk in chunks) {
  par(mfrow = c(2, 3))  # 한 화면에 6개
  for (col in chunk) {
    barplot(table(med[[col]]), 
            main = paste("Barplot of", col),
            col = "salmon", las = 2)
  }
  readline("엔터를 누르면 다음 그래프로 넘어갑니다 > ")
}
par(mfrow = c(1,1)) # 그래프 설정 초기화

# 3. 종속변수 분포
barplot(table(med$H_OOP_group),
        main = "Target: H_OOP_group",
        col = "lightgreen")
hist(med$H_OOP)
hist(med$log_H_OOP)

# 4. 변수별 평균 (수치형-종속)
cat("\n=== Group Mean (0 vs 1) ===\n")
group_means <- aggregate(med[, numeric_vars], by = list(H_OOP_group = med$H_OOP_group), mean, na.rm = TRUE)
print(group_means)

# 5. 교차비율 (범주형=종속)
cat("\n=== Group Ratio by Category ===\n")
for (col in factor_vars) {
  cat("\n▶", col, "\n")
  print(prop.table(table(med[[col]], med$H_OOP_group), 1))
}

# 6. 변수 간 상관성
cor_matrix <- cor(med[, numeric_vars], use = "complete.obs")
round(cor_matrix, 2)
library(corrplot)
corrplot(cor_matrix, method = "color", type = "lower", tl.cex = 0.8)

##### 1단계 변수 정의 #####

# 결측치 점검 
colSums(is.na(med))

# 수치형 변수만 뽑아서 boxplot 확인
numeric_vars <- c("H_INC_TOT", "PROP", "max_age",
                  "avg_walk_days", "total_premium", "total_claimed",
                  "exercise_ratio", "heavy_drinker_ratio",
                  "avg_stress", "avg_self_health", "female_ratio", "household_size",
                  "total_inpatient_use", "total_outpatient_use", "total_emergency_use", "n_insurance",
                  "health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other")

par(mfrow = c(3, 3))
for (col in head(numeric_vars, 9)) {
  boxplot(med[[col]], main = paste("Boxplot of", col), col = "lightblue")
}
par(mfrow = c(1, 1))

# 종속변수 추가 (% 기준 다름)
library(dplyr)
quantiles <- quantile(med$log_H_OOP, probs = c(0.6, 0.7, 0.8, 0.9), na.rm = TRUE)
med <- med %>%
  mutate(
    H_OOP_group_10 = ifelse(log_H_OOP >= quantiles[4], 1, 0),
    H_OOP_group_20 = ifelse(log_H_OOP >= quantiles[3], 1, 0),
    H_OOP_group_30 = ifelse(log_H_OOP >= quantiles[2], 1, 0),
    H_OOP_group_40 = ifelse(log_H_OOP >= quantiles[1], 1, 0)
  )

##### 2단계 데이터 분할 ##### 
set.seed(42)

# 가구 ID 단위로 분할 
hhid_unique <- unique(med$HHID)
train_hhid <- sample(hhid_unique, size = floor(0.7 * length(hhid_unique)))

# 데이터 분할
train <- med[med$HHID %in% train_hhid, ]
valid <- med[!med$HHID %in% train_hhid, ]

##### 3-1단계 해석용 로지스틱 #####
library(car)
library(broom)
library(pROC)

# 1. 전 변수 로지스틱 회귀모델
formula <- as.formula(paste("H_OOP_group ~", paste(c(numeric_vars, factor_vars), collapse = " + ")))
logit_model_full <- glm(formula, data = train, family = binomial)
summary(logit_model_full)

# 2. 다중공선성 점검
insurance_vars <- c("health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other")
train <- train[, !(names(train) %in% insurance_vars)]
valid <- valid[, !(names(valid) %in% insurance_vars)]
numeric_vars <- setdiff(numeric_vars, insurance_vars) # 선형성 발생하는 변수 제거

formula <- as.formula(paste("H_OOP_group ~", paste(c(numeric_vars, factor_vars), collapse = " + ")))
logit_model_full <- glm(formula, data = train, family = binomial)

vif_values <- vif(logit_model_full)
print(vif_values)

# 3. 모델 계수 해석 (요약표)
summary(logit_model_full)

# 4. 오즈비 및 신뢰구간
odds_ratios <- exp(coef(logit_model_full))
conf_int <- exp(confint(logit_model_full))
warnings()
odds_summary <- cbind(OR = odds_ratios, CI_low = conf_int[, 1], CI_high = conf_int[, 2])
print(round(odds_summary, 3))

# 5. 설명력 지표 확인
cat("AIC:", AIC(logit_model_full), "\n")
cat("Pseudo R-squared (McFadden):", 1 - logit_model_full$deviance / logit_model_full$null.deviance, "\n")

# 6. 참고용 성능지표 (AUC)
train_pred_prob <- predict(logit_model_full, type = "response")
roc_obj <- roc(train$H_OOP_group, train_pred_prob)
auc_value <- auc(roc_obj)
cat("AUC:", auc_value, "\n")

# 7. valid data 검증
valid_pred_prob <- predict(logit_model_full, newdata = valid, type = "response")
valid_pred_class <- ifelse(valid_pred_prob >= 0.5, 1, 0)
library(caret)
confusionMatrix(factor(valid_pred_class), factor(valid$H_OOP_group), positive="1")
roc_obj_valid <- roc(valid$H_OOP_group, valid_pred_prob)
auc(roc_obj_valid)
plot(roc_obj_valid, main = "ROC Curve (Valid)")

##### 3-2 예측성능 평가 및 개선 #####

# 1. stepwise 변수선택 (AIC 기준)
logit_step <- step(logit_model_full, direction = "both", trace = FALSE)
summary(logit_step)

# 2. 예측 성능 평가 (train, valid)
train_pred_prob_step <- predict(logit_step, type = "response")
valid_pred_prob_step <- predict(logit_step, newdata = valid, type = "response")

# 3. cut-off 
valid_pred_class_step_05 <- ifelse(valid_pred_prob_step >= 0.5, 1, 0)

# 4. confusion Matrix
confusionMatrix(factor(valid_pred_class_step_05), factor(valid$H_OOP_group), positive="1")

# cutoff 0.3 적용
valid_pred_class_step_03 <- ifelse(valid_pred_prob_step >= 0.3, 1, 0)
cat("Confusion Matrix (cutoff = 0.3)\n")
print(confusionMatrix(factor(valid_pred_class_step_03), factor(valid$H_OOP_group), positive="1"))

# Cutoff 0.2 적용
valid_pred_class_step_02 <- ifelse(valid_pred_prob_step >= 0.2, 1, 0)
cat("Confusion Matrix (cutoff = 0.2)\n")
print(confusionMatrix(factor(valid_pred_class_step_02), factor(valid$H_OOP_group, positive="1")))

### 여러 종속변수 대입 ###

# 함수화
library(caret)
library(pROC)

run_stepwise_logit_multi_cutoff <- function(dep_var, train, valid, numeric_vars, factor_vars, cutoffs = c(0.5, 0.3, 0.2)) {
  cat("\n===== 종속변수:", dep_var, "=====\n")
  
  # 1. 포뮬러 생성
  formula <- as.formula(paste(dep_var, "~", paste(c(numeric_vars, factor_vars), collapse = " + ")))
  
  # 2. full → stepwise 모델
  full_model <- glm(formula, data = train, family = binomial)
  model <- step(full_model, direction = "both", trace = FALSE)
  
  # 3. 예측 확률
  valid_prob <- predict(model, newdata = valid, type = "response")
  
  # 4. AUC & R²
  roc_obj <- roc(valid[[dep_var]], valid_prob)
  auc_val <- auc(roc_obj)
  r2_val <- 1 - model$deviance / model$null.deviance
  cat(sprintf("AUC: %.4f | McFadden R²: %.4f\n", auc_val, r2_val))
  
  # 5. Cutoff별 지표
  for (cut in cutoffs) {
    cat(sprintf("\n-- Cutoff = %.2f --\n", cut))
    valid_pred <- ifelse(valid_prob >= cut, 1, 0)
    cm <- confusionMatrix(factor(valid_pred), factor(valid[[dep_var]]), positive = "1")
    
    acc <- cm$overall['Accuracy']
    kappa <- cm$overall['Kappa']
    sens <- cm$byClass['Sensitivity']
    spec <- cm$byClass['Specificity']
    prec <- cm$byClass['Precision']
    f1   <- cm$byClass['F1']
    
    print(cm$table)
    cat(sprintf("Accuracy: %.4f | Kappa: %.4f\n", acc, kappa))
    cat(sprintf("Recall(Sens): %.4f | Specificity: %.4f | Precision: %.4f | F1-score: %.4f\n",
                sens, spec, prec, f1))
  }
  
  # 6. ROC 시각화
  plot(roc_obj, main = paste("ROC Curve for", dep_var))
}


# 종속변수별 비교 
target_vars <- c("H_OOP_group", "H_OOP_group_10", "H_OOP_group_20", "H_OOP_group_30", "H_OOP_group_40")

for (target in target_vars) {
  run_stepwise_logit_multi_cutoff(dep_var = target, train = train, valid = valid,
                                  numeric_vars = numeric_vars, factor_vars = factor_vars,
                                  cutoffs = c(0.5, 0.3, 0.2))
}

##### 3-3단계 정규화 회귀 (Lasso & Ridge) #####
install.packages("glmnet")
library(glmnet)

# 1. 모델용 데이터 준비: model.matrix로 범주형 → 더미 변환
x_train <- model.matrix(as.formula(paste("~", paste(c(numeric_vars, factor_vars), collapse = " + "))),
                        data = train)[, -1]  # Intercept 제거
y_train <- as.numeric(as.character(train$H_OOP_group))  # factor → numeric (0,1)

x_valid <- model.matrix(as.formula(paste("~", paste(c(numeric_vars, factor_vars), collapse = " + "))),
                        data = valid)[, -1]
y_valid <- as.numeric(as.character(valid$H_OOP_group))

# 2. Lasso 회귀 (alpha = 1)
cv_lasso <- cv.glmnet(x_train, y_train, alpha = 1, family = "binomial", type.measure = "auc")
plot(cv_lasso)
best_lambda_lasso <- cv_lasso$lambda.min
cat("Best lambda (Lasso):", best_lambda_lasso, "\n")

# 3. Ridge 회귀 (alpha = 0)
cv_ridge <- cv.glmnet(x_train, y_train, alpha = 0, family = "binomial", type.measure = "auc")
plot(cv_ridge)
best_lambda_ridge <- cv_ridge$lambda.min
cat("Best lambda (Ridge):", best_lambda_ridge, "\n")

# 4. 성능 비교 (검증셋 AUC 및 confusion matrix)
library(pROC)
library(caret)

# 예측값 (Lasso)
pred_prob_lasso <- predict(cv_lasso, s = "lambda.min", newx = x_valid, type = "response")
roc_lasso <- roc(y_valid, as.numeric(pred_prob_lasso))
auc_lasso <- auc(roc_lasso)
cat("Lasso AUC:", auc_lasso, "\n")

# 예측값 (Ridge)
pred_prob_ridge <- predict(cv_ridge, s = "lambda.min", newx = x_valid, type = "response")
roc_ridge <- roc(y_valid, as.numeric(pred_prob_ridge))
auc_ridge <- auc(roc_ridge)
cat("Ridge AUC:", auc_ridge, "\n")

# Cutoff 기준 분류 (Lasso, cutoff 0.3 예시)
lasso_pred_class_03 <- ifelse(pred_prob_lasso >= 0.3, 1, 0)
confusionMatrix(factor(lasso_pred_class_03), factor(y_valid))

# 필요시 다양한 cutoff 반복해서 비교 가능
