
#### 전처리 추가 ####
# 1. FAM_N vs Household_size 중복 문제
# 결과 : FAM_N 제거
# 
# 2. CUSTM_BENF2_D vs Health_ins_support 중복 문제
# 해당 가구가 맞춤형 복지 대상인지 / 가구원중 의료급여 수급자 비율
# 의료급여 수급자는 대부분 저소득층이며, 맞춤형 복지 대상 선정 기준 역시
# 저소득층을 타깃으로 하고 있기에 유사한 정보를 반영한다.
# 결과: Health_ins_support 제거
# 
# 3. n_insurance vs total_premium 중복 문제
# 보험 건수 / 납입액 (민간기준)
# 결과: ?

library(ggplot2)
library(dplyr)

##### 데이터 불러오기 #####
med <- read.csv("D:/Gahyun/2025/BD/med_all_pre.csv")

##### 데이터 분할 ##### 
##### 예측모델 만드는 script 상 변수명 med #####
set.seed(42)

# 가구 ID 단위로 분할 
hhid_unique <- unique(med$HHID)
train_hhid <- sample(hhid_unique, size = floor(0.7 * length(hhid_unique)))

# 데이터 분할
quantiles <- quantile(med$log_H_OOP, probs = c(0.6, 0.9), na.rm = TRUE)

med <- med %>%
  mutate(
    H_OOP_group_40 = ifelse(log_H_OOP >= quantiles[1], 1, 0),
  )

train <- med[med$HHID %in% train_hhid, ]
valid <- med[!med$HHID %in% train_hhid, ]




#### NN ####
library(neuralnet)

# neural net용 numeric 변환
train$H_OOP_group_num <- as.numeric(as.character(train$H_OOP_group))
valid$H_OOP_group_num <- as.numeric(as.character(valid$H_OOP_group))

# neural net용 numeric 변환 40
train$H_OOP_group_num40 <- as.numeric(as.character(train$H_OOP_group_40))
valid$H_OOP_group_num40 <- as.numeric(as.character(valid$H_OOP_group_40))

# 더미변수 처리
X_train <- model.matrix(~ . - HHID - DATE_Y - H_OOP - log_H_OOP - H_OOP_group - H_OOP_group_num
                        - H_OOP_group_40 -H_OOP_group_num40,
                        data = train)[, -1]

X_valid <- model.matrix(~ . - HHID - DATE_Y - H_OOP - log_H_OOP - H_OOP_group - H_OOP_group_num
                        - H_OOP_group_40 -H_OOP_group_num40,
                        data = valid)[, -1]

df_nn <- data.frame(H_OOP_group_num = train$H_OOP_group_num, X_train)
df_nn40 <- data.frame(H_OOP_group_num40 = train$H_OOP_group_num40, X_train)



# 뉴럴넷
nn <- neuralnet(H_OOP_group_num ~ ., 
                data = df_nn,
                hidden = 3,
                linear.output = FALSE)

nn40 <- neuralnet(H_OOP_group_num40 ~ ., 
                data = df_nn40,
                hidden = 3,
                linear.output = FALSE)



# 평가
pred <- compute(nn, X_valid)$net.result
pred40 <- compute(nn40, X_valid)$net.result

get_metrics <- function(pred, true, cutoff_label) {
  tab <- table(Predicted = pred, Actual = true)
  
  TP <- tab["1", "1"]
  TN <- tab["0", "0"]
  FP <- tab["1", "0"]
  FN <- tab["0", "1"]
  
  accuracy <- (TP + TN) / sum(tab)
  sensitivity <- TP / (TP + FN)  # 민감도 (Recall)
  specificity <- TN / (TN + FP)  # 특이도
  precision   <- TP / (TP + FP)  # 정밀도
  f1_score    <- 2 * (precision * sensitivity) / (precision + sensitivity)
  
  cat(paste0("=== Cutoff ", cutoff_label, " ===\n"))
  cat("Accuracy   :", round(accuracy, 4), "\n")
  cat("Sensitivity:", round(sensitivity, 4), "\n")
  cat("Specificity:", round(specificity, 4), "\n")
  cat("Precision  :", round(precision, 4), "\n")
  cat("F1-score   :", round(f1_score, 4), "\n\n")
}


# cutoff 0.2
pred_02 <- ifelse(pred >= 0.2, 1, 0)
get_metrics(pred_02, valid$H_OOP_group_num, "0.2")

# cutoff 0.5
pred_05 <- ifelse(pred >= 0.5, 1, 0)
get_metrics(pred_05, valid$H_OOP_group_num, "0.5")

# 40 cutoff 0.2
pred40_02 <- ifelse(pred40 >= 0.2, 1, 0)
get_metrics(pred40_02, valid$H_OOP_group_num, "0.2")

# 40 cutoff 0.5
pred40_05 <- ifelse(pred40 >= 0.5, 1, 0)
get_metrics(pred40_05, valid$H_OOP_group_num, "0.5")





#### 해석 ####
# Cutoff = 0.2의 경우
# accuracy는 0.5보다 다소 떨어지더라도
# sensitivity 증가로 고지출 가구를 잘 포착(False Positive(0인데 1로 예측) 증가)
# 보건정책이 “고지출 가구 선제적 포착”이라면 0.2 중요

# Cutoff = 0.5의 경우
# 전체 accuracy는 가장 좋지만, 고지출 가구 중 절반 이상을 놓침
# 민감도가 낮아서 위험가구 놓칠 가능성 큼

library(pROC)
roc_obj <- roc(valid$H_OOP_group_num, pred)
roc_obj40 <- roc(valid$H_OOP_group_num40, pred40)

# ROC 커브 그리기
plot(roc_obj, 
     col = "#1c61b6", 
     lwd = 2, 
     main = "ROC",
     print.auc = TRUE)

plot(roc_obj40, 
     col = "#1c61b6", 
     lwd = 2, 
     main = "ROC",
     print.auc = TRUE)

# AUC 값 출력
cat("AUC:", auc(roc_obj), "\n")
cat("AUC:", auc(roc_obj40), "\n")








####### Step 2 : 활성화함수 변경, stepmax(반복횟수) 늘리기########
nn2 <- neuralnet(H_OOP_group_num ~ ., 
                data = df_nn,
                hidden = 3,
                linear.output = FALSE,
                act.fct = "tanh",
                stepmax = 3e5)

# #nn2_40 <- neuralnet(H_OOP_group_num40 ~ ., 
#                  data = df_nn40,
#                  hidden = c(5, 3),
#                  linear.output = FALSE,
#                  act.fct = "tanh",
#                  stepmax = 5e5)
# converge 되지 않아 포기

#평가
pred2 <- compute(nn2, X_valid)$net.result
pred2_40 <- compute(nn2_40, X_valid)$net.result



#nn2 cutoff 0.5
pred2_05 <- ifelse(pred2 >= 0.5, 1, 0)
get_metrics(pred2_05, valid$H_OOP_group_num, "0.5")

#nn2 cutoff 0.2
pred2_02 <- ifelse(pred2 >= 0.2, 1, 0)
get_metrics(pred2_02, valid$H_OOP_group_num, "0.2")

#nn2 40 cutoff 0.5
pred2_40_05 <- ifelse(pred2_40 >= 0.5, 1, 0)
get_metrics(pred2_40_05, valid$H_OOP_group_num40, "0.5")

#nn2 40 cutoff 0.2
pred2_40_02 <- ifelse(pred2_40 >= 0.2, 1, 0)
get_metrics(pred2_40_02, valid$H_OOP_group_num40, "0.2")




# ROC
roc_obj2 <- roc(valid$H_OOP_group_num, pred2)
roc_obj2_40 <- roc(valid$H_OOP_group_num40, pred2_40)

# ROC 커브 그리기
plot(roc_obj2, 
     col = "#1c61b6", 
     lwd = 2, 
     main = "ROC",
     print.auc = TRUE)

plot(roc_obj2_40, 
     col = "#1c61b6", 
     lwd = 2, 
     main = "ROC",
     print.auc = TRUE)

# AUC 값 출력
cat("AUC:", auc(roc_obj2), "\n")
cat("AUC:", auc(roc_obj2_40), "\n")
