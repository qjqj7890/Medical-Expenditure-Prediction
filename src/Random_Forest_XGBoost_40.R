
### 1. 사전 정리
library(rpart)
library(rpart.plot)
library(caret)
library(randomForest)
library(xgboost)
library(Matrix)
library(dplyr)
library(pROC)
library(MLmetrics)

#confusion matrix 함수
conf_m <- function(pred, ref) {
  all_lvls <- union(levels(factor(pred)), levels(factor(ref)))
  pred1 <- factor(pred, levels = all_lvls)
  ref1  <- factor(ref,  levels = all_lvls)
  print(confusionMatrix(pred1, ref1))
}

#트리 생성 및 정오 행렬 자동 함수
making_tree <- function(ct, tr, va) {
  pred.tr <- predict(ct, tr, type='class')
  cat("\n===train===\n")
  conf_m(pred.tr, tr$H_OOP_group)
  
  pred.va <- predict(ct, va, type='class')
  cat("\n===valid===\n")
  conf_m(pred.va, va$H_OOP_group)
}

med <- read.csv("med_all_pre.csv")
# 종속변수 추가: 상위 10%, 40% 기준 고지출군 분류
quantiles <- quantile(med$log_H_OOP, probs = c(0.6, 0.9), na.rm = TRUE)
med <- med %>%
  mutate(
    H_OOP_group_40 = ifelse(log_H_OOP >= quantiles[1], 1, 0),
    H_OOP_group_10 = ifelse(log_H_OOP >= quantiles[2], 1, 0)
  )
med <- subset(med, select=-c(H_OOP, log_H_OOP, health_ins_support, H_OOP_group, H_OOP_group_10))
med <- rename(med, H_OOP_group=H_OOP_group_40)

set.seed(42)

# 가구 ID 단위로 분할 
hhid_unique <- unique(med$HHID)
train_hhid <- sample(hhid_unique, size = floor(0.7 * length(hhid_unique)))

# 데이터 분할
train <- med[med$HHID %in% train_hhid, ]
valid <- med[!med$HHID %in% train_hhid, ]



### 2. 트리 생성 및 정오행렬

# 1) 기본 분류나무
default.ct <- rpart(H_OOP_group ~ ., data = train, method = 'class')
prp(default.ct, type=1, extra=1, under=TRUE, split.font=1, varlen=-10)
making_tree(default.ct, train, valid)

# cp값 비교
cv.ct <- rpart(H_OOP_group ~ ., data = train, method = 'class',
               cp = 0.0001, minsplit = 1, xval = 10)
printcp(cv.ct)


# 2) 최소 xerror 기준
min_xe.ct <- rpart(H_OOP_group ~ ., data = train, method = 'class',
                   cp = 0.001194427)
prp(min_xe.ct, type=1, under=TRUE, split.font=1, varlen=-10)
making_tree(min_xe.ct, train, valid)


# 3) 1-SE 규칙
one_se.ct <- rpart(H_OOP_group ~ ., data = train, method = 'class',
                   cp = 0.00238854)
prp(one_se.ct, type=1, extra=1, under=TRUE, split.font=1, varlen=-10)
making_tree(one_se.ct, train, valid)


# 4) 랜덤 포레스트
rf <- randomForest(as.factor(H_OOP_group) ~ ., data = train, ntree = 500,
                   mtry = 5, nodesize = 5, importance = TRUE)
varImpPlot(rf, type = 1)

rf.pred <- predict(rf, valid)
conf_m(rf.pred, valid$H_OOP_group)


# 5) XGBoost
train$H_OOP_group  <- factor(train$H_OOP_group)
valid$H_OOP_group  <- factor(valid$H_OOP_group,
                             levels = levels(train$H_OOP_group))

pos_lvl <- levels(train$H_OOP_group)[2]
train$label <- ifelse(train$H_OOP_group == pos_lvl, 1, 0)
valid$label <- ifelse(valid$H_OOP_group == pos_lvl, 1, 0)

x_cols <- setdiff(names(train), c("H_OOP_group", "label"))
mm_train <- Matrix::sparse.model.matrix(~ . -1, data = train[, x_cols])
mm_valid <- Matrix::sparse.model.matrix(~ . -1, data = valid[, x_cols])

dtrain <- xgb.DMatrix(mm_train, label = train$label)
dvalid <- xgb.DMatrix(mm_valid, label = valid$label)

params <- list(
  objective   = "binary:logistic",
  eval_metric = "auc",
  eta = 0.05, max_depth = 6,
  subsample = 0.8, colsample_bytree = 0.8
)

xgb_fit <- xgb.train(
  params, dtrain,
  nrounds = 1000,
  watchlist = list(valid = dvalid),
  early_stopping_rounds = 30,
  print_every_n = 10
)

pr <- predict(xgb_fit, dvalid)
pred <- ifelse(pr > 0.5, 1, 0)
cat("\n=== XGBoost valid ===\n")
conf_m(pred, valid$label)





# 3. AUC


get_auc <- function(model, newdata, pos) {
  probs <- predict(model, newdata, type = "prob")[, pos]
  roc_obj <- roc(response  = newdata$H_OOP_group,
                 predictor = probs,
                 levels    = levels(newdata$H_OOP_group),
                 positive  = pos)
  auc(roc_obj)
}

# ── 1. rpart 세 가지 트리 ──────────────────────────────────────────────
auc_default <- get_auc(default.ct , valid, pos_lvl) 
auc_min_xe  <- get_auc(min_xe.ct  , valid, pos_lvl)
auc_one_se  <- get_auc(one_se.ct  , valid, pos_lvl)

# ── 2. Random Forest ────────────────────────────────────────────────────
auc_rf <- get_auc(rf, valid, pos_lvl)

# ── 3. XGBoost ──────────────────────────────────────────────────────────
# XGBoost는 이미 확률 벡터(pr_vec)를 반환하므로 별도 함수 사용
pr_xgb <- predict(xgb_fit, dvalid)          # 길이 == nrow(valid)
roc_xgb <- roc(response  = valid$H_OOP_group,
               predictor = pr_xgb,
               levels    = levels(valid$H_OOP_group),
               positive  = pos_lvl)
auc_xgb <- auc(roc_xgb)

# ── 4. 결과 요약 ─────────────────────────────────────────────────────────
auc_tbl <- data.frame(
  Model = c("rpart_default", "rpart_min_xe", "rpart_one_se",
            "RandomForest", "XGBoost"),
  AUC   = c(auc_default, auc_min_xe, auc_one_se, auc_rf, auc_xgb)
)

print(auc_tbl)



# 4. F1-score

get_f1 <- function(pred, ref, positive) {
  MLmetrics::F1_Score(
    y_pred   = as.character(pred),    # MLmetrics는 character 벡터 요구
    y_true   = as.character(ref),
    positive = positive               # 양성(label 1) 지정
  )
}

## ── 1. rpart 3종 ────────────────────────────────────────────────
pred_default <- predict(default.ct, valid, type = "class")
f1_default   <- get_f1(pred_default, valid$H_OOP_group, pos_lvl)

pred_minxe   <- predict(min_xe.ct,  valid, type = "class")
f1_minxe     <- get_f1(pred_minxe,  valid$H_OOP_group, pos_lvl)

pred_onese   <- predict(one_se.ct,  valid, type = "class")
f1_onese     <- get_f1(pred_onese,  valid$H_OOP_group, pos_lvl)

## ── 2. Random Forest ───────────────────────────────────────────
pred_rf      <- predict(rf, valid)          # 분류일 땐 기본이 class
f1_rf        <- get_f1(pred_rf, valid$H_OOP_group, pos_lvl)

## ── 3. XGBoost ─────────────────────────────────────────────────
# 확률 → 라벨 (threshold 0.50)  : 필요에 따라 0.35 등으로 조정 가능
prob_xgb     <- predict(xgb_fit, dvalid)
pred_xgb     <- factor(
  ifelse(prob_xgb > 0.50, pos_lvl, levels(valid$H_OOP_group)[1]),
  levels = levels(valid$H_OOP_group)
)
f1_xgb       <- get_f1(pred_xgb, valid$H_OOP_group, pos_lvl)

## ── 4. 결과 요약 ────────────────────────────────────────────────
f1_tbl <- data.frame(
  Model = c("rpart_default", "rpart_min_xe", "rpart_one_se",
            "RandomForest",  "XGBoost"),
  F1    = c(f1_default, f1_minxe, f1_onese, f1_rf, f1_xgb)
)

print(f1_tbl)