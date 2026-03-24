##### 데이터 불러오기 #####

install.packages("haven")
library(haven)

# 2020년(a) 
hh_20 <- read_dta("a_hh.dta")
ind_20 <- read_dta("a_ind.dta")
phi_20 <- read_dta("a_phi.dta")

# 2021년(b)
hh_21 <- read_dta("b_hh.dta")
ind_21 <- read_dta("b_ind.dta")
phi_21 <- read_dta("b_phi.dta")

# 2022년(c)
hh_22 <- read_dta("c_hh.dta")
ind_22 <- read_dta("c_ind.dta")
phi_22 <- read_dta("c_phi.dta")

View(hh_20)
View(ind_20)
View(phi_20)

##### hh 설명변수 선택 #####
library(dplyr)

# 필요 변수 추출 
needed_vars <- c("HHID", "DATE_Y", "REGION1", "H_INC_TOT", "PROP", 
                 "CUSTM_BENF2_D", "H_OOP")

# 각 연도별 hh 데이터에서 필요한 변수만 추출
hh_20_sel <- hh_20 %>% mutate(DATE_Y = 2020) %>% select(all_of(needed_vars))
hh_21_sel <- hh_21 %>% mutate(DATE_Y = 2021) %>% select(all_of(needed_vars))
hh_22_sel <- hh_22 %>% mutate(DATE_Y = 2022) %>% select(all_of(needed_vars))

# 병합
hh_all <- bind_rows(hh_20_sel, hh_21_sel, hh_22_sel)
View(hh_all)

##### ind 가구 단위 파생변수 생성 #####

# Step 1. 연도 변수 추가
ind_20$DATE_Y <- 2020
ind_21$DATE_Y <- 2021
ind_22$DATE_Y <- 2022

# Step 2. 병합
ind_all <- bind_rows(ind_20, ind_21, ind_22)

# Step 3. 사용자 정의 결측 처리 함수
is_missing_custom <- function(x) {
  is.na(x) | x %in% c(-9, -8, -1)
}

# Step 4. 파생 변수 생성: IND → HHID + DATE_Y 단위 요약
ind_final <- ind_all %>%
  group_by(HHID, DATE_Y) %>%
  summarise(
    household_size = n(),
    
    # 성별 비율: 유효 응답자 기준
    female_ratio = ifelse(
      sum(!is_missing_custom(SEX)) == 0,
      NA,
      sum(SEX == 2, na.rm = TRUE) / sum(!is_missing_custom(SEX))
    ),
    
    # 최고 연령 (결측 보정)
    max_age = if (all(is_missing_custom(BIRTH_Y))) NA_real_ else max(DATE_Y - BIRTH_Y, na.rm = TRUE),
    
    # 최고 교육수준
    max_edu = if (all(is_missing_custom(EDU))) NA_real_ else max(EDU, na.rm = TRUE),
    
    # 의료보장 유형별 비율
    health_ins_job = ifelse(
      sum(!is_missing_custom(HEALTH_INS)) == 0, NA,
      sum(HEALTH_INS %in% c(1, 2), na.rm = TRUE) / sum(!is_missing_custom(HEALTH_INS))
    ),
    health_ins_local = sum(HEALTH_INS %in% c(3, 4), na.rm = TRUE) / sum(!is_missing_custom(HEALTH_INS)),
    health_ins_support = sum(HEALTH_INS %in% c(5, 6), na.rm = TRUE) / sum(!is_missing_custom(HEALTH_INS)),
    health_ins_other = sum(HEALTH_INS %in% c(7, 8), na.rm = TRUE) / sum(!is_missing_custom(HEALTH_INS)),
    
    # 포함 여부 변수 (논리 → 정수)
    has_disabled = as.integer(any(DISA_YN == 1, na.rm = TRUE)),
    has_chronic = as.integer(any(CD == 1, na.rm = TRUE)),
    has_smoker = as.integer(any(S1 %in% c(1, 2), na.rm = TRUE)),
    has_depression = as.integer(any(HS2_YN == 1, na.rm = TRUE)),
    has_unmet_need = as.integer(any(AH1 == 1, na.rm = TRUE)),
    has_regular_provider = as.integer(any(USC1_YN == 1, na.rm = TRUE)),
    
    # 운동 실천 비율
    exercise_ratio = ifelse(
      sum(!is_missing_custom(P1)) == 0, NA,
      sum(P1 == 1, na.rm = TRUE) / sum(!is_missing_custom(P1))
    ),
    
    # 평균 걷기 일수 (8 → 0으로, -9 등은 NA로)
    avg_walk_days = mean(ifelse(P2 == 8, 0, ifelse(is_missing_custom(P2), NA, P2)), na.rm = TRUE),
    
    # 과음자 비율
    heavy_drinker_ratio = ifelse(
      sum(!is_missing_custom(D1)) == 0, NA,
      sum(D1 %in% c(6, 7, 8), na.rm = TRUE) / sum(!is_missing_custom(D1))
    ),
    
    # 스트레스 평균 (역코딩)
    avg_stress = mean(ifelse(is_missing_custom(HS1), NA, 5 - HS1), na.rm = TRUE),
    
    # 주관적 건강 상태 평균
    avg_self_health = mean(ifelse(is_missing_custom(HS_SRH), NA, HS_SRH), na.rm = TRUE),
    
    # 의료 이용 건수 총합
    total_emergency_use = sum(ifelse(is_missing_custom(ERGUN), 0, ERGUN), na.rm = TRUE),
    total_inpatient_use = sum(ifelse(is_missing_custom(INGUN), 0, INGUN), na.rm = TRUE),
    total_outpatient_use = sum(ifelse(is_missing_custom(OUGUN), 0, OUGUN), na.rm = TRUE),
    
    .groups = "drop"
  )

##### phi 가구 단위 파생변수 생성 #####

# Step 1. 연도 변수 추가
phi_20$DATE_Y <- 2020
phi_21$DATE_Y <- 2021
phi_22$DATE_Y <- 2022

# Step 2. 병합
phi_all <- bind_rows(phi_20, phi_21, phi_22)

# Step 3. 사용자 정의 결측 처리 함수 (ind와 동일)
is_missing_custom <- function(x) {
  is.na(x) | x %in% c(-9, -8, -1)
}

# Step 4. HHID + DATE_Y 기준 파생변수 요약
phi_final <- phi_all %>%
  group_by(HHID, DATE_Y) %>%
  summarise(
    # 보험 건수 합계 (1건 1행 기준 → 행 수 세면 됨)
    n_insurance = n(),
    
    # 실손 또는 혼합형 보험 포함 여부 (PHI3: 2=실손, 3=혼합 → 하나라도 있으면 1)
    has_silson = as.integer(any(PHI3 %in% c(2, 3), na.rm = TRUE)),
    
    # 월 납입 보험료 총합 (PHI6)
    total_premium = sum(ifelse(is_missing_custom(PHI6), 0, PHI6), na.rm = TRUE),
    
    # 수령한 보험금 총합 (PHR3)
    total_claimed = sum(ifelse(is_missing_custom(PHR3), 0, PHR3), na.rm = TRUE),
    
    .groups = "drop"
  )

##### 데이터셋 병합 ##### 

# Step 1. hh_all + ind_final 병합
med_tmp <- left_join(hh_all, ind_final, by = c("HHID", "DATE_Y"))

# Step 2. 위 결과 + phi_summary 병합
med_all <- left_join(med_tmp, phi_final, by = c("HHID", "DATE_Y"))

# Step 3. 병합 점검 
nrow(med_all) # 18872
summary(med_all)
sum(duplicated(med_all[, c("HHID", "DATE_Y")])) # 중복 0

##### 데이터 클리닝 ##### 
library(tidyr)

### 1. 결측치 처리 ###
colMeans(is.na(med_all)) # 결측치 비율 ~3% 제거 

med_all <- med_all %>%
  # 1. 결측치 대체 (3% 이상 결측률 변수)
  mutate(
    # 보험 미가입 가구로 간주 → 0으로 대체
    n_insurance = ifelse(is.na(n_insurance), 0, n_insurance),
    total_premium = ifelse(is.na(total_premium), 0, total_premium),
    total_claimed = ifelse(is.na(total_claimed), 0, total_claimed),
    
    # 맞춤형 복지 대상: 응답 안 한 경우 기타(3)로 처리
    CUSTM_BENF2_D = ifelse(CUSTM_BENF2_D %in% c(1, 2), CUSTM_BENF2_D, 3),
    
    # 기타 3% 초과 결측치 → 평균 또는 0으로 대체
    avg_walk_days = ifelse(is.na(avg_walk_days), mean(avg_walk_days, na.rm = TRUE), avg_walk_days),
    avg_stress    = ifelse(is.na(avg_stress), mean(avg_stress, na.rm = TRUE), avg_stress),
    has_silson    = ifelse(is.na(has_silson), 0, has_silson)
  ) %>%
  
  # 2. 종속변수(H_OOP) 결측치 제거
  filter(!is.na(H_OOP))

# 3. 남은 결측치 중 3% 이하인 변수들 → 해당 행 제거
na_rate <- colMeans(is.na(med_all))
low_na_vars <- names(na_rate[na_rate > 0 & na_rate <= 0.03])
med_all <- med_all %>% drop_na(all_of(low_na_vars))

##### 종속변수 변환 #####

# 로그 변환 및 고지출군 분류 
med_all <- med_all %>%
  mutate(
    # 로그 변환
    log_H_OOP = log1p(H_OOP),
    
    # 고지출군 분류 (상위 10%)
    H_OOP_group = ifelse(H_OOP >= quantile(H_OOP, 0.9, na.rm = TRUE), 1, 0)
  ) 

# 분포 확인 
library(ggplot2)

ggplot(med_all, aes(x = H_OOP)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  scale_x_continuous(labels = scales::comma) +
  theme_minimal() +
  labs(title = "총 의료비(H_OOP) 분포", x = "의료비(원)", y = "가구 수")

ggplot(med_all, aes(x = log1p(H_OOP))) +
  geom_histogram(bins = 50, fill = "tomato", color = "black") +
  theme_minimal() +
  labs(title = "로그 변환된 총 의료비 분포", x = "log(의료비 + 1)", y = "가구 수")

##### 변수 정리 #####
str(med_all)
summary(med_all)

# 구별키
id_vars <- c("HHID", "DATE_Y")

# 종속변수 factor 변환
target_vars <- c("H_OOP", "log_H_OOP", "H_OOP_group") # 로지스틱 회귀에서는 H_OOP_group만 사용
med_all$H_OOP_group <- as.factor(med_all$H_OOP_group) 

# 수치형 설명변수 정규화
convert_vars <- c("total_inpatient_use", "total_outpatient_use", 
                  "total_emergency_use", "n_insurance",
                  "health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other")
med_all[convert_vars] <- lapply(med_all[convert_vars], function(x) as.numeric(as.character(x)))

numeric_vars <- c("H_INC_TOT", "PROP", "max_age",
                  "avg_walk_days", "total_premium", "total_claimed",
                  "exercise_ratio", "heavy_drinker_ratio",
                  "avg_stress", "avg_self_health", "female_ratio", "household_size",
                  "health_ins_job", "health_ins_local", "health_ins_support", "health_ins_other",
                  "total_inpatient_use", "total_outpatient_use", "total_emergency_use", "n_insurance")
med_all[numeric_vars] <- scale(med_all[numeric_vars]) # 스케일링 

# 범주형 설명변수 factor 변환
factor_vars <- c("REGION1", "CUSTM_BENF2_D", "max_edu",
                 "has_disabled", "has_chronic", "has_smoker", "has_depression",
                 "has_unmet_need", "has_regular_provider","has_silson")
med_all[factor_vars] <- lapply(med_all[factor_vars], as.factor)

##### 파일로 저장 ##### 
write.csv(med_all, "med_all_pre.csv", row.names = FALSE)


##### 데이터 분할 ##### 
##### 예측모델 만드는 script 상 변수명 med #####
set.seed(42)

# 가구 ID 단위로 분할 
hhid_unique <- unique(med$HHID)
train_hhid <- sample(hhid_unique, size = floor(0.7 * length(hhid_unique)))

# 데이터 분할
train <- med[med_$HHID %in% train_hhid, ]
valid <- med[!med$HHID %in% train_hhid, ]