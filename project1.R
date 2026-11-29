# 패키지 설치 (최초 1회만 실행)
install.packages("foreign")
install.packages("dplyr")

# 패키지 불러오기
library(foreign)
library(dplyr)

# GOMS 원자료 불러오기
goms <- read.spss(file.choose(),
                  use.value.labels = FALSE,
                  to.data.frame = TRUE)

# 데이터 확인
dim(goms)
View(goms)

# 연구에 필요한 변수 선택
data <- goms %>%
  select(g191pid, g191a297, g191a144,
         g191a122, g191a141, g191sex,
         g191age, g191a021, g191wt)

# 변수명 변경
names(data) <- c("id", "turnover", "match",
                 "income", "satisfaction", "gender",
                 "age", "position", "weight")

# 데이터 확인
dim(data)
View(data)
str(data)
summary(data)

# 종사상 지위별 빈도 확인
table(data$position, useNA = "ifany")

# 임금근로자 추출
data <- data %>%
  filter(position %in% c(1, 2, 3))

# 표본 수 확인
dim(data)

# 임금이 0 이하인 사례 확인
table(data$income[data$income <= 0])

# 임금이 0 이하인 사례 제외
data <- data %>%
  filter(income > 0)

# 결측치 확인
colSums(is.na(data))

# 표본 수 확인
dim(data)

# 더미변수 생성
data$turnover <- ifelse(data$turnover == 1, 1, 0)
data$gender <- ifelse(data$gender == 2, 1, 0)
data$regular <- ifelse(data$position == 1, 1, 0)

# 더미 코딩 결과 확인
table(data$turnover)
table(data$gender)
table(data$regular)

# 더미변수별 비율 확인
prop.table(table(data$turnover))
prop.table(table(data$gender))
prop.table(table(data$regular))

# 전체 기초통계량 확인
summary(data)

# 월평균 임금 분포 확인
hist(data$income, main = "Income",
     xlab = "Monthly Income")

boxplot(data$income, main = "Income")

# 연령 분포 확인
hist(data$age, main = "Age",
     xlab = "Age")

boxplot(data$age, main = "Age")

# 월평균 임금 이상치 확인
summary(boxplot.stats(data$income)$out)
length(boxplot.stats(data$income)$out)

# 연령 이상치 확인
summary(boxplot.stats(data$age)$out)
length(boxplot.stats(data$age)$out)

# 월평균 임금 로그 변환
data$log_income <- log(data$income)

# 로그 변환 결과 확인
summary(data$log_income)

# 그래프를 나란히 배치
par(mfrow = c(1, 2))

# 로그 변환 전
hist(data$income, main = "Original Income")

# 로그 변환 후
hist(data$log_income, main = "Log Income")

# 그래프 배치 초기화
par(mfrow = c(1, 1))

# 패키지 설치 (최초 1회)
install.packages("psych")
library(psych)

# 로그 변환 전후 기술통계 비교
describe(data[, c("income", "log_income", "age")])

# 원래 임금을 사용한 모형
model_raw <- glm(turnover ~ match + income +
                   satisfaction + gender + age + regular,
                 data = data, family = binomial)

# 로그 변환 임금을 사용한 모형
model_log <- glm(turnover ~ match + log_income +
                   satisfaction + gender + age + regular,
                 data = data, family = binomial)

# 모형 적합도 비교
AIC(model_raw, model_log)

# 원래 임금의 선형성 검토
anova(model_raw,
      update(model_raw, . ~ . + I(income^2)),
      test = "Chisq")

# 로그 변환 임금의 선형성 검토
anova(model_log,
      update(model_log, . ~ . + I(log_income^2)),
      test = "Chisq")

# 연령의 선형성 검토
anova(model_raw,
      update(model_raw, . ~ . + I(age^2)),
      test = "Chisq")

# 원래 임금 모형의 Cook's Distance 산출
cook <- cooks.distance(model_raw)

# 기초통계량 확인
summary(cook)

# Cook's Distance가 1보다 큰 사례 수
sum(cook > 1)

# Cook's Distance 그래프
plot(cook, type = "h",
     main = "Cook's Distance")
abline(h = 1, col = "red")

# 연령 평균중심화
data$age_c <- data$age - mean(data$age)

# 연령 제곱항 생성
data$age_c2 <- data$age_c^2

# 결과 확인
summary(data$age_c)
summary(data$age_c2)

# 연령 제곱항을 포함한 수정 모형
model_new <- glm(turnover ~ match + income +
                   satisfaction + gender + age_c +
                   age_c2 + regular,
                 data = data, family = binomial)

# 회귀분석 결과 확인
summary(model_new)

# 기존 모형과 수정 모형의 적합도 비교
AIC(model_raw, model_new)

# 수정 모형에서 임금 로그 변환 여부 재검토
AIC(model_new,
    update(model_new, . ~ . - income + log_income))

# 월평균 임금
anova(model_new,
      update(model_new, . ~ . + I(income^2)),
      test = "Chisq")

# 전공·직무 일치도
anova(model_new,
      update(model_new, . ~ . - match + factor(match)),
      test = "Chisq")

# 업무만족도
anova(model_new,
      update(model_new, . ~ . - satisfaction +
               factor(satisfaction)),
      test = "Chisq")

# 패키지 설치 (최초 1회)
install.packages("car")
library(car)

# 다중공선성 확인
vif(model_new)

# 전공·직무 일치도 빈도 및 비율
table(data$match)
prop.table(table(data$match))

# 업무만족도 빈도 및 비율
table(data$satisfaction)
prop.table(table(data$satisfaction))

# 두 변수를 범주형으로 투입한 모형
model_factor <- glm(turnover ~ factor(match) +
                      income + factor(satisfaction) +
                      gender + age_c + age_c2 + regular,
                    data = data, family = binomial)

# 회귀분석 결과 확인
summary(model_factor)

# 모형 적합도 비교
AIC(model_new, model_factor)

# 모형 개선 여부 검정
anova(model_new, model_factor, test = "Chisq")

# 다중공선성 확인
vif(model_factor)

# Cook's Distance 확인
cook_factor <- cooks.distance(model_factor)

summary(cook_factor)
sum(cook_factor > 1)

# 표본 크기를 고려한 추가 탐색
sum(cook_factor > 4 / nrow(data))

# 로그 변환 전후 모형 비교
AIC(model_factor,
    update(model_factor, . ~ . - income + log_income))

# 임금의 로그오즈 선형성 검토
anova(model_factor,
      update(model_factor, . ~ . + I(income^2)),
      test = "Chisq")

# 업무만족도 범주 통합
data$sat_group <- ifelse(data$satisfaction <= 2,
                         1, data$satisfaction - 1)

# 통합 결과 확인
table(data$sat_group)
prop.table(table(data$sat_group))

# 모형 1: 통제변수
model1 <- glm(turnover ~ gender + age_c +
                age_c2 + regular,
              data = data, family = binomial)

# 모형 2: 주요 독립변수 추가
model2 <- glm(turnover ~ gender + age_c +
                age_c2 + regular + factor(match) +
                income + factor(sat_group),
              data = data, family = binomial)

# 회귀분석 결과 확인
summary(model1)
summary(model2)

# 업무만족도 범주 통합에 따른 적합도 비교
AIC(model_factor, model2)
anova(model2, model_factor, test = "Chisq")

# 다중공선성
vif(model2)

# Cook's Distance
cook_final <- cooks.distance(model2)
summary(cook_final)
sum(cook_final > 1)
sum(cook_final > 4 / nrow(data))

# 임금의 로그오즈 선형성
anova(model2,
      update(model2, . ~ . + I(income^2)),
      test = "Chisq")

# 개인 ID 중복 여부 확인
sum(duplicated(data$id))

# 영향력이 가장 큰 10개 사례 확인
top10 <- order(cook_final, decreasing = TRUE)[1:10]

# 해당 사례를 제외한 비교 모형
model_check <- update(model2,
                      data = data[-top10, ])

# 제외 전후 회귀계수 비교
cbind(coef(model2), coef(model_check))

# 기술통계 및 상관분석에 사용할 변수 선택
desc_data <- data %>%
  select(turnover, match, income,
         satisfaction, gender, age, regular)

# 기술통계량 산출
describe(desc_data)

# Pearson 상관분석
cor_result <- corr.test(desc_data, adjust = "none")

# 상관계수 확인
round(cor_result$r, 3)

# 유의확률 확인
round(cor_result$p, 4)


#### 최종 로지스틱 회귀분석 ####

# 모형 1 회귀계수 및 오즈비
cbind(summary(model1)$coefficients,
      OR = exp(coef(model1)))

# 모형 2 회귀계수 및 오즈비
cbind(summary(model2)$coefficients,
      OR = exp(coef(model2)))

# 모형 1 오즈비 신뢰구간
exp(confint.default(model1))

# 모형 2 오즈비 신뢰구간
exp(confint.default(model2))

# 모형 1과 모형 2 비교
anova(model1, model2, test = "Chisq")

# AIC 비교
AIC(model1, model2)

# -2 Log Likelihood
deviance(model1)
deviance(model2)

# 패키지 설치 (최초 1회)
install.packages("performance")
library(performance)

# 모형별 Nagelkerke R²
r2_nagelkerke(model1)
r2_nagelkerke(model2)

# 변수별 우도비 검정
drop1(model2, test = "Chisq")

# 표준화 Pearson 잔차 확인
res <- rstandard(model2, type = "pearson")
summary(res)

# 영향력 후보 368명을 제외한 민감도 분석
model_check2 <- update(model2,
                       data = data[cook_final <= 4/nrow(data), ])

# 회귀계수 비교
cbind(coef(model2), coef(model_check2))

# 패키지 설치 (최초 1회)
install.packages("survey")
library(survey)

# 가중치 설정
design <- svydesign(ids = ~1,
                    weights = ~weight,
                    data = data)

# 가중치를 적용한 로지스틱 회귀분석
model_weight <- svyglm(formula(model2),
                       design = design,
                       family = quasibinomial())

# 분석 결과 확인
summary(model_weight)

# 가중치 적용 전후 회귀계수 비교
cbind(
  Unweighted = coef(model2),
  Weighted = coef(model_weight)
)


#### 이직준비 예측확률 산출 ####

# 전공·직무 일치도별 평균 예측확률
prob_match <- sapply(1:5, function(x) {
  mean(predict(model2,
               newdata = transform(data, match = x),
               type = "response"))
})

round(prob_match * 100, 2)

# 비교할 월평균 임금 설정 (만 원)
income_values <- seq(100, 500, by = 50)

# 임금 수준별 평균 예측확률
prob_income <- sapply(income_values, function(x) {
  mean(predict(model2,
               newdata = transform(data, income = x),
               type = "response"))
})

round(prob_income * 100, 2)

# 업무만족도별 평균 예측확률
prob_sat <- sapply(1:4, function(x) {
  mean(predict(model2,
               newdata = transform(data, sat_group = x),
               type = "response"))
})

round(prob_sat * 100, 2)



#### 그래프 제작 ####

# 전공·직무 일치도별 예측확률 그래프
plot(1:5, prob_match * 100,
     type = "b", pch = 19,
     ylim = c(0, 100),
     xlim = c(0.6, 5.4),
     xaxt = "n",
     xlab = "전공·직무 일치도",
     ylab = "이직준비 예측확률(%)")

axis(1, at = 1:5,
     labels = c("전혀 불일치", "불일치", "보통",
                "일치", "매우 일치"),
     cex.axis = 0.8)

text(1:5, prob_match * 100,
     labels = sprintf("%.2f", prob_match * 100),
     pos = 3, cex = 0.9)

# 월평균 임금별 예측확률 그래프
plot(income_values, prob_income * 100,
     type = "b", pch = 19,
     ylim = c(0, 100),
     xlim = c(70, 530),
     xlab = "월평균 임금(만원)",
     ylab = "이직준비 예측확률(%)")

text(income_values[c(1, 3, 5, 7, 9)],
     prob_income[c(1, 3, 5, 7, 9)] * 100,
     labels = sprintf("%.2f",
                      prob_income[c(1, 3, 5, 7, 9)] * 100),
     pos = 3, cex = 0.9)

# 업무만족도별 예측확률 그래프
plot(1:4, prob_sat * 100,
     type = "b", pch = 19,
     ylim = c(0, 100),
     xlim = c(0.6, 4.4),
     xaxt = "n",
     xlab = "업무만족도",
     ylab = "이직준비 예측확률(%)")

axis(1, at = 1:4,
     labels = c("불만족", "보통",
                "만족", "매우 만족"))

text(1:4, prob_sat * 100,
     labels = sprintf("%.2f", prob_sat * 100),
     pos = 3, cex = 0.9)

