# 교육심리 연구의 신뢰성 향상을 위한 멀티버스 분석
# 03_missing_data_check.R : 결측 처리 방법을 바꾸어 본 확인 분석
#
# 01_multiverse_analysis.R을 먼저 실행한 뒤 실행한다.
# 3문항 평균, 전체 응답자, 선형 설정에서 FIML 잠재성장모형과 다중대체로
# 기울기를 다시 구해 통합 회귀, 다층성장모형의 결과와 비교한다.

library(dplyr)
library(tidyr)
library(sandwich)
library(lme4)
library(lavaan)
library(mice)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
load("output/analysis_objects.RData")     # results, one_switch, long
set.seed(20261119)

# 초6 평균과 표준편차로 표준화
z6 <- function(y, grade) {
  b <- y[grade == 6]
  (y - mean(b, na.rm = TRUE)) / sd(b, na.rm = TRUE)
}

# 통합 회귀(개인 군집 강건 표준오차)의 기울기와 표준오차
pooled <- function(d) {
  fit <- lm(z ~ t, data = d)
  c(est = unname(coef(fit)["t"]), se = sqrt(vcovCL(fit, cluster = d$SID)["t", "t"]))
}

sink("output/missing_data_check.txt", split = TRUE)

for (s in c("평균", "국어")) {
  cat("\n==", s, "(3문항 평균, 전체 응답자, 선형) ==\n")
  d <- long[long$subject == s & long$measure == "3문항 평균", c("SID", "grade", "y")]
  d$z <- z6(d$y, d$grade)
  d$t <- d$grade - mean(d$grade)

  r <- pooled(d)
  cat(sprintf("통합 회귀(관측된 응답)  : %.4f (SE %.4f)\n", r["est"], r["se"]))

  fit <- lmer(z ~ t + (t | SID), data = d, REML = FALSE,
              control = lmerControl(calc.derivs = FALSE))
  cat(sprintf("다층성장모형(최대우도)  : %.4f (SE %.4f)\n",
              fixef(fit)["t"], sqrt(vcov(fit)["t", "t"])))

  # FIML 잠재성장모형: 시간 부호는 초6 = 0, 중1 = 1, 중3 = 3, 고2 = 5
  w <- pivot_wider(d[c("SID", "grade", "z")], names_from = grade, values_from = z,
                   names_prefix = "y")
  lgm <- "i =~ 1*y6 + 1*y7 + 1*y9 + 1*y11
          s =~ 0*y6 + 1*y7 + 3*y9 + 5*y11"
  fit <- growth(lgm, data = w, missing = "fiml", estimator = "MLR")
  pe  <- parameterEstimates(fit)
  pe  <- pe[pe$lhs == "s" & pe$op == "~1", ]
  cat(sprintf("FIML 잠재성장모형       : %.4f (SE %.4f)\n", pe$est, pe$se))

  # 다중대체(20회): 네 시점 점수를 넓은 형식으로 놓고 대체한 뒤 통합 회귀
  ww  <- pivot_wider(d[c("SID", "grade", "y")], names_from = grade, values_from = y,
                     names_prefix = "y_")
  imp <- mice(ww[-1], m = 20, method = "norm", maxit = 10, printFlag = FALSE)
  est <- sapply(1:20, function(k) {
    cw <- cbind(SID = ww$SID, mice::complete(imp, k)) |>
      pivot_longer(-SID, names_to = "grade", names_prefix = "y_", values_to = "y") |>
      mutate(grade = as.numeric(grade))
    cw$z <- z6(cw$y, cw$grade)
    cw$t <- cw$grade - mean(cw$grade)
    pooled(cw)
  })
  q  <- mean(est["est", ])
  se <- sqrt(mean(est["se", ]^2) + (1 + 1 / 20) * var(est["est", ]))     # Rubin의 규칙
  cat(sprintf("다중대체(20회)          : %.4f (SE %.4f), 95%% CI [%.4f, %.4f]\n",
              q, se, q - 1.96 * se, q + 1.96 * se))
}

sink()
