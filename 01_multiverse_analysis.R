# 교육심리 연구의 신뢰성 향상을 위한 멀티버스 분석
# 01_multiverse_analysis.R : 자료 정리, 점수화, 192개 설정 추정, 본문 수치
#
# KELS 2013 원자료 네 파일을 이 파일 옆의 "02 연구데이터" 폴더에 넣고
# RStudio에서 처음부터 끝까지 실행한다.

library(haven)
library(dplyr)
library(tidyr)
library(sandwich)
library(lme4)
library(lavaan)

# 작업 폴더를 이 파일이 있는 폴더로 맞춘다
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

data_dir <- "02 연구데이터"
out_dir  <- "output"
dir.create(out_dir, showWarnings = FALSE)


# 1. 자료 불러오기 --------------------------------------------------------

files  <- c("1. L2Y2S_학생.sav", "2. L2Y3LT_학습자특성.SAV",
            "2. L2Y5LT_학습자특성.sav", "2. L2Y7LT_학습자특성.sav")
waves  <- c(2, 3, 5, 7)
grades <- c(6, 7, 9, 11)       # 초6, 중1, 중3, 고2
eff_q  <- c(5, 4, 4, 4)        # 자기효능감 문항 번호: 2차는 문5, 3·5·7차는 문4

subjects <- c(국어 = "kor", 수학 = "mat", 영어 = "eng")
mot_cols <- c("kor_imm", "kor_imp", "kor_fun",     # imm 몰입, imp 중요성, fun 재미
              "mat_imm", "mat_imp", "mat_fun",
              "eng_imm", "eng_imp", "eng_fun")

# 1~4 밖의 값(무응답 코드 -1 ~ -5 등)은 결측으로 바꾼다
to_na <- function(x) {
  x <- as.numeric(x)
  x[x < 1 | x > 4] <- NA
  x
}

items <- NULL
for (i in 1:4) {
  w   <- waves[i]
  raw <- read_sav(file.path(data_dir, files[i]))
  d   <- data.frame(SID = as.numeric(raw$L2SID), grade = grades[i])

  # 내재적 동기(문1): 1~3 국어, 4~6 수학, 7~9 영어. 교과 안에서 몰입, 중요성, 재미 순.
  # 2차(초6)의 재미 문항만 "...재미있으므로, ...를 포기하지 않겠다"로 문구가 다르다.
  mot <- sprintf("L2Y%dLT01%02d", w, 1:9)
  d[mot_cols] <- lapply(raw[mot], to_na)

  # 자기효능감: 교과별 4문항. 7차만 교과 순서가 다르다.
  eff <- sprintf("L2Y%dLT%02d%02d", w, eff_q[i], 1:12)
  e   <- sapply(raw[eff], to_na)
  if (w == 7) {
    kor <- 1:4; mat <- 5:8; eng <- 9:12
  } else {
    mat <- 1:4; eng <- 5:8; kor <- 9:12
  }
  d$eff_kor <- rowMeans(e[, kor])
  d$eff_mat <- rowMeans(e[, mat])
  d$eff_eng <- rowMeans(e[, eng])

  items <- rbind(items, d)
}
items$eff_avg <- rowMeans(items[c("eff_kor", "eff_mat", "eff_eng")])
table(items$grade)


# 2. 점수 만들기 ----------------------------------------------------------
# 교과(국어, 수학, 영어, 세 교과 평균)마다 네 가지 점수를 만든다.
#   3문항 평균 / 중요성 제외(몰입, 재미 평균) / 요인점수(강한동일성) / 요인점수(부분동일성)
# 점수는 그 시점에 해당 교과 세 문항에 모두 응답한 경우에만 준다.

## 2-1. 종단 확인적 요인분석과 요인점수

wide <- items |>
  select(SID, grade, all_of(mot_cols)) |>
  pivot_wider(id_cols = SID, names_from = grade, values_from = all_of(mot_cols))

# 네 시점을 한 모형에 넣은 CFA 문법
#   level    : "configural"(형태), "metric"(적재치), "scalar"(절편까지 동일)
#   free_int : scalar 모형에서 절편 제약을 풀 문항
cfa_model <- function(sc, level, free_int = NULL) {
  it <- paste(sc, c("imm", "imp", "fun"), sep = "_")
  m  <- c()
  for (g in grades) {
    lam <- if (level == "configural") c("1*", "", "") else c("1*", "l2*", "l3*")
    m <- c(m, sprintf("F%d =~ %s%s_%d + %s%s_%d + %s%s_%d",
                      g, lam[1], it[1], g, lam[2], it[2], g, lam[3], it[3], g))
  }
  if (level == "scalar") {
    for (g in grades) {
      for (k in 1:3) {
        lab <- if (it[k] %in% free_int) "" else paste0("i", k, "*")
        m <- c(m, sprintf("%s_%d ~ %s1", it[k], g, lab))
      }
    }
    m <- c(m, "F6 ~ 0*1", "F7 ~ 1", "F9 ~ 1", "F11 ~ 1")
  }
  # 같은 문항의 시점 간 잔차 공분산
  for (k in 1:3) {
    pr <- combn(paste(it[k], grades, sep = "_"), 2)
    m  <- c(m, paste(pr[1, ], "~~", pr[2, ]))
  }
  paste(m, collapse = "\n")
}

run_cfa <- function(model) {
  cfa(model, data = wide, estimator = "MLR", missing = "fiml", meanstructure = TRUE)
}

get_fit <- function(fit, subject, model) {
  f <- fitMeasures(fit, c("chisq.scaled", "df.scaled", "cfi.robust", "rmsea.robust", "srmr"))
  data.frame(subject = subject, model = model,
             chisq_scaled = round(f[[1]], 3), df = f[[2]], cfi_robust = round(f[[3]], 3),
             rmsea_robust = round(f[[4]], 3), srmr = round(f[[5]], 3))
}

cfa_fit     <- NULL    # 모형 적합도
cfa_partial <- NULL    # 문항별 절편 제약 해제 검정
fs_long     <- NULL    # 요인점수

for (s in names(subjects)) {
  sc <- subjects[s]
  it <- paste(sc, c("imm", "imp", "fun"), sep = "_")

  m1 <- run_cfa(cfa_model(sc, "configural"))
  m2 <- run_cfa(cfa_model(sc, "metric"))
  m3 <- run_cfa(cfa_model(sc, "scalar"))

  # 문항마다 절편 제약을 하나씩 풀어 보고, 카이제곱 차이가 가장 큰 문항을 푼다
  test <- data.frame(subject = s, item = it, chisq_diff = NA, df_diff = NA, p = NA)
  for (k in 1:3) {
    lrt <- lavTestLRT(run_cfa(cfa_model(sc, "scalar", free_int = it[k])), m3)
    test$chisq_diff[k] <- lrt[2, "Chisq diff"]
    test$df_diff[k]    <- lrt[2, "Df diff"]
    test$p[k]          <- lrt[2, "Pr(>Chisq)"]
  }
  test  <- test[order(-test$chisq_diff), ]
  freed <- test$item[1]
  m4    <- run_cfa(cfa_model(sc, "scalar", free_int = freed))

  cfa_partial <- rbind(cfa_partial, test)
  cfa_fit <- rbind(cfa_fit,
                   get_fit(m1, s, "형태동일성"),
                   get_fit(m2, s, "적재치동일성"),
                   get_fit(m3, s, "강한동일성"),
                   get_fit(m4, s, paste0("부분동일성(", freed, " 절편)")))

  # 요인점수(회귀 방식)
  sid <- wide$SID[lavInspect(m3, "case.idx")]
  fs3 <- lavPredict(m3, method = "regression")
  fs4 <- lavPredict(m4, method = "regression")
  for (g in grades) {
    fs_long <- rbind(fs_long,
      data.frame(SID = sid, grade = g, subject = s, measure = "요인점수(강한동일성)",
                 y = fs3[, paste0("F", g)]),
      data.frame(SID = sid, grade = g, subject = s, measure = "요인점수(부분동일성)",
                 y = fs4[, paste0("F", g)]))
  }
}
write.csv(cfa_fit,     file.path(out_dir, "cfa_fit.csv"),          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cfa_partial, file.path(out_dir, "cfa_partial_test.csv"), row.names = FALSE, fileEncoding = "UTF-8")

## 2-2. 평균 점수

complete <- data.frame(SID = items$SID, grade = items$grade,
                       국어 = complete.cases(items[c("kor_imm", "kor_imp", "kor_fun")]),
                       수학 = complete.cases(items[c("mat_imm", "mat_imp", "mat_fun")]),
                       영어 = complete.cases(items[c("eng_imm", "eng_imp", "eng_fun")]))
complete$평균 <- complete$국어 & complete$수학 & complete$영어
complete <- pivot_longer(complete, c(국어, 수학, 영어, 평균),
                         names_to = "subject", values_to = "complete")

mean_scores <- NULL
for (s in names(subjects)) {
  sc <- subjects[s]
  mean_scores <- rbind(mean_scores,
    data.frame(SID = items$SID, grade = items$grade, subject = s, measure = "3문항 평균",
               y = rowMeans(items[paste(sc, c("imm", "imp", "fun"), sep = "_")])),
    data.frame(SID = items$SID, grade = items$grade, subject = s, measure = "중요성 제외",
               y = rowMeans(items[paste(sc, c("imm", "fun"), sep = "_")])))
}
no_imp <- mot_cols[!grepl("_imp$", mot_cols)]
mean_scores <- rbind(mean_scores,
  data.frame(SID = items$SID, grade = items$grade, subject = "평균", measure = "3문항 평균",
             y = rowMeans(items[mot_cols])),
  data.frame(SID = items$SID, grade = items$grade, subject = "평균", measure = "중요성 제외",
             y = rowMeans(items[no_imp])))

## 2-3. 세 교과 평균의 요인점수: 교과별 요인점수를 초6 기준으로 표준화한 뒤 평균

fs_avg <- fs_long |>
  inner_join(filter(complete, subject != "평균"), by = c("SID", "grade", "subject")) |>
  filter(complete) |>
  group_by(subject, measure) |>
  mutate(y = (y - mean(y[grade == 6])) / sd(y[grade == 6])) |>
  group_by(SID, grade, measure) |>
  summarise(n_sub = n(), y = mean(y), .groups = "drop") |>
  filter(n_sub == 3) |>
  mutate(subject = "평균") |>
  select(SID, grade, subject, measure, y)

## 2-4. 분석용 자료(long): 학생 x 시점 x 교과 x 점수화

eff_long <- items |>
  transmute(SID, grade, 국어 = eff_kor, 수학 = eff_mat, 영어 = eff_eng, 평균 = eff_avg) |>
  pivot_longer(c(국어, 수학, 영어, 평균), names_to = "subject", values_to = "eff")

long <- bind_rows(mean_scores, fs_long, fs_avg) |>
  left_join(complete, by = c("SID", "grade", "subject")) |>
  filter(complete %in% TRUE, !is.na(y)) |>
  select(-complete) |>
  left_join(eff_long, by = c("SID", "grade", "subject")) |>
  group_by(subject, measure) |>
  mutate(is_out = abs((y - mean(y)) / sd(y)) > 3) |>      # 점수 유형별 전체 분포에서 ±3SD
  ungroup()


# 3. 설정 하나를 추정하는 함수 ------------------------------------------------
# 기울기 단위는 학년당 표준편차 변화(SD/년).
# 구간 모형은 중3(9학년)을 매듭으로 전반(초6~중3, 3년)과 후반(중3~고2, 2년)의
# 기울기를 따로 추정하고, 구간 길이로 가중 평균한 값을 요약 기울기로 쓴다.
#   전반 기울기 = b_t, 후반 기울기 = b_t + b_tb
#   (3 * 전반 + 2 * 후반) / 5 = b_t + 0.4 * b_tb
# tp, cov, tunit과 scaling = "시점별"은 그림 3(질문을 바꾸는 선택)에서만 쓴다.

w_late <- 2 / 5

run_spec <- function(subject, measure, sample, outlier, scaling, shape, model,
                     tp = "전체", cov = FALSE, tunit = "학년") {
  use_grades <- if (tp == "중등") c(7, 9, 11) else grades
  d <- long[long$subject == subject & long$measure == measure & long$grade %in% use_grades, ]

  if (outlier == "±3SD 제거") d <- d[!d$is_out, ]
  n_wave <- table(d$SID)
  if (sample == "2시점 이상") d <- d[d$SID %in% names(n_wave)[n_wave >= 2], ]
  if (sample == "완전 응답")  d <- d[d$SID %in% names(n_wave)[n_wave == length(use_grades)], ]
  if (cov) d <- d[!is.na(d$eff), ]

  std <- function(v) {
    if (scaling == "기준 시점 SD") {
      b <- v[d$grade == min(d$grade)]
      (v - mean(b)) / sd(b)
    } else if (scaling == "통합 SD") {
      (v - mean(v)) / sd(v)
    } else {
      ave(v, d$grade, FUN = function(x) (x - mean(x)) / sd(x))    # 시점별 표준화
    }
  }
  d$z <- std(d$y)

  time <- if (tunit == "차수") match(d$grade, grades) else d$grade
  d$t  <- time - mean(time)

  f <- "z ~ t"
  if (shape == "구간") {
    d$tb <- pmax(d$grade - 9, 0)
    f <- "z ~ t + tb"
  }
  if (cov) {
    d$ez <- std(d$eff)
    f <- paste(f, "+ ez")
  }

  if (model == "다층성장") {
    fit <- lmer(as.formula(paste(f, "+ (t | SID)")), data = d, REML = FALSE,
                control = lmerControl(calc.derivs = FALSE))
    b <- fixef(fit)
    V <- as.matrix(vcov(fit))
  } else {
    fit <- lm(as.formula(f), data = d)
    b <- coef(fit)
    V <- vcovCL(fit, cluster = d$SID)       # 개인 군집 강건 표준오차
  }

  w <- setNames(rep(0, length(b)), names(b))
  w["t"] <- 1
  if (shape == "구간") w["tb"] <- w_late
  slope <- sum(w * b)
  se    <- sqrt(drop(t(w) %*% V %*% w))

  data.frame(slope = slope, se = se, sig_decline = slope + 1.96 * se < 0,
             n_students = length(unique(d$SID)))
}


# 4. 멀티버스 실행 ----------------------------------------------------------
# 교과 4 x (점수화 4 x 표본 3 x 이상치 2 x 표준화 2 x 형태 2 x 모형 2 = 192) = 768회
# 다층성장모형 때문에 시간이 걸린다.

grid <- expand.grid(
  subject = c("평균", "국어", "수학", "영어"),
  measure = c("3문항 평균", "중요성 제외", "요인점수(강한동일성)", "요인점수(부분동일성)"),
  sample  = c("전체", "2시점 이상", "완전 응답"),
  outlier = c("미제거", "±3SD 제거"),
  scaling = c("기준 시점 SD", "통합 SD"),
  shape   = c("선형", "구간"),
  model   = c("통합 회귀", "다층성장"),
  stringsAsFactors = FALSE)

results <- NULL
for (i in 1:nrow(grid)) {
  g <- grid[i, ]
  r <- run_spec(g$subject, g$measure, g$sample, g$outlier, g$scaling, g$shape, g$model)
  results <- rbind(results, cbind(g, r))
  if (i %% 50 == 0) cat(i, "/", nrow(grid), "\n")
}
write.csv(results, file.path(out_dir, "multiverse_results.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")


# 5. 기준 설정에서 선택을 하나씩 바꾼 결과(그림 3) ------------------------------
# 기준: 세 교과 평균, 3문항 평균, 2시점 이상, 이상치 미제거, 기준 시점 SD, 선형, 통합 회귀

base <- list(subject = "평균", measure = "3문항 평균", sample = "2시점 이상",
             outlier = "미제거", scaling = "기준 시점 SD", shape = "선형", model = "통합 회귀")

one <- function(label, group, ...) {
  cbind(label = label, group = group, do.call(run_spec, modifyList(base, list(...))))
}

one_switch <- rbind(
  one("기준: 세 교과 평균",          "기준"),
  one("교과를 수학으로",             "질문을 바꾸는 선택", subject = "수학"),
  one("교과를 영어로",               "질문을 바꾸는 선택", subject = "영어"),
  one("교과를 국어로",               "질문을 바꾸는 선택", subject = "국어"),
  one("시점 선택을 중등 3개 차수로", "질문을 바꾸는 선택", tp = "중등"),
  one("시점별 표준화",               "질문을 바꾸는 선택", scaling = "시점별"),
  one("시간 단위를 조사 차수로",     "질문을 바꾸는 선택", tunit = "차수"),
  one("자기효능감 통제",             "질문을 바꾸는 선택", cov = TRUE),
  one("점수화만 변경(중요성 제외)",  "[비교] 같은 질문 안의 선택", measure = "중요성 제외"),
  one("형태만 변경(구간)",           "[비교] 같은 질문 안의 선택", shape = "구간"))
write.csv(one_switch, file.path(out_dir, "one_switch_results.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

save(results, one_switch, long, file = file.path(out_dir, "analysis_objects.RData"))


# 6. 본문 수치 -------------------------------------------------------------

sink(file.path(out_dir, "manuscript_numbers.txt"))

cat("== 응답자 수(동기 문항에 하나라도 응답) ==\n")
any_resp <- rowSums(!is.na(items[mot_cols])) > 0
print(table(items$grade[any_resp]))
cat("네 시점 모두 응답:", sum(table(items$SID[any_resp]) == 4), "\n")

cat("\n== 표본 정의별 학생 수(이상치 미제거) ==\n")
print(results |> filter(outlier == "미제거") |> group_by(subject, sample) |>
        summarise(최소 = min(n_students), 최대 = max(n_students), .groups = "drop"))

cat("\n== 이상치(±3SD) 사례 수 ==\n")
print(long |> group_by(subject, measure) |> summarise(이상치 = sum(is_out), .groups = "drop"))

cat("\n== 교과별 192개 설정 요약 ==\n")
print(results |> group_by(subject) |>
        summarise(중앙값 = median(slope), Q1 = quantile(slope, .25), Q3 = quantile(slope, .75),
                  최소 = min(slope), 최대 = max(slope),
                  배수 = min(slope) / max(slope),
                  유의 = sum(sig_decline), 비유의 = sum(!sig_decline)) |>
        mutate(across(중앙값:최대, \(x) round(x, 3)), 배수 = round(배수, 1)))

cat("\n== 점수화별 요약(질문 1: 평균, 질문 2: 국어) ==\n")
print(results |> filter(subject %in% c("평균", "국어")) |> group_by(subject, measure) |>
        summarise(중앙값 = round(median(slope), 3),
                  CI상한_최대 = round(max(slope + 1.96 * se), 4),
                  비유의 = sum(!sig_decline), .groups = "drop"))

cat("\n== 질문 1: 선택 하나만 바꿀 때 기울기 차이(나머지가 같은 설정끼리) ==\n")
q1 <- filter(results, subject == "평균")
choices <- c("measure", "sample", "outlier", "scaling", "shape", "model")
for (v in choices) {
  dd <- q1 |> group_by(across(all_of(setdiff(choices, v)))) |>
    summarise(diff = max(slope) - min(slope), .groups = "drop")
  cat(sprintf("  %-8s 평균 %.4f, 최대 %.4f\n", v, mean(dd$diff), max(dd$diff)))
}

cat("\n== 질문 1: 분산분해(각 선택이 설명하는 기울기 변동, %) ==\n")
a <- anova(lm(slope ~ measure + sample + outlier + scaling + shape + model, data = q1))
print(setNames(round(100 * a[["Sum Sq"]] / sum(a[["Sum Sq"]]), 1), rownames(a)))

cat("\n== 국어 문항별 초6 대비 고2 평균 변화(초6 SD 단위) ==\n")
for (v in c("kor_imm", "kor_imp", "kor_fun")) {
  b <- items[[v]][items$grade == 6]
  z <- (items[[v]] - mean(b, na.rm = TRUE)) / sd(b, na.rm = TRUE)
  cat(sprintf("  %s: %+.3f\n", v, mean(z[items$grade == 11], na.rm = TRUE)))
}

cat("\n== 시점별 평균(3문항 평균, 완전 응답 사례, 초6 = 0, 초6 SD 단위) ==\n")
for (s in c("평균", "국어")) {
  d <- long[long$subject == s & long$measure == "3문항 평균", ]
  n <- table(d$SID)
  d <- d[d$SID %in% names(n)[n == 4], ]
  m <- tapply(d$y, d$grade, mean)
  cat(" ", s, ":", sprintf("%+.2f", (m - m[1]) / sd(d$y[d$grade == 6])), "\n")
}

cat("\n== 측정동일성 모형 적합도 ==\n")
print(cfa_fit)
cat("\n== 문항별 절편 제약 해제 검정 ==\n")
print(cfa_partial)

cat("\n== 그림 3: 기준 설정에서 하나씩 바꾼 결과 ==\n")
print(one_switch |> mutate(slope = round(slope, 3), se = round(se, 3)))

sink()

writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
