library(readr)
library(tidyverse)
library(magrittr)

ICE_COLD_ERIC <- read_csv("ICE COLD ERIC.csv")

data <- ICE_COLD_ERIC %>% 
  select(c("id", "visit", "countryB", "female", "ageT0",
           "bmi", "smopackyrs", "hadstotalN", "mrc04N",
           "lqscore", "crqdysmnP", "crqfatmnP", "crqemomnP", "crqmasmnP", "spifev1per"))

data <- data %>%
  mutate(crqsum = crqdysmnP + crqfatmnP + crqemomnP + crqmasmnP) %>%
  select(-c("crqdysmnP", "crqfatmnP", "crqemomnP", "crqmasmnP"))

df_clean <- data %>%
  # 只保留 visit 在 0–3 的列
  filter(visit %in% 0:3) %>%
  # 以 id 分組，保留出現四個不同 visit 的組
  group_by(id) %>%
  filter(n_distinct(visit) == 4) %>%
  ungroup() %>%
  #（可選）依 id, visit 排序
  arrange(id, visit)

df0 <- df_clean %>%
  filter(visit == 0) %>%
  select(-visit)

pivot_vars <- c("hadstotalN", "mrc04N", "lqscore", "crqsum")

df_pivot <- df_clean %>%
  select(id, visit, all_of(pivot_vars)) %>%
  pivot_wider(
    id_cols    = id,
    names_from = visit,
    values_from = all_of(pivot_vars),
    names_glue = "{ifelse(visit == 0, .value, paste0(.value, visit))}"
  ) %>%
  select(c("id", all_of(pivot_vars), "hadstotalN1", "mrc04N1",
           "lqscore2", "crqsum3"))

df_wide <- df0 %>%
  select(-all_of(pivot_vars)) %>%   # baseline 中移除已被 pivot 的欄位
  left_join(df_pivot, by = "id") %>%
  arrange(id)

df_final <- df_wide[complete.cases(df_wide),]

df_final <- df_final %>%
  mutate(
    spifev1per = if_else(spifev1per > 50, 0L, 1L),
    hadstotalN1  = if_else(hadstotalN1 >= 16,  1L, 0L),
    mrc04N1    = if_else(mrc04N1 > 1,    1L, 0L)
  )

# library(summarytools)
# dfSummary(df_final %>% select(c("countryB", "female", "ageT0", "bmi", "smopackyrs")) %>% mutate(countryB = ifelse(countryB == 1, "Netherlands", "Switzerland"),
                                                                                                female = ifelse(female == 1, "yes", "no")) %>% data.frame()) %>% view

gnieR <- function(a, dt) {
  md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
              spifev1per + hadstotalN1 + mrc04N1 + lqscore2 +
              spifev1per:lqscore2 + 
              hadstotalN1:lqscore2 + mrc04N1:lqscore2, data = dt)
  
  or1 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    or1[,m+1] <- predict(md1, {dt %>% mutate(spifev1per = 1, lqscore2 = m)})
  }
  
  md2 <- MASS::polr(factor(lqscore2, levels = as.character(0:7)) ~ countryB + female + ageT0 + bmi + smopackyrs +
                      spifev1per, data = dt)
  
  mr2 <- predict(md2, {dt %>% mutate(spifev1per = 1)}, type = "probs") - 
    predict(md2, {dt %>% mutate(spifev1per = 0)}, type = "probs")
  
  or3 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    md3 <- lm(or1[,m+1] ~ countryB + female + ageT0 + bmi + smopackyrs +
                spifev1per, data = dt)
    or3[,m+1] <- predict(md3, {dt %>% mutate(spifev1per = 1)})
  }
  
  mean(apply(or3 * mr2, 1, sum))
}

gnieR(1, df_final)


gnieL <- function(a, l, dt) {
  md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
              spifev1per + hadstotalN1 + mrc04N1 + lqscore2 +
              spifev1per:lqscore2 + 
              hadstotalN1:lqscore2 + mrc04N1:lqscore2, data = dt)
  
  or1 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    or1[,m+1] <- predict(md1, {dt %>% mutate(spifev1per = 1,
                                             hadstotalN1 = l[1],
                                             mrc04N1 = l[2],
                                             lqscore2 = m)})
  }
  
  md2 <- MASS::polr(factor(lqscore2, levels = as.character(0:7)) ~ countryB + female + ageT0 + bmi + smopackyrs +
                      spifev1per, data = dt)
  
  mr2 <- predict(md2, {dt %>% mutate(spifev1per = 1)}, type = "probs") - 
    predict(md2, {dt %>% mutate(spifev1per = 0)}, type = "probs")
  
  mean(apply(or1 * mr2, 1, sum))
}

gnieL(1, c(1,1), df_final)

gndeR0 <- function(dt) {
  md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
              spifev1per + hadstotalN1 + mrc04N1 + lqscore2 +
              spifev1per:lqscore2 + 
              hadstotalN1:lqscore2 + mrc04N1:lqscore2, data = dt)
  
  or1 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    or1[,m+1] <- predict(md1, {dt %>% mutate(spifev1per = 1, lqscore2 = m)}) - predict(md1, {dt %>% mutate(spifev1per = 0, lqscore2 = m)})
  }
  
  md2 <- MASS::polr(factor(lqscore2, levels = as.character(0:7)) ~ countryB + female + ageT0 + bmi + smopackyrs +
                      spifev1per, data = dt)
  
  mr2 <- predict(md2, {dt %>% mutate(spifev1per = 0)}, type = "probs")
  
  or3 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    md3 <- lm(or1[,m+1] ~ countryB + female + ageT0 + bmi + smopackyrs +
                spifev1per, data = dt)
    or3[,m+1] <- predict(md3, {dt %>% mutate(spifev1per = 0)})
  }
  
  mean(apply(or3 * mr2, 1, sum))
}

gndeR0(df_final)

gndeL <- function(l, dt) {
  md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
              spifev1per + hadstotalN1 + mrc04N1 + lqscore2 +
              spifev1per:lqscore2 + 
              hadstotalN1:lqscore2 + mrc04N1:lqscore2, data = dt)
  
  or1 <- matrix(nrow = nrow(dt), ncol = 8)
  
  for(m in 0:7) {
    or1[,m+1] <- predict(md1, {dt %>% mutate(spifev1per = 1, lqscore2 = m)}) - predict(md1, {dt %>% mutate(spifev1per = 0, lqscore2 = m)})
  }
  
  md2 <- MASS::polr(factor(lqscore2, levels = as.character(0:7)) ~ countryB + female + ageT0 + bmi + smopackyrs +
                      spifev1per + hadstotalN1 + mrc04N1, data = dt)
  
  mr2 <- predict(md2, {dt %>% mutate(spifev1per = 0,
                                     hadstotalN1 = l[1],
                                     mrc04N1 = l[2])}, type = "probs")
  mean(apply(or1 * mr2, 1, sum))
}

gndeL(c(1,1), df_final)

te <- function(dt) {
  md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
              spifev1per, data = dt)
  mean(predict(md1, {dt %>% mutate(spifev1per = 1)}) - predict(md1, {dt %>% mutate(spifev1per = 0)}))
}

te(df_final)
gnieR(1, df_final) + gndeR0(df_final)
gnieL(1, c(1,1), df_final) + gndeL(c(1,1), df_final)


## 找最佳l'
# 1. 產生候選空間
l_primes <- expand.grid(l1 = 0:1, l2 = 0:1)  # 四種 (l1', l2')
m_primes <- 0:7                              # 八種 m'

md1 <- lm(crqsum3 ~ countryB + female + ageT0 + bmi + smopackyrs +
            spifev1per + hadstotalN1 + mrc04N1 + lqscore2 +
            spifev1per:lqscore2 + spifev1per:hadstotalN1 + spifev1per:mrc04N1 +
            hadstotalN1:lqscore2 + mrc04N1:lqscore2, data = df_final)

E_fun <- function(l,m) {
  mean(predict(md1, df_final %>% mutate(spifev1per = 1,
                                        hadstotalN1 = l[1],
                                        mrc04N1 = l[2],
                                        lqscore2 = m)))
}

# 2. 計算給定 (lp, mp) 的 S(lp, mp)
criterion <- function(lp, mp, E_fun) {
  # 對每個 l, m 計算內部那一小項，然後 sum
  total <- 0
  for(i in seq_len(nrow(l_primes))) {
    l_vec <- as.numeric(l_primes[i, ])
    for(m in 0:7) {
      total <- total +
        ( E_fun(l_vec,   m)
             - E_fun(as.numeric(lp), m)
             - E_fun(l_vec, mp)
             + E_fun(as.numeric(lp), mp)
        )^2
    }
  }
  total
}

# 3. 搜索所有候選並記錄分數
results <- expand.grid(lp_idx = 1:nrow(l_primes), mp = m_primes)
results$score <- apply(results, 1, function(row) {
  lp <- l_primes[row["lp_idx"], ]
  mp <- as.integer(row["mp"])
  criterion(lp, mp, E_fun = E_fun)
})

# 4. 找出最小值所在
best_row <- results[ which.min(results$score), ]
best_lp <- l_primes[ best_row$lp_idx, ]
best_mp <- best_row$mp

cat("最優解 l' = (", best_lp$l1, ",", best_lp$l2,
    "),  m' =", best_mp, "\n" )

## bootstrap
# 載入或安裝必要套件
if (!require(pbapply)) install.packages("pbapply")
library(pbapply)

# bootstrap 次數
B <- 1000
n <- nrow(df_final)

# 事先在原始資料上算一次 point estimate
theta0 <- c(
  te    = te(df_final),
  gnier  = gnieR(1, df_final),
  gnder0  = gndeR0(df_final),
  rer    = te(df_final) - gnieR(1, df_final) - gndeR0(df_final),
  aer    = te(df_final) - gnieR(1, df_final),
  gniel = gnieL(1, c(0,0), df_final),
  gndel = gndeL(c(0,0), df_final),
  rel    = te(df_final) - gnieL(1, c(0,0), df_final) - gndeL(c(0,0), df_final),
  ael    = te(df_final) - gnieL(1, c(0,0), df_final)
)

# 用 pbreplicate 搭配進度條進行 bootstrap
set.seed(123)  # 為了可重現
boot_mat <- pbreplicate(B, {
  # 隨機抽樣
  idx <- sample(n, n, replace = TRUE)
  d   <- df_final[idx, ]
  
  a <- te(d)
  b <- gnieR(1, d)
  c <- gndeR0(d)
  bb <- gnieL(1, c(0,0), d)
  cc <- gndeL(c(0,0), d)
  
  # 回傳三個估計值
  c(
    te    = a,
    gnier  = b,
    gnder0  = c,
    rer    = a - b - c,
    aer    = a - b,
    gniel = bb,
    gndel = cc,
    rel    = a - bb - cc,
    ael    = a - bb
  )
}, simplify = "matrix")

# boot_mat 的每一列是重複抽樣得到的 B 個估計值向量

# 計算標準誤
se <- apply(boot_mat, 1, sd)

# 計算95%信賴區間 (百分位法)
ci <- t(apply(boot_mat, 1, quantile, probs = c(0.025, 0.975)))
colnames(ci) <- c("ci_lower", "ci_upper")

# 組成結果表
results <- data.frame(
  estimate   = theta0,
  std.error  = se,
  ci_lower   = ci[ , "ci_lower"],
  ci_upper   = ci[ , "ci_upper"]
)

print(results)




