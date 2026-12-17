library(fBasics)
library(readxl)
library(tidyverse)
library(modelsummary)
library(dplyr)
library(fixest)          
library(MASS)            
library(marginaleffects) 
library(pandoc)
select <- dplyr::select 

out_dir <- "/Users/arjunmishra/Documents/School @ American/Fall 26/govt310/Paper/figures"

#read in 2016,2020,2024 merged ANES data
df <- read_csv("mergedpanel.csv")

#clean and standardize data across 2016,2020,2024 panels...

#-----------------------------
#1) ECONOMIC PRESSURE VARIABLES
#------------------------------
## --- Better/worse off financially THAN 1 year ago (1 much better ... 5 much worse) -- keep
df$retro_fin16 <- ifelse(df$V161110 >= 1, df$V161110, NA)
df$retro_fin20 <- ifelse(df$V201502 >= 1, df$V201502, NA)
df$retro_fin24 <- ifelse(df$V241451 >= 1, df$V241451, NA)

## --- Better/worse off financially WILL YOU BE next year (1 much better ... 5 much worse) -- keep
df$prosp_fin16 <- ifelse(df$V161111 >= 1, df$V161111, NA)
df$prosp_fin20 <- ifelse(df$V201503 >= 1, df$V201503, NA)
df$prosp_fin24 <- ifelse(df$V241452 >= 1, df$V241452, NA)

## --- Worry about CURRENT financial situation (1 extremely ... 5 not at all) -- reverse
## (2016 asked POST-election; 2020/2024 PRE-election)
df$financials16 <- ifelse(df$V162165 >= 1, 6 - df$V162165, NA)
df$financials20 <- ifelse(df$V201594 >= 1, 6 - df$V201594, NA)
df$financials24 <- ifelse(df$V241539 >= 1, 6 - df$V241539, NA)

## --- Able to make housing payments (1 extremely likely ... 5 not likely at all) -- keep
df$housing16 <- ifelse(df$V162166 >= 1, df$V162166, NA)
df$housing20 <- ifelse(df$V201595 >= 1, df$V201595, NA)
df$housing24 <- ifelse(df$V241540 >= 1, df$V241540, NA)

## --- Worry about losing job (1 not at all ... 5 extremely) -- keep (workers only)
df$job_worry16 <- ifelse(df$V161297 >= 1, df$V161297, NA)
df$job_worry20 <- ifelse(df$V201540 >= 1, df$V201540, NA)
df$job_worry24 <- ifelse(df$V241492 >= 1, df$V241492, NA)

## --- Reduced hours or pay cut (1 yes, 2 no) -> 1 = yes, 0 = no (workers only)
df$paycut16 <- ifelse(df$V161299 >= 1, 2 - df$V161299, NA)
df$paycut20 <- ifelse(df$V201541 >= 1, 2 - df$V201541, NA)
df$paycut24 <- ifelse(df$V241493 >= 1, 2 - df$V241493, NA)

## --- Potentially add: family/close friends lost jobs (1 yes, 2 no) -> 1 = yes, 0 = no
df$net_jobloss16 <- ifelse(df$V162167 >= 1, 2 - df$V162167, NA)
df$net_jobloss20 <- ifelse(df$V201596 >= 1, 2 - df$V201596, NA)
df$net_jobloss24 <- ifelse(df$V241541 >= 1, 2 - df$V241541, NA)

## --- Out of work or laid off in last 6 months (1 yes, 2 no) -> 1 = yes, 0 = no
## (asked only of Rs working now or in past 12 months -> retirees/students/etc. missing)
df$own_jobloss16 <- ifelse(df$V161298 >= 1, 2 - df$V161298, NA)
df$own_jobloss20 <- ifelse(df$V201539 >= 1, 2 - df$V201539, NA)
df$own_jobloss24 <- ifelse(df$V241491 >= 1, 2 - df$V241491, NA)

#-----------------------------
#2) STRONGMAN VARIABLE!!!!
#------------------------------
## ===== OUTCOME: strong leader who bends the rules (higher = more agree) =====
df$strongman_16 <- ifelse(df$V162263 >= 1, 6 - df$V162263, NA)
df$strongman_20 <- ifelse(df$V202413 >= 1, 6 - df$V202413, NA)
df$strongman_24 <- ifelse(df$V242411 >= 1, 6 - df$V242411, NA)

#-------------------------------------------------------------------------
#3) CHILD REARING AUTHORITARIAN TENDENCIES - Mediator for Authoritarianism
#-------------------------------------------------------------------------

## --- Independence (1) vs RESPECT FOR ELDERS (2) OR Both (3)
df$auth_respect_16 <- ifelse(df$V162239 == 2, 1, ifelse(df$V162239 == 1, 0, ifelse(df$V162239 >= 3, 0.5, NA)))
df$auth_respect_20 <- ifelse(df$V202266 == 2, 1, ifelse(df$V202266 == 1, 0, ifelse(df$V202266 >= 3, 0.5, NA)))
df$auth_respect_24 <- ifelse(df$V242260 == 2, 1, ifelse(df$V242260 == 1, 0, ifelse(df$V242260 >= 3, 0.5, NA)))

## --- Curiosity (1) vs GOOD MANNERS (2) OR Both (3)
df$auth_manners_16 <- ifelse(df$V162240 == 2, 1, ifelse(df$V162240 == 1, 0, ifelse(df$V162240 >= 3, 0.5, NA)))
df$auth_manners_20 <- ifelse(df$V202267 == 2, 1, ifelse(df$V202267 == 1, 0, ifelse(df$V202267 >= 3, 0.5, NA)))
df$auth_manners_24 <- ifelse(df$V242261 == 2, 1, ifelse(df$V242261 == 1, 0, ifelse(df$V242261 >= 3, 0.5, NA)))

## --- OBEDIENCE (1) vs self-reliance (2)   <-- authoritarian answer is 1 here, switch
df$auth_obey_16 <- ifelse(df$V162241 == 1, 1, ifelse(df$V162241 == 2, 0, ifelse(df$V162241 >= 3, 0.5, NA)))
df$auth_obey_20 <- ifelse(df$V202268 == 1, 1, ifelse(df$V202268 == 2, 0, ifelse(df$V202268 >= 3, 0.5, NA)))
df$auth_obey_24 <- ifelse(df$V242262 == 1, 1, ifelse(df$V242262 == 2, 0, ifelse(df$V242262 >= 3, 0.5, NA)))

## --- Considerate (1) vs WELL BEHAVED (2) OR Both (3)
df$auth_behave_16 <- ifelse(df$V162242 == 2, 1, ifelse(df$V162242 == 1, 0, ifelse(df$V162242 >= 3, 0.5, NA)))
df$auth_behave_20 <- ifelse(df$V202269 == 2, 1, ifelse(df$V202269 == 1, 0, ifelse(df$V202269 >= 3, 0.5, NA)))
df$auth_behave_24 <- ifelse(df$V242263 == 2, 1, ifelse(df$V242263 == 1, 0, ifelse(df$V242263 >= 3, 0.5, NA)))

#individual score 
## --- 0-1 scale: mean of the 4 items (NA if any item missing)
df$auth_16 <- rowMeans(df[c("auth_respect_16","auth_manners_16","auth_obey_16","auth_behave_16")])
df$auth_20 <- rowMeans(df[c("auth_respect_20","auth_manners_20","auth_obey_20","auth_behave_20")])
df$auth_24 <- rowMeans(df[c("auth_respect_24","auth_manners_24","auth_obey_24","auth_behave_24")])


#-----------------------------
#4) controls, absorb bias pls
#------------------------------

## PARTY ID (1 Strong Dem ... 7 Strong Rep) -- same in all waves
df$pid7_16 <- ifelse(df$V161158x >= 1, df$V161158x, NA)
df$pid7_20 <- ifelse(df$V201231x >= 1, df$V201231x, NA)
df$pid7_24 <- ifelse(df$V241227x >= 1, df$V241227x, NA)

## Co-partisan with the sitting president (1 = shares president's party)
## 2016 Obama (D), 2020 Trump (R), 2024 Biden (D); pure independents (4) = 0
df$copart_16 <- ifelse(is.na(df$pid7_16), NA, ifelse(df$pid7_16 <= 3, 1, 0))
df$copart_20 <- ifelse(is.na(df$pid7_20), NA, ifelse(df$pid7_20 >= 5, 1, 0))
df$copart_24 <- ifelse(is.na(df$pid7_24), NA, ifelse(df$pid7_24 <= 3, 1, 0))

## INCOME -> percentile rank within wave (0 = lowest, 1 = highest)
## 2016 and 2024: 28 brackets; 2020: 22 different brackets -> raw codes not comparable
df$inc_raw_16 <- ifelse(df$V161361x >= 1, df$V161361x, NA)
df$inc_raw_20 <- ifelse(df$V201617x >= 1, df$V201617x, NA)
df$inc_raw_24 <- ifelse(df$V241566x >= 1, df$V241566x, NA)

df$inc_pct_16 <- percent_rank(df$inc_raw_16)
df$inc_pct_20 <- percent_rank(df$inc_raw_20)
df$inc_pct_24 <- percent_rank(df$inc_raw_24)

## EDUCATION (1 < HS, 2 HS, 3 some college/associate, 4 BA, 5 graduate)
## 2016 raw codes: 1-8 no diploma; 9 HS grad; 10-12 some college/associate;
## 13 BA; 14-16 master's/professional/doctorate; 90, 95 "other" -> NA
df$educ_16 <- ifelse(df$V161270 >= 1  & df$V161270 <= 8,  1,
                     ifelse(df$V161270 == 9,                      2,
                            ifelse(df$V161270 >= 10 & df$V161270 <= 12, 3,
                                   ifelse(df$V161270 == 13,                     4,
                                          ifelse(df$V161270 >= 14 & df$V161270 <= 16, 5, NA)))))
df$educ_20 <- ifelse(df$V201511x >= 1, df$V201511x, NA)
df$educ_24 <- ifelse(df$V241465x >= 1, df$V241465x, NA)

## AGE (years; top-coded at 80 to match 2020/2024)
df$age_16 <- ifelse(df$V161267 >= 18, pmin(df$V161267, 80), NA)
df$age_20 <- ifelse(df$V201507x >= 18, df$V201507x, NA)
df$age_24 <- ifelse(df$V241458x >= 18, df$V241458x, NA)

## RACE/ETHNICITY -> 4 groups: White, Black, Hispanic, Other
## 2016: 1 White, 2 Black, 3 Asian/NHPI, 4 Native Am., 5 Hispanic, 6 Other/multiple
## 2020/2024: 1 White, 2 Black, 3 Hispanic, 4 Asian/NHPI, 5 Native Am./other, 6 Multiple
df$race_16 <- ifelse(df$V161310x == 1, "White",
                     ifelse(df$V161310x == 2, "Black",
                            ifelse(df$V161310x == 5, "Hispanic",
                                   ifelse(df$V161310x %in% c(3,4,6), "Other", NA))))
df$race_20 <- ifelse(df$V201549x == 1, "White",
                     ifelse(df$V201549x == 2, "Black",
                            ifelse(df$V201549x == 3, "Hispanic",
                                   ifelse(df$V201549x %in% c(4,5,6), "Other", NA))))
df$race_24 <- ifelse(df$V241501x == 1, "White",
                     ifelse(df$V241501x == 2, "Black",
                            ifelse(df$V241501x == 3, "Hispanic",
                                   ifelse(df$V241501x %in% c(4,5,6), "Other", NA))))
for (v in c("race_16","race_20","race_24"))
  df[[v]] <- relevel(factor(df[[v]]), ref = "White")

## SEX -> female dummy (1 = female, 0 = male)
## 2016 code 3 ("Other") -> NA; no equivalent in 2020/2024
df$female_16 <- ifelse(df$V161342 == 2, 1, ifelse(df$V161342 == 1, 0, NA))
df$female_20 <- ifelse(df$V201600 == 2, 1, ifelse(df$V201600 == 1, 0, NA))
df$female_24 <- ifelse(df$V241550 == 2, 1, ifelse(df$V241550 == 1, 0, NA))

#-----------------------------
#5) PCA: COMPARE ECONOMIC PRESSURE INDEX VERSIONS
#------------------------------

econ_vars <- c("retro_fin","prosp_fin","financials","net_jobloss",
               "housing","job_worry","paycut","own_jobloss")

## --- Stack to long: one row per person per wave (handles "retro_fin16" naming)
econ_long <- df %>%
  mutate(id = row_number()) %>%
  select(id, matches(paste0("^(", paste(econ_vars, collapse = "|"), ")(16|20|24)$"))) %>%
  pivot_longer(-id, names_to = c(".value", "year"),
               names_pattern = "(.*)(16|20|24)$")

# test for covar
## --- How the items relate to each other
round(cor(econ_long[econ_vars], use = "pairwise.complete.obs", method = "spearman"), 2)

## --- Function: run one PCA and print the key numbers
run_pca <- function(items, label) {
  ok  <- complete.cases(econ_long[items])
  pca <- prcomp(econ_long[ok, items], center = TRUE, scale. = TRUE)  
  ev  <- pca$sdev^2
  cat("\n=====", label, "=====\n")
  cat("Person-waves used:", sum(ok), "\n"); print(table(econ_long$year[ok]))
  cat("Eigenvalues:", round(ev, 2), "\n")
  cat("Components > 1:", sum(ev > 1), "\n")
  cat("PC1 share of variance:", round(ev[1] / sum(ev), 2), "\n")
  cat("Loadings (first 3 PCs):\n")
  print(round(sweep(pca$rotation[, 1:min(3, length(items))], 2,
                    pca$sdev[1:min(3, length(items))], "*"), 2))
  invisible(pca)
}

#pca a = looks at items that have already happened, retroactive view of financials, worry about current finances, 
#if r knows people in their close circle that have lost a job
pA <- run_pca(c("retro_fin","financials","net_jobloss"),             "A: core 3")

#same as above but includes prospect financials 
pB <- run_pca(c("retro_fin","prosp_fin","financials","net_jobloss"), "B: core 4")

#instead of including prospective finances, include housing too

pC <- run_pca(c("retro_fin","prosp_fin","financials","housing"), "C: core 4")

#all
pD <- run_pca(econ_vars,                                              "D: all 7")

#all current variables DIRECTLY impacting r, retro_fin, financials, housing, 
pE <- run_pca(c("retro_fin","financials", "paycut"), "E: core 4")

pF <- run_pca(c("retro_fin","financials", "paycut", "own_jobloss"), "F: core 4")

#going to run with this combination for our final index. it includes only variables that reflect things that HAVE happened in the past. it does not reflect sentiment. by taking out own_jobloss and paycut we also increase our n by 30%. this captures people who are out of the laborforce. 
pG <- run_pca(c("retro_fin","financials","net_jobloss"), "F: core 4")


## --- Scree plots (dashed line = eigenvalue of 1)
dev.off()   # clears any stuck plot settings
plot(pca_final$sdev^2, type = "b", ylab = "Eigenvalue", xlab = "Component",
     main = "Scree plot: economic pressure index")
abline(h = 1, lty = 2)

#-----------------------------
#6) FINAL ECONOMIC PRESSURE INDEX, one for 2016, 2020, and 2024
#------------------------------
## Items: retrospective finances, financial worry, family/friends lost jobs
## All three asked of everyone -> index covers the full panel
## Pooled PCA (2016/2020/2024 stacked): PC1 eigenvalue 1.51, 50% of variance,
## only component > 1; loadings 0.75 / 0.81 / 0.53

econ_items <- c("retro_fin", "financials", "net_jobloss")

ok_final  <- complete.cases(econ_long[econ_items])
pca_final <- prcomp(econ_long[ok_final, econ_items], center = TRUE, scale. = TRUE)

## --- Score everyone; make higher = more pressure; standardize to SD 1 (pooled)
econ_long$econ <- NA
econ_long$econ[ok_final] <- pca_final$x[, 1]
if (pca_final$rotation["financials", 1] < 0) econ_long$econ <- -econ_long$econ
econ_long$econ <- (econ_long$econ - mean(econ_long$econ, na.rm = TRUE)) /
  sd(econ_long$econ, na.rm = TRUE)

## --- Put back into df as econ_16, econ_20, econ_24
df <- df %>% mutate(id = row_number())
econ_wide <- econ_long %>%
  select(id, year, econ) %>%
  pivot_wider(names_from = year, values_from = econ, names_prefix = "econ_")
df <- df %>%
  select(-any_of(c("econ_16","econ_20","econ_24"))) %>%
  left_join(econ_wide, by = "id")

## --- Checks
summary(pca_final)                                      # PC1 ~ 0.50
round(pca_final$sdev^2, 2)                              # 1.51 0.90 0.59
round(abs(pca_final$rotation[, 1] * pca_final$sdev[1]), 2)  # 0.75 0.81 0.53 (report these)
summary(df[c("econ_16","econ_20","econ_24")])           # means show trend over time
cor(df$econ_24, df$financials24, use = "complete.obs")  # must be positive

#-----------------------------
#7) Second Clean
#------------------------------

## --- 7a. Long data: one row per person-wave, all model variables
model_vars <- c("strongman","auth","pid7","inc_pct","educ","age","race","female","econ")

model_long <- df %>%
  select(id, V240106b, matches(paste0("^(", paste(model_vars, collapse = "|"), ")_(16|20|24)$"))) %>%
  mutate(across(starts_with("race_"), as.character)) %>%       # factors can't be stacked
  pivot_longer(-c(id, V240106b), names_to = c(".value", "year"),
               names_pattern = "(.*)_(16|20|24)$") %>%
  mutate(year = factor(year, levels = c("16","20","24")),
         race = relevel(factor(race), ref = "White"))

## --- 7b. Common analysis sample: complete on every model variable + weight
model_long <- model_long %>%
  filter(complete.cases(across(all_of(c(model_vars, "V240106b")))))

table(model_long$year)          # person-waves per year in the final sample

## --- 7c. Center econ and authoritarianism on the analysis sample (weighted)
model_long <- model_long %>%
  mutate(econ_c = econ - weighted.mean(econ, V240106b),
         auth_c = auth - weighted.mean(auth, V240106b))

## --- 7d. Quick look at the final sample
model_long %>%
  group_by(year) %>%
  summarise(n = n(),
            strongman = round(weighted.mean(strongman, V240106b), 2),
            econ      = round(weighted.mean(econ, V240106b), 2),
            auth      = round(weighted.mean(auth, V240106b), 2))

#-----------------------------
#8) MODELS
#------------------------------
## Outcome: strongman (1-5, higher = more agree a strong leader can bend rules)
## Key predictor: econ_c (economic pressure, SD units, centered on analysis sample)
## Moderator: auth_c (authoritarian disposition, 0-1 scale, centered)
## All models weighted with the 2016-2024 panel weight (V240106b)

ctrl_demo <- "inc_pct + educ + age + race + female"

## ---- 8a. Per-year models, controls added step by step --------------------
m1 <- feols(strongman ~ econ_c,
            data = model_long, split = ~year, weights = ~V240106b, vcov = "hetero")
m2 <- feols(as.formula(paste("strongman ~ econ_c +", ctrl_demo)),
            data = model_long, split = ~year, weights = ~V240106b, vcov = "hetero")
m3 <- feols(as.formula(paste("strongman ~ econ_c +", ctrl_demo, "+ pid7 + auth_c")),
            data = model_long, split = ~year, weights = ~V240106b, vcov = "hetero")

etable(m1, m2, m3, keep = c("econ_c","pid7","auth_c"))   # quick look
## Does econ_c survive once demographics, party ID and authoritarianism enter?


## ---- 8b. Pooled model: did the econ effect change across years? ----------
## Every control interacted with year, so this matches the per-year models;
## clustered by person because the same people appear in all 3 waves
m_pool <- feols(as.formula(paste("strongman ~ (econ_c +", ctrl_demo, "+ pid7 + auth_c) * year")),
                data = model_long, weights = ~V240106b, cluster = ~id)

coeftable(m_pool)[c("econ_c","econ_c:year20","econ_c:year24"), ]
## econ_c         = effect in 2016
## econ_c:year20  = change 2016 -> 2020 (its t-test is your test of change)
## econ_c:year24  = change 2016 -> 2024

hypotheses(m_pool, "`econ_c:year24` - `econ_c:year20` = 0")   # change 2020 -> 2024
wald(m_pool, keep = "^econ_c:year")                            # joint: same effect all years?


## ---- 8c. Moderation: does pressure matter more for authoritarians? --------
m_mod <- feols(as.formula(paste("strongman ~ econ_c * auth_c +", ctrl_demo, "+ pid7")),
               data = model_long, split = ~year, weights = ~V240106b, vcov = "hetero")
etable(m_mod, keep = c("econ_c","auth_c"))
## econ_c        = effect of pressure at average authoritarianism
## econ_c:auth_c = how that effect grows as authoritarianism rises (expect > 0)

## Robustness: is it really disposition, or partisanship? Add econ_c x pid7
m_mod_pid <- feols(as.formula(paste("strongman ~ econ_c * auth_c + econ_c * pid7 +", ctrl_demo)),
                   data = model_long, split = ~year, weights = ~V240106b, vcov = "hetero")
etable(m_mod, m_mod_pid, keep = c("econ_c"))

## Conditional effects: effect of pressure at low vs high authoritarianism (2024)
m_mod_24 <- feols(as.formula(paste("strongman ~ econ_c * auth_c +", ctrl_demo, "+ pid7")),
                  data = subset(model_long, year == "24"), weights = ~V240106b, vcov = "hetero")
slopes(m_mod_24, variables = "econ_c",
       newdata = datagrid(auth_c = quantile(model_long$auth_c, c(.25, .75))))


## ---- 8e. Robustness: ordered logit on 2024 (outcome is 5 ordered categories)
d24 <- subset(model_long, year == "24")
d24$strongman_f <- factor(d24$strongman, ordered = TRUE)
m_ologit <- polr(as.formula(paste("strongman_f ~ econ_c +", ctrl_demo, "+ pid7 + auth_c")),
                 data = d24, weights = V240106b, Hess = TRUE)
summary(m_ologit)
## Predicted probability of agreeing (4 or 5) at low vs high pressure
avg_predictions(m_ologit, variables = list(econ_c = c(-1, 1)))


## ---- 8f. Publication table: Table 1 ----------------------------------------
table1_models <- list("2016" = m3[[1]], "2020" = m3[[2]], "2024" = m3[[3]],
                      "Pooled" = m_pool)

table1_coefs <- c("econ_c"        = "Economic pressure",
                  "econ_c:year20" = "Econ. pressure × 2020",
                  "econ_c:year24" = "Econ. pressure × 2024",
                  "auth_c"        = "Authoritarianism",
                  "pid7"          = "Party ID (R high)",
                  "inc_pct"       = "Income percentile")

table1_title <- "Table 1. Economic Pressure and Support for a Strong Leader Who Bends the Rules"
table1_notes <- c("OLS estimates weighted with the 2016–2024 ANES panel weight (V240106b).",
                  "Year models: heteroskedasticity-robust SEs; pooled model: SEs clustered by respondent.",
                  "All models control for education, age, race/ethnicity, and sex.")

## View in RStudio
modelsummary(table1_models, coef_map = table1_coefs,
             stars = c("*" = .05, "**" = .01, "***" = .001),
             gof_map = c("nobs", "r.squared"),
             title = table1_title, notes = table1_notes)

## Save as Word file (downloadable, editable)
modelsummary(table1_models, coef_map = table1_coefs,
             stars = c("*" = .05, "**" = .01, "***" = .001),
             gof_map = c("nobs", "r.squared"),
             title = table1_title, notes = table1_notes,
             output = file.path(out_dir, "t able1.docx"))
#-----------------------------
#9) testing to see if worsened economic strain between 2016 and 2024 (skip 2020) impacts preference for strongman leaders 
#-----------------------------
w <- model_long %>%
  select(id, year, strongman, econ, pid7, auth, V240106b) %>%
  pivot_wider(names_from = year, values_from = c(strongman, econ, pid7, auth)) %>%
  mutate(dE   = econ_24 - econ_16,              # change in strain (+ = more strain)
         dS   = strongman_24 - strongman_16,    # change in strongman support
         up   = pmax(dE, 0),                    # = dE if strain rose, 0 otherwise (>= 0)
         down = pmin(dE, 0),                    # = dE if strain fell, 0 otherwise (<= 0)
         auth16_c = auth_16 - weighted.mean(auth_16, V240106b, na.rm = TRUE)) %>%
  filter(!is.na(dE), !is.na(dS))

nrow(w)   # people with both 2016 and 2024 data

## ---- 9a. Simple picture: did people whose strain rose move toward strongmen?
w %>%
  mutate(strain_change = case_when(dE >  0.5 ~ "More strain",
                                   dE < -0.5 ~ "Less strain",
                                   TRUE      ~ "About the same")) %>%
  group_by(strain_change) %>%
  summarise(n = n(),
            mean_change_strongman = round(weighted.mean(dS, V240106b), 2))

## ---- 9b. Main test: change in strain -> change in strongman support
m_ld <- feols(dS ~ dE + pid7_16 + auth16_c, data = w,
              weights = ~V240106b, vcov = "hetero")
summary(m_ld)
## dE = effect of 1 SD more strain on change in strongman support (H2: > 0)

## ---- 9c. Worsening vs easing separately
## up and down are on the same scale as dE, so a symmetric effect -> same coefficient
m_ld_asym <- feols(dS ~ up + down + pid7_16 + auth16_c, data = w,
                   weights = ~V240106b, vcov = "hetero")
summary(m_ld_asym)
hypotheses(m_ld_asym, "up = down")   # significant = worsening and easing differ
## ---- 9d. Publication table: Table 2 (H2) -----------------------------------
## Column 3 uses m_fe from section 8d -- make sure 8d was rerun as:
## m_fe <- feols(strongman ~ econ_c + pid7 | id + year,
##               data = model_long, weights = ~V240106b, cluster = ~id)

table2_models <- list("Long difference" = m_ld,
                      "Worsening vs. easing" = m_ld_asym,
                      "Person fixed effects" = m_fe)

table2_coefs <- c("dE"       = "Change in economic pressure, 2016–2024",
                  "econ_c"   = "Economic pressure (within-person)",
                  "up"       = "Increase in economic pressure",
                  "down"     = "Decrease in economic pressure",
                  "pid7_16"  = "Party ID, 2016 (R high)",
                  "pid7"     = "Party ID (R high)",
                  "auth16_c" = "Authoritarianism, 2016")

asym_p <- hypotheses(m_ld_asym, "up = down")$p.value
table2_rows <- data.frame(term = "Asymmetry test (increase = decrease), p",
                          "Long difference" = "",
                          "Worsening vs. easing" = sprintf("%.3f", asym_p),
                          "Person fixed effects" = "",
                          check.names = FALSE)

table2_title <- "Table 2. Change in Economic Pressure and Change in Support for a Strong Leader"
table2_notes <- c("Columns 1–2: dependent variable is the change in strongman support, 2016–2024 (1–5 scale); heteroskedasticity-robust SEs.",
                  "Column 3: dependent variable is strongman support; person and year fixed effects, all three waves; SEs clustered by respondent.",
                  "All models weighted with the 2016–2024 ANES panel weight (V240106b).")

## View in RStudio
modelsummary(table2_models, coef_map = table2_coefs,
             stars = c("*" = .05, "**" = .01, "***" = .001),
             gof_map = c("nobs", "r.squared", "r2.within"),
             add_rows = table2_rows,
             title = table2_title, notes = table2_notes)

## Save as Word file in the repo folder
modelsummary(table2_models, coef_map = table2_coefs,
             stars = c("*" = .05, "**" = .01, "***" = .001),
             gof_map = c("nobs", "r.squared", "r2.within"),
             add_rows = table2_rows,
             title = table2_title, notes = table2_notes,
             output = file.path(out_dir, "table2.docx"))