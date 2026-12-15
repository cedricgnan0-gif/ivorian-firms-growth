# Econometrics project - Ansu Gnan - UniNE - December 2026
# Topic: what drives the growth of firms in Cote d'Ivoire?
# Data: World Bank Enterprise Survey, Cote d'Ivoire 2023
# Source: Enterprise Surveys (http://www.enterprisesurveys.org), The World Bank

# Before running: Session > Set Working Directory > To Source File Location

# packages (install them once with install.packages() if needed)
library(haven)     # to read the .dta file
library(ggplot2)   # for the graphs
library(sandwich)  # robust standard errors
library(lmtest)    # coeftest, bptest, resettest
library(car)       # F tests and VIF

dir.create("output", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


#### 1. Load the data ####

raw <- read_dta("data/C-te-d-Ivoire-2023-full-data.dta")
dim(raw)   # 649 firms


#### 2. Clean the variables ####

# In the survey, negative numbers mean "don't know" or "does not apply".
# I change them to NA so R does not use them as real numbers.
to_num <- function(x) {
  x <- as.numeric(zap_labels(x))
  x[x < 0] <- NA
  return(x)
}

# Yes/No questions are coded 1 = yes and 2 = no. I want 1 = yes and 0 = no.
to_dummy <- function(x) {
  x <- to_num(x)
  x[x == 2] <- 0
  return(x)
}

df <- data.frame(id = raw$idstd)

# sales and employees (last fiscal year = 2022, three years before = 2019)
df$sales_2022 <- to_num(raw$d2)
df$sales_2019 <- to_num(raw$n3)
df$jobs_2022  <- to_num(raw$l1)
df$jobs_2019  <- to_num(raw$l2)

# Y = average sales growth per year in % (log difference divided by 3 years)
df$growth <- (log(df$sales_2022) - log(df$sales_2019)) / 3 * 100
df$job_growth <- (log(df$jobs_2022) - log(df$jobs_2019)) / 3 * 100

# log(0) gives -Inf, so I put NA when the result is not a normal number
df$growth[!is.finite(df$growth)] <- NA
df$job_growth[!is.finite(df$job_growth)] <- NA

# FINANCE
# k82: 1, 2 or 3 = the firm has a loan or a credit line, 4 = no
k82 <- to_num(raw$k82)
df$bank_loan <- NA
df$bank_loan[k82 == 1 | k82 == 2 | k82 == 3] <- 1
df$bank_loan[k82 == 4] <- 0

# working capital financed by banks / by suppliers (share > 0)
df$wc_bank <- ifelse(to_num(raw$k3bc) > 0, 1, 0)
df$wc_supplier <- ifelse(to_num(raw$k3f) > 0, 1, 0)

# credit constrained = loan rejected, or did not apply because discouraged
# not constrained = did not need a loan, or the loan was approved
applied <- to_num(raw$k162)   # 1-3 = applied, 4 = did not apply
outcome <- to_num(raw$k20a1)  # 1-2 = approved, 3 = rejected
reason  <- to_num(raw$k17)    # 1 = no need, 2-6 = discouraged
df$credit_constrained <- NA
df$credit_constrained[reason == 1] <- 0
df$credit_constrained[applied %in% 1:3 & outcome %in% 1:2] <- 0
df$credit_constrained[applied == 4 & reason %in% 2:6] <- 1
df$credit_constrained[applied %in% 1:3 & outcome == 3] <- 1

df$audited <- to_dummy(raw$k21)

# DIGITAL: e-payments
# k33 = % of payments received electronically, k38 = % of payments made
received <- to_num(raw$k33)
made     <- to_num(raw$k38)
df$epay <- NA
df$epay[received == 0 | made == 0] <- 0
df$epay[received > 0 | made > 0] <- 1

# type of e-payment: 1-3 = bank (online banking, cards),
# 4-5 = e-wallet or mobile money, 6 = other (stays NA)
type_r <- to_num(raw$k34)
type_m <- to_num(raw$k39)
df$epay_type <- NA
df$epay_type[df$epay == 0] <- "None"
df$epay_type[df$epay == 1 & (type_r %in% 4:5 | type_m %in% 4:5)] <- "Mobile money only"
df$epay_type[df$epay == 1 & (type_r %in% 1:3 | type_m %in% 1:3)] <- "Bank-based"
df$epay_type <- factor(df$epay_type, levels = c("None", "Mobile money only", "Bank-based"))

# INFRASTRUCTURE: water shortages last year
df$water_shortage <- to_dummy(raw$c152)

# STRATEGY: can the firm raise its prices without losing clients?
# careful: -7 (regulated prices) and -6 (set by HQ) are real answers here
e33 <- as.numeric(zap_labels(raw$e33))
df$pricing_power <- NA
df$pricing_power[e33 == 2] <- "No"
df$pricing_power[e33 == 1] <- "Yes"
df$pricing_power[e33 == -7 | e33 == -6] <- "Regulated"
df$pricing_power <- factor(df$pricing_power, levels = c("No", "Yes", "Regulated"))

# GOVERNANCE
df$owner_manager <- to_dummy(raw$b3a)
b1 <- to_num(raw$b1)   # legal status, 3 = sole proprietorship
df$company <- NA
df$company[b1 == 3] <- 0
df$company[b1 == 1 | b1 == 2 | b1 == 4 | b1 == 5] <- 1

# OPENNESS
df$foreign <- ifelse(to_num(raw$b2b) >= 10, 1, 0)
exports <- to_num(raw$d3b) + to_num(raw$d3c)
df$exporter <- ifelse(exports > 0, 1, 0)
df$website  <- to_dummy(raw$c22b)
df$training <- to_dummy(raw$l10)

# INVESTMENT in 2022
df$invested <- to_dummy(raw$k4)

# CONTROLS
df$log_size <- log(df$jobs_2019)
df$log_size[!is.finite(df$log_size)] <- NA
df$age <- 2022 - to_num(raw$b5)
df$log_age <- log(df$age + 1)
df$experience <- to_num(raw$b7)
df$sector <- as_factor(raw$a4a)
df$region <- as_factor(raw$a3a)

# for robustness: are the numbers reliable? (3 = arbitrary) and the weights
df$reliable <- ifelse(to_num(raw$a17) == 3, 0, 1)
df$weight <- to_num(raw$wmedian)


#### 3. Sample and outliers ####

# keep the firms where I can compute growth
df <- df[!is.na(df$growth), ]
nrow(df)   # 607 firms

# winsorize at 1% and 99% so a few extreme firms do not drive the results
low  <- quantile(df$growth, 0.01)
high <- quantile(df$growth, 0.99)
df$growth_w <- df$growth
df$growth_w[df$growth < low] <- low
df$growth_w[df$growth > high] <- high

low_j  <- quantile(df$job_growth, 0.01, na.rm = TRUE)
high_j <- quantile(df$job_growth, 0.99, na.rm = TRUE)
df$job_growth_w <- df$job_growth
df$job_growth_w[df$job_growth < low_j & !is.na(df$job_growth)] <- low_j
df$job_growth_w[df$job_growth > high_j & !is.na(df$job_growth)] <- high_j

summary(df$growth)     # before winsorizing
summary(df$growth_w)   # after winsorizing
mean(df$growth != df$growth_w)   # share of firms changed by winsorizing
mean(df$growth_w < 0)            # share of firms with falling sales
mean(df$growth_w > 20)           # share growing more than 20% per year
mean(df$growth == 0)             # share with the same sales in both years


#### 4. Descriptive statistics ####

vars <- c("growth_w", "job_growth_w", "bank_loan", "credit_constrained",
          "epay", "water_shortage", "wc_bank", "wc_supplier", "audited",
          "owner_manager", "company", "foreign", "exporter", "website",
          "training", "invested", "jobs_2019", "age", "experience")

# empty table, then I fill it one variable at a time
desc <- data.frame(variable = vars, N = NA, mean = NA, sd = NA,
                   median = NA, min = NA, max = NA)
for (i in 1:length(vars)) {
  x <- df[[vars[i]]]
  desc$N[i]      <- sum(!is.na(x))
  desc$mean[i]   <- round(mean(x, na.rm = TRUE), 2)
  desc$sd[i]     <- round(sd(x, na.rm = TRUE), 2)
  desc$median[i] <- round(median(x, na.rm = TRUE), 2)
  desc$min[i]    <- round(min(x, na.rm = TRUE), 2)
  desc$max[i]    <- round(max(x, na.rm = TRUE), 2)
}
desc
write.csv(desc, "output/table1_descriptive.csv", row.names = FALSE)

table(df$epay_type)
table(df$pricing_power)
table(df$sector)
table(df$region)

# histogram of growth
ggplot(df, aes(x = growth_w)) +
  geom_histogram(binwidth = 5, fill = "steelblue", colour = "white") +
  geom_vline(xintercept = median(df$growth_w), linetype = "dashed") +
  labs(title = "Distribution of sales growth, 2019-2022",
       x = "Average annual sales growth (%)", y = "Number of firms",
       caption = "Source: Enterprise Surveys, The World Bank") +
  theme_minimal()
ggsave("figures/fig1_growth_histogram.png", width = 8, height = 5)

# simple t-tests: do firms with the lever grow faster? (no controls yet)
t.test(growth_w ~ bank_loan, data = df)
t.test(growth_w ~ credit_constrained, data = df)
t.test(growth_w ~ epay, data = df)
t.test(growth_w ~ water_shortage, data = df)


#### 5. Regressions ####

# I use the same firms in the three models so I can compare them
model_vars <- c("growth_w", "bank_loan", "credit_constrained", "wc_bank",
                "wc_supplier", "audited", "epay", "water_shortage",
                "pricing_power", "owner_manager", "company", "foreign",
                "exporter", "website", "training", "invested",
                "log_size", "log_age", "experience", "sector", "region")
reg <- df[complete.cases(df[model_vars]), ]
nrow(reg)   # 402 firms

# are these 402 firms different from the firms I lose?
lost <- df[!(df$id %in% reg$id), ]
t.test(reg$growth_w, lost$growth_w)

# M1: only bank loan
m1 <- lm(growth_w ~ bank_loan, data = reg)

# M2: all the levers
m2 <- lm(growth_w ~ bank_loan + credit_constrained + wc_bank + wc_supplier +
           audited + epay + water_shortage + pricing_power + owner_manager +
           company + foreign + exporter + website + training + invested,
         data = reg)

# M3: all the levers + controls (main model)
m3 <- lm(growth_w ~ bank_loan + credit_constrained + wc_bank + wc_supplier +
           audited + epay + water_shortage + pricing_power + owner_manager +
           company + foreign + exporter + website + training + invested +
           log_size + log_age + experience + sector + region,
         data = reg)

# robust standard errors (HC1) because of heteroskedasticity (see BP test)
coeftest(m1, vcov = vcovHC(m1, type = "HC1"))
coeftest(m2, vcov = vcovHC(m2, type = "HC1"))
coeftest(m3, vcov = vcovHC(m3, type = "HC1"))

summary(m1)$r.squared
summary(m2)$r.squared
summary(m3)$r.squared
summary(m1)$adj.r.squared
summary(m2)$adj.r.squared
summary(m3)$adj.r.squared

# save the results in csv files
res_m1 <- coeftest(m1, vcov = vcovHC(m1, type = "HC1"))
res_m2 <- coeftest(m2, vcov = vcovHC(m2, type = "HC1"))
res_m3 <- coeftest(m3, vcov = vcovHC(m3, type = "HC1"))
write.csv(round(res_m1[, ], 3), "output/table2_model_m1.csv")
write.csv(round(res_m2[, ], 3), "output/table2_model_m2.csv")
write.csv(round(res_m3[, ], 3), "output/table2_model_m3.csv")

# the e-payment coefficient is 3.1 in M2 but 6.1 in M3. Why?
# I add the controls to M2 one by one and look at the epay coefficient
m2_size   <- update(m2, . ~ . + log_size)
m2_age    <- update(m2, . ~ . + log_age)
m2_exp    <- update(m2, . ~ . + experience)
m2_sector <- update(m2, . ~ . + sector)
m2_region <- update(m2, . ~ . + region)
coef(m2_size)["epay"]
coef(m2_age)["epay"]
coef(m2_exp)["epay"]
coef(m2_sector)["epay"]
coef(m2_region)["epay"]   # only region changes it a lot

# e-payment use and mean growth by region
round(prop.table(table(reg$region, reg$epay), 1), 2)
round(tapply(reg$growth_w, reg$region, mean), 1)


#### 6. Joint F tests (robust) ####

# H0: all the coefficients of the group are equal to 0
rob_vcov <- vcovHC(m3, type = "HC1")

# finance
linearHypothesis(m3, c("bank_loan = 0", "credit_constrained = 0", "wc_bank = 0",
                       "wc_supplier = 0", "audited = 0"), vcov. = rob_vcov)
# digital
linearHypothesis(m3, c("epay = 0"), vcov. = rob_vcov)
# water
linearHypothesis(m3, c("water_shortage = 0"), vcov. = rob_vcov)
# strategy
linearHypothesis(m3, c("pricing_powerYes = 0", "pricing_powerRegulated = 0"),
                 vcov. = rob_vcov)
# governance
linearHypothesis(m3, c("owner_manager = 0", "company = 0"), vcov. = rob_vcov)
# openness
linearHypothesis(m3, c("foreign = 0", "exporter = 0", "website = 0",
                       "training = 0"), vcov. = rob_vcov)


#### 7. Checking the OLS assumptions ####

# heteroskedasticity: Breusch-Pagan test (p < 0.05 = heteroskedasticity)
bptest(m3)

# multicollinearity: VIF (problem if the last column is above about 2.2)
vif(m3)

# functional form: RESET test (p < 0.05 = the model is maybe not linear enough)
resettest(m3, power = 2:3)

# normality of the residuals: Shapiro-Wilk test and Q-Q plot
shapiro.test(resid(m3))

plot(fitted(m3), resid(m3), main = "Residuals vs fitted values (M3)",
     xlab = "Fitted growth", ylab = "Residuals")
abline(h = 0, lty = 2)

png("figures/appendix_qqplot_m3.png", width = 600, height = 500)
qqnorm(resid(m3), main = "Q-Q plot of the residuals (M3)")
qqline(resid(m3))
dev.off()


#### 8. Robustness checks ####

key <- c("bank_loan", "credit_constrained", "epay", "water_shortage")

# R1: growth without winsorizing
r1 <- update(m3, growth ~ .)
coeftest(r1, vcov = vcovHC(r1, type = "HC1"))[key, ]

# R2: only firms with reliable numbers
reg_reliable <- reg[reg$reliable == 1, ]
r2 <- update(m3, data = reg_reliable)
nobs(r2)
coeftest(r2, vcov = vcovHC(r2, type = "HC1"))[key, ]

# R3: with the survey weights
r3 <- update(m3, weights = weight)
coeftest(r3, vcov = vcovHC(r3, type = "HC1"))[key, ]

# R4: job growth instead of sales growth
r4 <- update(m3, job_growth_w ~ .)
nobs(r4)
coeftest(r4, vcov = vcovHC(r4, type = "HC1"))[key, ]

# R5: without credit_constrained (it has many missing values) -> more firms
model_vars5 <- model_vars[model_vars != "credit_constrained"]
reg5 <- df[complete.cases(df[model_vars5]), ]
r5 <- lm(growth_w ~ bank_loan + wc_bank + wc_supplier + audited + epay +
           water_shortage + pricing_power + owner_manager + company + foreign +
           exporter + website + training + invested + log_size + log_age +
           experience + sector + region, data = reg5)
nobs(r5)
coeftest(r5, vcov = vcovHC(r5, type = "HC1"))[c("bank_loan", "epay", "water_shortage"), ]

# R6: bank e-payments vs mobile money only (reference = no e-payment)
reg6 <- reg[!is.na(reg$epay_type), ]
r6 <- lm(growth_w ~ bank_loan + credit_constrained + wc_bank + wc_supplier +
           audited + epay_type + water_shortage + pricing_power + owner_manager +
           company + foreign + exporter + website + training + invested +
           log_size + log_age + experience + sector + region,
         data = reg6)
nobs(r6)
coeftest(r6, vcov = vcovHC(r6, type = "HC1"))[c("epay_typeMobile money only", "epay_typeBank-based"), ]
# is bank-based different from mobile money only?
linearHypothesis(r6, "epay_typeMobile money only = epay_typeBank-based",
                 vcov. = vcovHC(r6, type = "HC1"))

# one table with the 4 key coefficients of each model
robust_table <- data.frame(
  variable = key,
  M3 = round(coef(m3)[key], 2),
  R1_raw_growth = round(coef(r1)[key], 2),
  R2_reliable = round(coef(r2)[key], 2),
  R3_weighted = round(coef(r3)[key], 2),
  R4_job_growth = round(coef(r4)[key], 2)
)
robust_table
write.csv(robust_table, "output/table3_robustness.csv", row.names = FALSE)


#### 9. Coefficient plot of M3 ####

coefs <- data.frame(
  variable = rownames(res_m3),
  estimate = res_m3[, 1],
  se = res_m3[, 2]
)

# keep only the levers (not the intercept and the controls)
levers <- c("bank_loan", "credit_constrained", "epay", "water_shortage",
            "wc_bank", "wc_supplier", "audited", "pricing_powerYes",
            "owner_manager", "company", "foreign", "exporter", "website",
            "training", "invested")
coefs <- coefs[coefs$variable %in% levers, ]

# 95% confidence interval
coefs$low  <- coefs$estimate - 1.96 * coefs$se
coefs$high <- coefs$estimate + 1.96 * coefs$se
coefs$significant <- ifelse(coefs$low > 0 | coefs$high < 0, "Yes (5%)", "No")

# nicer names for the graph
coefs$variable[coefs$variable == "bank_loan"] <- "Bank loan"
coefs$variable[coefs$variable == "credit_constrained"] <- "Credit constrained"
coefs$variable[coefs$variable == "epay"] <- "Uses e-payments"
coefs$variable[coefs$variable == "water_shortage"] <- "Water shortages"
coefs$variable[coefs$variable == "wc_bank"] <- "Working capital: bank"
coefs$variable[coefs$variable == "wc_supplier"] <- "Working capital: suppliers"
coefs$variable[coefs$variable == "audited"] <- "Audited accounts"
coefs$variable[coefs$variable == "pricing_powerYes"] <- "Pricing power"
coefs$variable[coefs$variable == "owner_manager"] <- "Owner is manager"
coefs$variable[coefs$variable == "company"] <- "Company (vs sole owner)"
coefs$variable[coefs$variable == "foreign"] <- "Foreign-owned"
coefs$variable[coefs$variable == "exporter"] <- "Exporter"
coefs$variable[coefs$variable == "website"] <- "Website"
coefs$variable[coefs$variable == "training"] <- "Staff training"
coefs$variable[coefs$variable == "invested"] <- "Invested in 2022"

ggplot(coefs, aes(x = estimate, y = reorder(variable, estimate), colour = significant)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.2, orientation = "y") +
  geom_point(size = 2) +
  scale_colour_manual(values = c("Yes (5%)" = "steelblue", "No" = "grey60")) +
  labs(title = "Effect of each lever on annual sales growth (model M3)",
       x = "Percentage points per year (95% confidence interval)", y = "",
       colour = "Significant",
       caption = "Controls: size, age, experience, sector, region. Robust (HC1) errors.") +
  theme_minimal()
ggsave("figures/fig2_coefficients_m3.png", width = 8, height = 6)
