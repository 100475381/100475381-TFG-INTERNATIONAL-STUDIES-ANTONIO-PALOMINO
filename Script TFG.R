install.packages(c("tidyverse", "psych"))
library(tidyverse)
library(psych)
library(readxl)

dataset <- dataset %>%
  mutate(
    mig_share_15_64 = ifelse(mig_share_15_64 == 0, NA, mig_share_15_64),
    mig_share_65plus = ifelse(mig_share_65plus == 0, NA, mig_share_65plus)
  )
table1 <- dataset %>%
  select(oadr, mig_rate, mig_share_15_64, mig_share_65plus,
         tfr, life_exp, gdp_pc, pop_growth) %>%
  psych::describe()

table1_clean <- table1 %>%
  select(mean, sd, min, max)

print(table1_clean)

write.csv(table1_clean, "table1.csv")
fig1a_data <- dataset %>%
  group_by(year) %>%
  summarise(
    oadr_avg = mean(oadr, na.rm = TRUE)
  )
fig1a <- ggplot(fig1a_data, aes(x = year, y = oadr_avg)) +
  geom_line(size = 1) +
  labs(
    title = "Trend of Ageing in the EU",
    x = "Year",
    y = "Old-Age Dependency Ratio"
  ) +
  theme_minimal()
print(fig1a)
ggsave("figure1a_oadr.png", plot = fig1a, width = 8, height = 5)

fig1b_data <- dataset %>%
  group_by(year) %>%
  summarise(
    mig_avg = mean(mig_rate, na.rm = TRUE)
  )
fig1b <- ggplot(fig1b_data, aes(x = year, y = mig_avg)) +
  geom_line(size = 1) +
  labs(
    title = "Trend of Migration in the EU",
    x = "Year",
    y = "Net Migration Rate"
  ) +
  theme_minimal()
print(fig1b)
ggsave("figure1b_migration.png", plot = fig1b, width = 8, height = 5)
fig2_data <- dataset %>%
  filter(mig_rate > -10, mig_rate < 10)
fig2 <- ggplot(fig2_data, aes(x = mig_rate, y = oadr)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "black") +
  labs(
    title = "Migration and Ageing (Excluding Extreme Values)",
    x = "Net Migration Rate",
    y = "Old-Age Dependency Ratio"
  ) +
  theme_minimal()
print(fig2)
ggsave("figure2_scatter.png", plot = fig2, width = 8, height = 5)
fig_box_oadr <- ggplot(dataset, aes(x = reorder(country, oadr, median), y = oadr)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Ageing Across Countries",
    x = "Country",
    y = "Old-Age Dependency Ratio"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

print(fig_box_oadr)

ggsave("figure_box_oadr.png", plot = fig_box_oadr, width = 10, height = 6)

install.packages(c("plm", "lmtest", "sandwich", "stargazer"))

library(plm)
library(lmtest)
library(sandwich)
library(stargazer)

dataset$country <- as.factor(dataset$country)
dataset$year <- as.factor(dataset$year)

pdata <- pdata.frame(dataset, index = c("country", "year"))

model1 <- plm(
  oadr ~ mig_rate + tfr + life_exp + gdp_pc + pop_growth,
  data = pdata,
  model = "within"
)
model1_tw <- plm(
  oadr ~ mig_rate + tfr + life_exp + gdp_pc + pop_growth + factor(year),
  data = pdata,
  model = "within"
)
coeftest(model1_tw, vcov = vcovHC(model1_tw, type = "HC1"))

stargazer(model1_tw,
          type = "text",
          se = list(sqrt(diag(vcovHC(model1_tw, type = "HC1")))),
          title = "Model 1: Effect of Migration on Ageing",
          dep.var.labels = "Old-Age Dependency Ratio",
          covariate.labels = c("Net Migration Rate", "Fertility Rate", "Life Expectancy", "GDP per Capita", "Population Growth"),
          omit = "factor",
          digits = 3)
summary(model1_tw)
install.packages("modelsummary")

install.packages("openxlsx")
library(modelsummary)
modelsummary(
  model1_tw,
  vcov = vcovHC(model1_tw, type = "HC1"),
  stars = TRUE,
  output = "table2.xlsx",
  coef_omit = "factor"
)
library(dplyr)

library(plm)
library(lmtest)
library(sandwich)
library(modelsummary)

pdata_m2$country <- as.factor(pdata_m2$country)
pdata_m2$year <- as.numeric(pdata_m2$year)
pdata_m2 <- pdata.frame(pdata_m2, index = c("country", "year"))
names(pdata_m2)[names(pdata_m2) == "aodr_initial"] <- "oadr_initial"
model2 <- plm(
  oadr ~ mig_rate +
    mig_share_15_64 + mig_share_65plus +
    mig_rate:mig_share_15_64 +
    mig_rate:mig_share_65plus +
    mig_rate:oadr_initial +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata_m2,
  model = "within"
)
coeftest(model2, vcov = vcovHC(model2, type = "HC1"))
modelsummary(
  model2,
  vcov = vcovHC(model2, type = "HC1"),
  stars = TRUE,
  coef_omit = "factor",
  output = "table3.xlsx"
)
summary(pdata_m2)

library(plm)
library(lmtest)
library(sandwich)
library(modelsummary)
library(dplyr)

model_median <- plm(
  median_age ~ mig_rate +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata,
  model = "within"
)

coeftest(model_median, vcov = vcovHC(model_median, type = "HC1"))
quantile(pdata_m2$mig_rate, probs = c(0.01, 0.99), na.rm = TRUE)
pdata_trim <- pdata_m2[
  pdata_m2$mig_rate > quantile(pdata_m2$mig_rate, 0.01, na.rm = TRUE) &
    pdata_m2$mig_rate < quantile(pdata_m2$mig_rate, 0.99, na.rm = TRUE),
]
model_trim <- plm(
  oadr ~ mig_rate +
    mig_share_15_64 + mig_share_65plus +
    mig_rate:mig_share_15_64 +
    mig_rate:mig_share_65plus +
    mig_rate:oadr_initial +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata_trim,
  model = "within"
)

model_simple <- plm(
  oadr ~ mig_rate +
    mig_share_15_64 + mig_share_65plus +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata_m2,
  model = "within"
)

coeftest(model_simple, vcov = vcovHC(model_simple, type = "HC1"))
modelsummary(
  list(
    "Baseline Model 2" = model2,
    "Median Age (Full Sample)" = model_median,
    "Trimmed Sample" = model_trim,
    "No Interactions" = model_simple
  ),
  vcov = "HC1",
  stars = TRUE,
  coef_omit = "factor",
  output = "table6_robustness.xlsx"
)

pdata <- pdata.frame(dataset, index = c("country", "year"))

library(plm)
library(lmtest)
library(sandwich)

model_lag5 <- plm(
  oadr ~ mig_rate + mig_rate_lag5 +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata,
  model = "within"
)

coeftest(model_lag5,
         vcov = vcovHC(model_lag5,
                       type = "HC1",
                       cluster = "group"))

model_lag20 <- plm(
  oadr ~ mig_rate + mig_rate_lag20 +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata,
  model = "within"
)

coeftest(model_lag20,
         vcov = vcovHC(model_lag20,
                       type = "HC1",
                       cluster = "group"))


model_lag5_only <- plm(
  oadr ~ mig_rate_lag5 +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata,
  model = "within"
)

coeftest(
  model_lag5_only,
  vcov = vcovHC(
    model_lag5_only,
    type = "HC1",
    cluster = "group"
  )
)

model_lag20_only <- plm(
  oadr ~ mig_rate_lag20 +
    tfr + life_exp + gdp_pc + pop_growth +
    factor(year),
  data = pdata,
  model = "within"
)

coeftest(
  model_lag20_only,
  vcov = vcovHC(
    model_lag20_only,
    type = "HC1",
    cluster = "group"
  )
)
