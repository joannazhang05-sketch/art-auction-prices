# What Drives Contemporary Art Auction Prices?
# Analysis code for the Stat 139 final project (Harvard, Fall 2026).
#
# Run from the repository root after placing the data at data/art_auction.csv
# (see data/README.md):
#   Rscript analysis.R
#
# The script fits every model in the paper and prints the tables (as LaTeX).
# Plots are written to figures.pdf. The cluster bootstrap refits the model
# 500 times, so a full run takes a few minutes.
#
# Required packages:
#   install.packages(c("knitr", "sandwich", "lmtest", "lme4", "lmerTest", "car"))

pdf("figures.pdf", width = 8, height = 5)

# install.packages(c("sandwich", "lmtest", "lme4", "lmerTest", "car"))
library(sandwich) # clustered standard errors
library(lmtest)    # coeftest(), waldtest(), bptest()
library(lme4)      # random intercept model
library(lmerTest) # p-values for lmer()
library(car)       # vif()
fp <- function(p) ifelse(p < 1e-4, "$<$0.0001", formatC(signif(p, 3), format = "fg", digits = 3))
fpt <- function(p) sub("$<$", "< ", fp(p), fixed = TRUE) # for inline text
pct <- function(b) round(100 * (exp(b) - 1), 1)
art <- read.csv("data/art_auction.csv", check.names = FALSE)

names(art)[names(art) == ""] <- "row_id"

collapse_dummies <- function(data, cols, labels) {
  labels[max.col(as.matrix(data[, cols]), ties.method = "first")]
}

art$log_price <- log(art$price_usd)
art$log_size <- log(art$size_inchsqr)

art$genre <- "Other"
art$genre[art$Genre___Painting == 1]    <- "Painting"
art$genre[art$Genre___Sculpture == 1]   <- "Sculpture"
art$genre[art$Genre___Print == 1]       <- "Print"
art$genre[art$Genre___Photography == 1] <- "Photography"
art$genre <- factor(art$genre, levels = c("Photography", "Print", "Sculpture",
                                          "Painting", "Other"))

art$gender <- collapse_dummies(art, c("gender_male", "gender_female",
                                      "gender_NA"), c("Male", "Female", NA))

art$degree <- collapse_dummies(art, c("no_degree", "undergrad",
                                      "grad", "degree_NA"),
                               c("No degree", "Undergrad", "Grad", NA))

art$elite_award <- ifelse(art$elite_award_received == 1, "Received", "Not received")

tier_cols <- grep("^Tier - ", names(art), value = TRUE)
art$tier <- sub("Tier - ", "Tier ", tier_cols[max.col(as.matrix(art[, tier_cols]), ties.method = "first")])
country_cols <- grep("^Country - ", names(art), value = TRUE)

art$country <- sub("Country - ", "", country_cols[max.col(as.matrix(art[, country_cols]), ties.method = "first")])

# Annual average U.S. CPI-U (1982-84 = 100)
cpi <- data.frame(
  year = 1996:2012,
  cpi = c(
    156.9, 160.5, 163.0, 166.6, 172.2,
    177.1, 179.9, 184.0, 188.9, 195.3,
    201.6, 207.3, 215.3, 214.5, 218.1,
    224.9, 229.6
  )
)

# Match each auction year to its annual CPI value
art$cpi <- cpi$cpi[match(art$year, cpi$year)]

# Express every sale price in 2012 dollars
art$price_2012 <- art$price_usd * (229.6 / art$cpi)
art$log_price_2012 <- log(art$price_2012)

# Indicator for auctions after 2008
art$post_2008 <- ifelse(art$year > 2008, 1, 0)
# Reconstructed artist groups (the data have no artist identifier).
# Sales are grouped by traits that do not change for an artist: gender, education,
# elite-school, and country-of-residence codes, plus inferred birth year
# (sale year minus age), linking birth years that differ by one.
living_cols <- grep("^Living - ", names(art), value = TRUE)
art$living <- living_cols[max.col(as.matrix(art[, living_cols]), ties.method = "first")]
art$birth_year <- as.integer(substr(art$eventdate, 1, 4)) - art$age

trait_key <- with(art, paste(gender_male, gender_female, degree_NA, grad, no_degree, undergrad,
                               edu_NA, edu_abroad, edu_both, edu_domestic,
                               elite_school, elite_school_NA, living, sep = "|"))
art$artist_id <- NA_character_
for (k in unique(trait_key)) {
    rows   <- which(trait_key == k)
    births <- sort(unique(art$birth_year[rows]))
    grp    <- setNames(cumsum(c(1, diff(births) > 1)), births)
    art$artist_id[rows] <- paste(k, grp[as.character(art$birth_year[rows])])
}
art$artist_id <- factor(art$artist_id)
cont_vars <- c("price_usd", "price_2012", "log_price_2012",
                 "size_inchsqr", "age", "year", "solo_show", "group_show",
                 "public_inst", "private_inst", "fest_biennal",

              "price_usd_prev_5_mean")

cont_tbl <- data.frame(
  Variable   = cont_vars,
  Missing    = sapply(art[cont_vars], function(x) sum(is.na(x))),
  NonMissing = sapply(art[cont_vars], function(x) sum(!is.na(x))),
  Mean       = sapply(art[cont_vars], mean,   na.rm = TRUE),
  Median     = sapply(art[cont_vars], median, na.rm = TRUE),
  SD         = sapply(art[cont_vars], sd,     na.rm = TRUE),
  IQR        = sapply(art[cont_vars], IQR,    na.rm = TRUE),
  row.names = NULL
)

cont_tbl$Variable <- gsub("_", "\\\\_", cont_tbl$Variable)
knitr::kable(cont_tbl, format = "latex", booktabs = TRUE, linesep = "", escape = FALSE,
             digits = 2, format.args = list(big.mark = ","),
             col.names = c("Variable", "Missing", "Non-missing", "Mean", "Median", "SD", "IQR"))
cat_vars <- c("genre", "gender", "degree", "elite_award", "tier", "country")

cat_tbl <- do.call(rbind, lapply(cat_vars, function(v) {
  x <- art[[v]]
  counts <- table(x)
  data.frame(
    Variable   = v,
    Level      = names(counts),
    N          = as.integer(counts),
    Missing    = sum(is.na(x)),
    NonMissing = sum(!is.na(x))
  )
}))

# Show each variable's name and missing counts only on its first row
first_row <- !duplicated(cat_tbl$Variable)
cat_tbl$Missing[!first_row]    <- NA
cat_tbl$NonMissing[!first_row] <- NA
cat_tbl$Variable <- ifelse(first_row, gsub("_", "\\\\_", cat_tbl$Variable), "")
options(knitr.kable.NA = "")
knitr::kable(cat_tbl, format = "latex", booktabs = TRUE, linesep = "", escape = FALSE,
             format.args = list(big.mark = ","),
             col.names = c("Variable", "Level", "N", "Missing", "Non-missing"))
par(mfrow = c(1, 2))
hist(art$price_2012, breaks = 40, col = "lightblue",
     main = "Sale price (2012 USD)", xlab = "Price in 2012 USD")
hist(art$log_price_2012, breaks = 40, col = "lightblue",
     main = "Log sale price (2012 USD)",

     xlab = "log(Price in 2012 USD)")
par(mfrow = c(1, 1))

boxplot(log_price_2012 ~ genre, data = art, col = "lightgray",
        xlab = "Genre", ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted sale price by genre")
med <- tapply(art$log_price_2012, art$genre, median, na.rm = TRUE)
plot(art$log_size, art$log_price_2012,
     pch = 16, col = rgb(0, 0, 0, 0.1),
     xlab = "log(Size, square inches)",
     ylab = "Log price (2012 USD)",
     main = "Inflation-adjusted price vs. artwork size")
abline(lm(log_price_2012 ~ log_size, data = art),
       col = "red", lwd = 2)
plot(art$age, art$log_price_2012,
     pch = 16, col = rgb(0, 0, 0, 0.1),
     xlab = "Artist age (years)",
     ylab = "Log price (2012 USD)",
     main = "Inflation-adjusted price vs. artist age")
lines(lowess(art$age, art$log_price_2012),
      col = "red", lwd = 2)
boxplot(log_price_2012 ~ elite_award, data = art,
        col = "lightgray",
        xlab = "Elite award status",
        ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted price by award status")
boxplot(log_price_2012 ~ degree, data = art,
        col = "lightgray",
        xlab = "Education",
        ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted price by artist education")
plot(log1p(art$group_show), art$log_price_2012,
     pch = 16, col = rgb(0, 0, 0, 0.1),
     xlab = "log(1 + number of group exhibitions)",
     ylab = "Log price (2012 USD)",
     main = "Inflation-adjusted price vs. exhibition history")
lines(lowess(log1p(art$group_show), art$log_price_2012),
      col = "red", lwd = 2)
year_median <- aggregate(log_price_2012 ~ year, data = art,
                         FUN = median, na.rm = TRUE)
plot(year_median$year, year_median$log_price_2012,
     type = "b", pch = 16,
     xlab = "Auction year",
     ylab = "Median log price (2012 USD)",
     main = "Inflation-adjusted auction prices over time")
abline(v = 2008.5, col = "red", lty = 2)
boxplot(log_price_2012 ~ factor(post_2008), data = art,
        names = c("2008 and earlier", "2009 onward"),

        col = "lightgray",
        xlab = "Auction period",
        ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted prices before and after 2008")
boxplot(log_price_2012 ~ tier, data = art,
        col = "lightgray",
        xlab = "Auction house tier",
        ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted price by auction house tier")
boxplot(log_price_2012 ~ country, data = art,
        las = 2, cex.axis = 0.8,
        col = "lightgray",
        xlab = "Auction country",
        ylab = "Log price (2012 USD)",
        main = "Inflation-adjusted price by auction country")
baseline <- lm(log_price_2012 ~ log_size + genre + age + year, data = art)
# test for a nonlinear size-price relationship
art$log_size_c <- art$log_size - mean(art$log_size, na.rm = TRUE)

quadratic_model <- lm(
  log_price_2012 ~ log_size_c + I(log_size_c^2) + genre + age + year,
  data = art
)

# test whether the quadratic term improves model fit
quadratic_test <- anova(baseline, quadratic_model)
quadratic_p <- quadratic_test[["Pr(>F)"]][2]
extended_vars <- c(
  "log_price_2012", "log_size", "genre", "age", "year",
  "gender", "tier", "country", "post_2008", "elite_award", "degree",
  "solo_show", "group_show", "public_inst", "private_inst", "fest_biennal"
)

count_vars <- c("solo_show", "group_show", "public_inst", "private_inst", "fest_biennal")

extended_data <- art[complete.cases(art[, extended_vars]), ]
extended_data$country[extended_data$country == "Japan"] <- "Others"
extended_data[paste0("log_", count_vars)] <- lapply(extended_data[count_vars], log1p)

market_model <- lm(
   log_price_2012 ~ log_size + genre + age + year + gender + tier + country + post_2008,
   data = extended_data
)
prestige_model <- update(
   market_model,

  . ~ . + elite_award + degree + log_solo_show + log_group_show +
    log_public_inst + log_private_inst + log_fest_biennal
)
interaction_model <- update(prestige_model, . ~ . + elite_award:post_2008)

h2_test <- anova(market_model, prestige_model)
h2_p <- h2_test[["Pr(>F)"]][2]

interaction_coef_table <- summary(interaction_model)$coefficients
rn <- rownames(interaction_coef_table)
interaction_term <- rn[grepl("elite_award", rn, fixed = TRUE) & grepl("post_2008", rn, fixed = TRUE)][1]

h3_row <- interaction_coef_table[interaction_term, ]
h3_p_one_sided <- pt(h3_row["t value"], df = interaction_model$df.residual, lower.tail = FALSE)
h3_ci <- confint(interaction_model)[interaction_term, ]
# estimate the size-by-genre interaction model and test H4
size_genre_model <- update(prestige_model, . ~ . + log_size:genre)
h4_test <- anova(prestige_model, size_genre_model)
h4_p <- h4_test[["Pr(>F)"]][2]
# H4 clustered joint test of size-by-genre interactions
cluster_vcov <- function(m) vcovCL(m, cluster = extended_data$artist_id)

# H2 with clustered standard errors
h2_robust <- waldtest(market_model, prestige_model, vcov = cluster_vcov, test = "F")

# H4 with standard errors clustered by reconstructed artist group
h4_robust <- waldtest(prestige_model, size_genre_model, vcov = cluster_vcov, test = "F")

# Interaction model with clustered standard errors
interaction_robust <- coeftest(interaction_model, vcov = cluster_vcov(interaction_model))

# Random intercept model
interaction_mixed <- lmer(update(formula(interaction_model), . ~ . + (1 | artist_id)),
                          data = extended_data)
mixed_coef <- summary(interaction_mixed)$coefficients
mixed_vc   <- as.data.frame(VarCorr(interaction_mixed))
icc <- mixed_vc$vcov[mixed_vc$grp == "artist_id"] / sum(mixed_vc$vcov)

# Artist fixed effects (one intercept per artist group), clustered standard errors
interaction_fe <- lm(update(formula(interaction_model), . ~ . + artist_id),
                     data = extended_data)

fe_coef <- coef(interaction_fe)
fe_vcov <- cluster_vcov(interaction_fe)

# H4 random intercept model
size_genre_mixed <- lmer(
  update(formula(size_genre_model), . ~ . + (1 | artist_id)),
  data = extended_data,
  REML = FALSE
)
size_genre_mixed_coef <- summary(size_genre_mixed)$coefficients

# H4 artist fixed effects
size_genre_fe <- lm(
  update(formula(size_genre_model), . ~ . + artist_id),
  data = extended_data
)
size_genre_fe_coef <- coef(size_genre_fe)
size_genre_fe_vcov <- cluster_vcov(size_genre_fe)

# H4 clustered standard errors
size_genre_robust <- coeftest(
  size_genre_model,
  vcov = cluster_vcov(size_genre_model)
)

# Three-period version of the interaction model
extended_data$period <- factor(
    ifelse(extended_data$year <= 2008, "2008 and earlier",
           ifelse(extended_data$year == 2009, "2009", "2010-2012")),
    levels = c("2008 and earlier", "2009", "2010-2012"))
period_model <- update(prestige_model, . ~ . - post_2008 + period + elite_award:period)
period_robust <- coeftest(period_model, vcov = cluster_vcov(period_model))
# Cluster bootstrap: resample artist groups, keep each group's sales together
set.seed(139)
B <- 500
boot_terms <- c("log_size", "elite_awardReceived", "log_public_inst", "post_2008",
                  interaction_term)
rows_by_group <- split(seq_len(nrow(extended_data)), droplevels(extended_data$artist_id))
boot_coefs <- t(replicate(B, {
    draw <- sample(names(rows_by_group), replace = TRUE)
    fit <- lm(formula(interaction_model), data = extended_data[unlist(rows_by_group[draw]), ])
    coef(fit)[boot_terms]
}))
boot_ci <- t(apply(boot_coefs, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE))

# H4 cluster bootstrap
h4_terms <- grep("log_size:genre|genre.*:log_size",
                 names(coef(size_genre_model)), value = TRUE)

h4_boot_coefs <- t(replicate(B, {
  draw <- sample(names(rows_by_group), replace = TRUE)
  fit <- lm(formula(size_genre_model),
            data = extended_data[unlist(rows_by_group[draw]), ])
  coef(fit)[h4_terms]
}))

h4_boot_ci <- t(apply(h4_boot_coefs, 2, quantile,
                      probs = c(0.025, 0.975), na.rm = TRUE))

cs <- summary(baseline)$coefficients
ci <- confint(baseline)

coef_tbl <- data.frame(
    Term       = c("Intercept", "log(size)", "Genre: Print", "Genre: Sculpture",
                    "Genre: Painting", "Genre: Other", "Artist age", "Auction year"),
    Estimate = round(cs[, 1], 4),
    Std.Error = round(cs[, 2], 4),
    t.value    = round(cs[, 3], 2),
    p.value    = fp(cs[, 4]),
    CI.low     = round(ci[, 1], 4),
    CI.high    = round(ci[, 2], 4)
)
knitr::kable(coef_tbl, format = "latex", booktabs = TRUE, linesep = "", row.names = FALSE,
                escape = FALSE,
                col.names = c("Term", "Estimate", "SE", "t", "p-value", "CI low", "CI high"))

# Same baseline model with nominal log price, for comparison
baseline_nominal <- lm(log_price ~ log_size + genre + age + year, data = art)

# One-sided p-value for H1: beta_log_size > 0

p_one <- pt(cs["log_size", "t value"],
            df = baseline$df.residual, lower.tail = FALSE)

par(mfrow = c(1, 2))

# residuals versus fitted values
plot(baseline, which = 1)

# normal Q-Q plot
plot(baseline, which = 2)

par(mfrow = c(1, 1))
h2_tbl <- data.frame(
    Model = c("Market", "Prestige"),
    Res.df = h2_test$Res.Df,
    RSS = round(h2_test$RSS, 1),
    Added.df = c("", h2_test$Df[2]),
    F = c("", round(h2_test$F[2], 2)),
    p.value = c("", fp(h2_p)),
    R2 = round(c(summary(market_model)$r.squared, summary(prestige_model)$r.squared), 3)
)
knitr::kable(h2_tbl, format = "latex", booktabs = TRUE, linesep = "",
                 col.names = c("Model", "Res. df", "RSS", "Added df", "F", "p-value", "$R^2$"),
                 escape = FALSE)
show_terms <- c("elite_awardReceived", "degreeNo degree", "degreeUndergrad",
                     "log_solo_show", "log_group_show", "log_public_inst",
                     "log_private_inst", "log_fest_biennal", "post_2008", interaction_term)
show_labels <- c("Elite award (received)", "Degree: no degree (vs. grad)",
                       "Degree: undergrad (vs. grad)", "log(1 + solo shows)",
                       "log(1 + group shows)", "log(1 + public acquisitions)",
                       "log(1 + private acquisitions)", "log(1 + festivals/biennials)",
                       "Post-2008", "Elite award x post-2008")
ext_ci <- confint(interaction_model)
ext_tbl <- data.frame(
    Term       = show_labels,
    Estimate = round(interaction_coef_table[show_terms, "Estimate"], 3),
    SE         = round(interaction_coef_table[show_terms, "Std. Error"], 3),
    CI.low     = round(ext_ci[show_terms, 1], 3),
    CI.high = round(ext_ci[show_terms, 2], 3),
    p.value = fp(interaction_coef_table[show_terms, "Pr(>|t|)"])
)
knitr::kable(ext_tbl, format = "latex", booktabs = TRUE, linesep = "", row.names = FALSE,
                 escape = FALSE,
                 col.names = c("Term", "Estimate", "SE", "CI low", "CI high", "p-value"))
h4_tbl <- data.frame(
    Model = c("Prestige", "Size x genre"),
    Res.df = h4_test$Res.Df,
    RSS = round(h4_test$RSS, 1),
    Added.df = c("", h4_test$Df[2]),
    F = c("", round(h4_test$F[2], 2)),
    p.value = c("", fp(h4_p)),

  R2 = round(c(summary(prestige_model)$r.squared, summary(size_genre_model)$r.squared), 3)
)
knitr::kable(h4_tbl, format = "latex", booktabs = TRUE, linesep = "",
             col.names = c("Model", "Res. df", "RSS", "Added df", "F", "p-value", "$R^2$"),
             escape = FALSE)
genre_levels <- levels(extended_data$genre)
size_grid <- seq(min(extended_data$log_size), max(extended_data$log_size), length.out = 100)
plot_grid <- expand.grid(log_size = size_grid, genre = genre_levels)
plot_grid$genre <- factor(plot_grid$genre, levels = genre_levels)
new_data <- extended_data[rep(1, nrow(plot_grid)), , drop = FALSE]
new_data$log_size <- plot_grid$log_size
new_data$genre <- plot_grid$genre
plot_grid$predicted <- predict(size_genre_model, newdata = new_data)

plot(range(plot_grid$log_size), range(plot_grid$predicted), type = "n",
       xlab = "Log artwork size", ylab = "Predicted log sale price",
       main = "Predicted size-price relationship by genre")
for (i in seq_along(genre_levels)) {
    g <- genre_levels[i]
    d <- plot_grid[plot_grid$genre == g, ]
    lines(d$log_size, d$predicted, col = i, lwd = 2)
}
legend("topleft", legend = genre_levels, col = seq_along(genre_levels),
         lty = 1, lwd = 2, bty = "n")
par(mfrow = c(1, 2))
plot(interaction_model, which = 1)
plot(interaction_model, which = 2)
par(mfrow = c(1, 1))
par(mfrow = c(1, 2))
plot(size_genre_model, which = 1)
plot(size_genre_model, which = 2)
par(mfrow = c(1, 1))
res_e <- resid(interaction_model)
fit_e <- fitted(interaction_model)
dec_e <- cut(fit_e, quantile(fit_e, 0:10 / 10), include.lowest = TRUE, labels = FALSE)
bin_mean_e <- tapply(res_e, dec_e, mean)
bin_sd_e     <- tapply(res_e, dec_e, sd)
bp_e <- bptest(interaction_model)

# Multicollinearity in the prestige model (before the interaction is added)
vif_p <- vif(prestige_model)
adj_vif <- vif_p[, "GVIF^(1/(2*Df))"]

# H4 diagnostic calculations

res_h4 <- resid(size_genre_model)
fit_h4 <- fitted(size_genre_model)
dec_h4 <- cut(fit_h4, quantile(fit_h4, 0:10 / 10),
              include.lowest = TRUE, labels = FALSE)
bin_sd_h4 <- tapply(res_h4, dec_h4, sd)
bp_h4 <- bptest(size_genre_model)

key_terms  <- c("log_size", "elite_awardReceived", "log_public_inst",
                "post_2008", interaction_term)
key_labels <- c("log(size)", "Elite award (received)",
                "log(1 + public acq.)", "Post-2008",
                "Elite award x post-2008")

ci_txt <- function(est, se) {
  if (is.na(est) || is.na(se)) return("not estimable")
  sprintf("%.3f [%.3f, %.3f]", est, est - 1.96 * se, est + 1.96 * se)
}

mixed_txt <- sapply(key_terms, function(k)
  ci_txt(mixed_coef[k, "Estimate"], mixed_coef[k, "Std. Error"]))

fe_txt <- sapply(key_terms, function(k)
  if (is.na(fe_coef[k])) "not estimable"
  else ci_txt(fe_coef[k], sqrt(fe_vcov[k, k])))

sens_tbl <- data.frame(
  Term = key_labels,
  OLS = sapply(key_terms, function(k)
    ci_txt(interaction_coef_table[k, 1], interaction_coef_table[k, 2])),
  Clustered = sapply(key_terms, function(k)
    ci_txt(interaction_robust[k, 1], interaction_robust[k, 2])),
  Mixed = mixed_txt,
  FE = fe_txt,
  Boot = sprintf("%.3f [%.3f, %.3f]", coef(interaction_model)[key_terms],
                  boot_ci[key_terms, 1], boot_ci[key_terms, 2])
)

# H4 interaction coefficient estimates
h4_labels <- paste("Size x", sub("log_size:genre", "", h4_terms))

h4_tbl <- data.frame(
  Term = h4_labels,
  OLS = sapply(h4_terms, function(k)
    ci_txt(coef(size_genre_model)[k],
           summary(size_genre_model)$coefficients[k, "Std. Error"])),
  Clustered = sapply(h4_terms, function(k)
    ci_txt(size_genre_robust[k, 1], size_genre_robust[k, 2])),

    Mixed = sapply(h4_terms, function(k)
      ci_txt(size_genre_mixed_coef[k, "Estimate"],
             size_genre_mixed_coef[k, "Std. Error"])),
    FE = sapply(h4_terms, function(k)
      if (is.na(size_genre_fe_coef[k])) "not estimable"
      else ci_txt(size_genre_fe_coef[k],
                  sqrt(size_genre_fe_vcov[k, k]))),
    Boot = sprintf("%.3f [%.3f, %.3f]",
                   coef(size_genre_model)[h4_terms],
                   h4_boot_ci[h4_terms, 1], h4_boot_ci[h4_terms, 2])
)

sens_tbl <- rbind(sens_tbl, h4_tbl)

cat("\\begingroup\\scriptsize\\setlength{\\tabcolsep}{3pt}\n")
print(knitr::kable(sens_tbl, format = "latex", booktabs = TRUE,
                   linesep = "", row.names = FALSE,
                   col.names = c("Term", "OLS", "OLS, clustered SE",
                                 "Random intercept", "Artist fixed effects",
                                 "Cluster bootstrap"),
                   align = "lccccc"))
cat("\\endgroup\n")

period_terms <- c("period2009", "period2010-2012",
                    grep("elite_awardReceived:period|period.*:elite_awardReceived",
                         rownames(period_robust), value = TRUE))
period_tbl <- data.frame(
   Term     = c("2009 (vs. 2008 and earlier)", "2010--2012 (vs. 2008 and earlier)",
                 "Elite award x 2009", "Elite award x 2010--2012"),
   Estimate = round(period_robust[period_terms, 1], 3),
   SE       = round(period_robust[period_terms, 2], 3),
   Pct      = pct(period_robust[period_terms, 1]),
   p.value = fp(period_robust[period_terms, 4])
)
knitr::kable(period_tbl, format = "latex", booktabs = TRUE, linesep = "", row.names = FALSE,
              escape = FALSE, col.names = c("Term", "Estimate", "SE", "\\% change", "p-value"))

dev.off()
