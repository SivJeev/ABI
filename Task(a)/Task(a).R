# =============================================================================
# CIS6008 WRIT1 - TASK A (FINAL SCRIPT)
# HOTEL REVENUE ASSOCIATION + REGRESSION MODEL (SRI LANKA)
# Outputs: Data checks, Descriptives, Normality, Correlation, SLR, MLR, Diagnostics,
#          Multicollinearity (VIF), Model selection (AIC/BIC), Robust SE
# =============================================================================

rm(list = ls())
str(HOTELS_2025)
df <- HOTELS_2025

predictors <- c("RoomsAvailable","OccupancyRate","ADR","MarketingSpend",
                "StaffCount","HotelQualityRank","GuestSatisfactionScore","LoyaltyMembers")

cat(strrep("=", 80), "\n")
cat("TASK A: HOTEL REVENUE ASSOCIATION + REGRESSION MODEL\n")
cat(strrep("=", 80), "\n\n")

# =============================================================================
# 1) DATA CHECKS
# =============================================================================
cat(strrep("=", 80), "\n")
cat("1) DATA STRUCTURE AND QUALITY CHECKS\n")
cat(strrep("=", 80), "\n\n")

cat("Dataset structure:\n")
print(str(df))
cat("\nClass of variables:\n")
print(sapply(df, class))

cat("\nMissing values per column:\n")
print(colSums(is.na(df)))

# =============================================================================
# 2) DESCRIPTIVE STATISTICS
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("2) DESCRIPTIVE STATISTICS\n")
cat(strrep("=", 80), "\n\n")

num <- df[sapply(df, is.numeric)]
desc <- data.frame(
  Variable = names(num),
  Mean   = sapply(num, mean, na.rm=TRUE),
  Median = sapply(num, median, na.rm=TRUE),
  SD     = sapply(num, sd, na.rm=TRUE),
  row.names = NULL
)
print(desc)

# Optional (Nice visual): Mean Revenue by HotelQualityRank
cat("\nMean Revenue by HotelQualityRank (bar chart):\n")
barplot(tapply(df$Revenue, df$HotelQualityRank, mean, na.rm=TRUE),
        main="Mean Revenue by Hotel Quality Rank",
        xlab="HotelQualityRank",
        ylab="Mean Revenue")

# =============================================================================
# 3) NORMALITY TESTING (Revenue only + Residuals later)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("3) NORMALITY TESTING (Shapiro-Wilk)\n")
cat(strrep("=", 80), "\n\n")

cat("HYPOTHESES:\n")
cat("H0: Variable is normally distributed\n")
cat("H1: Variable is NOT normally distributed\n")
cat("Decision: Reject H0 if p-value < 0.05\n\n")

cat("Revenue distribution plots:\n")
hist(df$Revenue, main="Revenue Histogram", xlab="Revenue", breaks=30)
qqnorm(df$Revenue, main="QQ Plot: Revenue"); qqline(df$Revenue, col="red", lwd=2)

rev_norm <- shapiro.test(df$Revenue)
cat("\nShapiro-Wilk Test (Revenue):\n")
print(rev_norm)

# Choose correlation method based on Revenue normality
corr_method <- ifelse(rev_norm$p.value < 0.05, "spearman", "pearson")
cat("\nChosen correlation method:", corr_method, "\n")

# =============================================================================
# 4) CORRELATION TESTS (Revenue vs all predictors) + Scatterplots
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("4) CORRELATION ANALYSIS (Revenue vs Predictors)\n")
cat(strrep("=", 80), "\n\n")

cat("HYPOTHESES:\n")
cat("H0: rho = 0 (No association between Revenue and predictor)\n")
cat("H1: rho ≠ 0 (Significant association exists)\n")
cat("Decision: Reject H0 if p-value < 0.05\n\n")

corr_tests <- do.call(rbind, lapply(predictors, function(v){
  test <- cor.test(df$Revenue, df[[v]], method=corr_method, exact=FALSE)
  data.frame(
    Method = corr_method,
    Predictor = v,
    Correlation = unname(test$estimate),
    p_value = test$p.value
  )
}))
rownames(corr_tests) <- NULL
print(corr_tests)

cat("\nScatterplots (Revenue vs predictors):\n")
par(mfrow=c(2,4))
for(v in predictors){
  plot(df[[v]], df$Revenue,
       xlab=v, ylab="Revenue",
       main=paste("Revenue vs", v),
       pch=19, col=rgb(0,0,1,0.3))
}
par(mfrow=c(1,1))



# =============================================================================
# 4B) CORRELATION HEATMAP (Optional Visual for Report)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("4B) CORRELATION HEATMAP\n")
cat(strrep("=", 80), "\n\n")

# numeric variables only
num <- df[sapply(df, is.numeric)]

# correlation matrix based on chosen method (spearman/pearson)
cor_mat <- cor(num, use="complete.obs", method=corr_method)

# install/load corrplot
if(!requireNamespace("corrplot", quietly=TRUE)) install.packages("corrplot")

# Heatmap with coefficients
corrplot::corrplot(cor_mat,
                   method="color",
                   type="upper",
                   addCoef.col="black",
                   number.cex=0.7,
                   tl.col="black",
                   tl.cex=0.8,
                   title=paste(toupper(corr_method), "Correlation Heatmap"),
                   mar=c(0,0,2,0))


# =============================================================================
# 5) SIMPLE LINEAR REGRESSION (SLR) - all predictors (summary table)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("5) SIMPLE LINEAR REGRESSION (SLR)\n")
cat(strrep("=", 80), "\n\n")

cat("HYPOTHESES:\n")
cat("H0: β1 = 0 (predictor has no linear effect on Revenue)\n")
cat("H1: β1 ≠ 0 (predictor significantly affects Revenue)\n")
cat("Decision: Reject H0 if p-value < 0.05\n\n")

slr_summary <- do.call(rbind, lapply(predictors, function(v){
  m <- lm(as.formula(paste("Revenue ~", v)), data=df)
  s <- summary(m)
  data.frame(
    Predictor = v,
    Intercept = s$coefficients[1,1],
    Slope     = s$coefficients[2,1],
    p_value   = s$coefficients[2,4],
    R2        = s$r.squared
  )
}))
rownames(slr_summary) <- NULL
print(slr_summary[order(-slr_summary$R2), ])  # show strongest first

# =============================================================================
# 6) MULTIPLE LINEAR REGRESSION (MLR): m2 (full) vs m2b (remove StaffCount)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("6) MULTIPLE LINEAR REGRESSION (MLR)\n")
cat(strrep("=", 80), "\n\n")

cat("HYPOTHESES:\n")
cat("H0: βj = 0 (predictor j has no effect controlling others)\n")
cat("H1: βj ≠ 0 (predictor j significant controlling others)\n")
cat("Overall H0: all β = 0 (model not useful)\n")
cat("Overall H1: at least one β ≠ 0 (model significant)\n\n")

m2 <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + MarketingSpend +
           StaffCount + HotelQualityRank + GuestSatisfactionScore + LoyaltyMembers,
         data=df)

m2b <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + MarketingSpend +
            HotelQualityRank + GuestSatisfactionScore + LoyaltyMembers,
          data=df)

cat("MODEL m2 (with StaffCount):\n")
print(summary(m2))

cat("\nMODEL m2b (StaffCount removed):\n")
print(summary(m2b))

# =============================================================================
# 7) MULTICOLLINEARITY (VIF) + MODEL SELECTION (AIC/BIC)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("7) VIF (Multicollinearity) + Model Selection\n")
cat(strrep("=", 80), "\n\n")

vif_calc <- function(model){
  X <- model.matrix(model)[, -1, drop=FALSE]
  v <- sapply(seq_len(ncol(X)), function(i){
    y <- X[, i]; x <- X[, -i, drop=FALSE]
    r2 <- summary(lm(y ~ x))$r.squared
    1/(1-r2)
  })
  names(v) <- colnames(X)
  v
}

cat("VIF Interpretation:\n")
cat("VIF < 5 (Low), 5-10 (Moderate), >10 (High multicollinearity)\n\n")

cat("VIF for m2:\n")
print(round(vif_calc(m2), 3))

cat("\nVIF for m2b:\n")
print(round(vif_calc(m2b), 3))

compare <- data.frame(
  Model = c("m2 (with StaffCount)", "m2b (StaffCount removed)"),
  R2    = c(summary(m2)$r.squared,  summary(m2b)$r.squared),
  AdjR2 = c(summary(m2)$adj.r.squared, summary(m2b)$adj.r.squared),
  AIC   = c(AIC(m2), AIC(m2b)),
  BIC   = c(BIC(m2), BIC(m2b))
)
cat("\nModel comparison (prefer lower AIC/BIC):\n")
print(compare)

cat("\nFINAL MODEL USED FOR INTERPRETATION: m2b\n")

# =============================================================================
# 8) DIAGNOSTICS (Final model m2b) + Robust SE (Recommended)
# =============================================================================
cat("\n", strrep("=", 80), "\n", sep="")
cat("8) DIAGNOSTICS (Final Model m2b)\n")
cat(strrep("=", 80), "\n\n")

cat("ASSUMPTIONS:\n")
cat("1) Linearity: Residuals vs Fitted random around 0\n")
cat("2) Normality: Residual QQ + Shapiro p>0.05\n")
cat("3) Homoscedasticity: BP test p>0.05\n\n")

# Residuals vs Fitted
plot(fitted(m2b), residuals(m2b),
     xlab="Fitted values", ylab="Residuals",
     main="Residuals vs Fitted (m2b)",
     pch=19, col=rgb(0,0,1,0.3))
abline(h=0, lty=2, col="red", lwd=2)

# Residual QQ plot + Shapiro
qqnorm(residuals(m2b), main="QQ Plot: Residuals (m2b)")
qqline(residuals(m2b), col="red", lwd=2)

cat("\nShapiro-Wilk Test (Residuals):\n")
print(shapiro.test(residuals(m2b)))

# Breusch-Pagan
if(!requireNamespace("lmtest", quietly=TRUE)) install.packages("lmtest")
cat("\nBreusch-Pagan Test:\n")
print(lmtest::bptest(m2b))

# Robust Standard Errors (HC1) - recommended when heteroscedasticity detected
if(!requireNamespace("sandwich", quietly=TRUE)) install.packages("sandwich")
cat("\nRobust SE (HC1) Coefficient Test (Recommended):\n")
print(lmtest::coeftest(m2b, vcov = sandwich::vcovHC(m2b, type="HC1")))

cat("\n", strrep("=", 80), "\n", sep="")
cat("TASK A FINAL SCRIPT COMPLETE\n")
cat(strrep("=", 80), "\n")
