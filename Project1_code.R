
setwd("C:/Users/regmin/OneDrive - University of Wisconsin-Whitewater/Desktop/Econ350")
# 01_load_clean.R

#install.packages("haven"); install.packages("Hmisc")
#install.packages("lmtest"); install.packages("ggplot2")
library(haven); library(Hmisc); 
library(lmtest); library(ggplot2)

atlas <- read_dta("atlas.dta")
milwaukee <- subset(atlas, state == 55 & county == 079)  # Change FIPS as needed

# Example FIPS: New Jersey, Essex County, Verona
state_fips <- 34
county_fips <- 013
tract_fips <- 021000

# ---------------------------
# Q1: Figure 1: Download from Opportunity Atlas website manually
# ---------------------------

# ---------------------------
# Q2: Upward mobility comparisons
# ---------------------------
home_tract <- subset(atlas, state == state_fips & county == county_fips & tract == tract_fips)
home_kfr <- home_tract$kfr_pooled_p25

state_avg <- wtd.mean(subset(atlas, state == state_fips)$kfr_pooled_p25,
                      weights=subset(atlas, state == state_fips)$count_pooled, na.rm=TRUE)

us_avg <- wtd.mean(atlas$kfr_pooled_p25, weights=atlas$count_pooled, na.rm=TRUE)

cat("Tract:", home_kfr, "State:", state_avg, "US:", us_avg, "\n")

# Q3: Weighted SD of upward mobility
# ---------------------------
## Standard deviation typically treats all values equally. But in your Opportunity Atlas data, 
#each Census tract has a different number of children (count_pooled), so you want to weight 
#each observation accordingly when calculating how variable upward mobility is.
#I would not worry too much about it. 
weighted_sd <- function(x, w) {
  idx <- !is.na(x) & !is.na(w)
  x <- x[idx]; w <- w[idx]
  mu <- sum(w * x) / sum(w)
  sqrt(sum(w * (x - mu)^2) / sum(w))
}

county_data <- subset(atlas, state == state_fips & county == county_fips)
county_sd <- weighted_sd(county_data$kfr_pooled_p25, county_data$count_pooled)
state_sd <- weighted_sd(subset(atlas, state == state_fips)$kfr_pooled_p25,
                        subset(atlas, state == state_fips)$count_pooled)
us_sd <- weighted_sd(atlas$kfr_pooled_p25, atlas$count_pooled)

cat("County SD:", county_sd, "State SD:", state_sd, "US SD:", us_sd, "\n")

# ---------------------------
# Q4: Downward mobility - Repeat for kfr_pooled_p75 and _p100
# ---------------------------

home_tract <- subset(atlas, state == state_fips & county == county_fips & tract == tract_fips)
home_kfr <- home_tract$kfr_pooled_p75

state_avg <- wtd.mean(subset(atlas, state == state_fips)$kfr_pooled_p75,
                      weights=subset(atlas, state == state_fips)$count_pooled, na.rm=TRUE)

us_avg <- wtd.mean(atlas$kfr_pooled_p75, weights=atlas$count_pooled, na.rm=TRUE)

cat("Tract:", home_kfr, "State:", state_avg, "US:", us_avg, "\n")


county_sd_p75 <- weighted_sd(county_data$kfr_pooled_p75, county_data$count_pooled)
state_sd_p75 <- weighted_sd(subset(atlas, state == state_fips)$kfr_pooled_p75,
                            subset(atlas, state == state_fips)$count_pooled)
us_sd_p75 <- weighted_sd(atlas$kfr_pooled_p75, atlas$count_pooled)
cat("County SD:", county_sd_p75, "State SD:", state_sd_p75, "US SD:", us_sd_p75, "\n")

# ---------------------------
# Q5: Regression 25th vs 75th percentile
# ---------------------------
mod1 <- lm(kfr_pooled_p75 ~ kfr_pooled_p25, data = county_data)
coeftest(mod1, vcov = vcovHC(mod1, type="HC1"))

# Scatterplot
ggplot(county_data, aes(x = kfr_pooled_p25, y = kfr_pooled_p75)) +
  geom_point() + geom_smooth(method = "lm") +
  ggtitle("Upward vs Downward Mobility in Home County")
ggsave("scatter_mobility.png")

# ---------------------------
# Q6: Compare by race
# ---------------------------
cor(atlas$kfr_white_p25, atlas$kfr_black_p25, use="complete.obs")

# ---------------------------
# Q7: Covariates: Correlation with upward mobility
# ---------------------------
x <- county_data$job_density_2013
y <- county_data$kfr_pooled_p25
mod2 <- lm(y ~ x)
summary(mod2)
coeftest(mod2, vcov = vcovHC(mod2, type="HC1"))

# ---------------------------
# Q8: Your hypothesis — e.g., single parenthood share
# ---------------------------
x2 <- county_data$singleparent_share2010
mod3 <- lm(y ~ x2)
summary(mod3)
coeftest(mod3, vcov = vcovHC(mod3, type="HC1"))

