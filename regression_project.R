#regression project 59u 

#libraries
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(tidyverse)
library(readr)
library(janitor)
library(car)
library(lmtest)

install.packages(c("lmtest", "sandwich"))
library(lmtest)
library(sandwich)


#data

df <- read_excel("final_data.xlsx", sheet = 1, skip = 1)

glimpse(df)
View(df)


dim(df)          # 966 rows, 71 columns
names(df)[1:71]  #column names
anyDuplicated(names(df))  # duplicate column names? nevertheless we need to standardize

all(df$`İLÇE ADI` == df$`BELEDİYE ADI`, na.rm = TRUE) #TRUE, so İLÇE ADI and BELEDİYE ADI are the same category; i am going to drop BELEDİYE ADI

df <- df |> select(-any_of(c("BELEDİYE ADI", "mahalle_adi")))

dim(df)          # 966 rows, 69 columns
names(df)[1:69]

all(df$`İL ADI` == df$`il_adi`, na.rm = TRUE) #true
all(df$`İL KAYIT NO` == df$`il_kayit_no`, na.rm = TRUE) #true

df <- df |> select(-any_of(c("MAHALLENİN BAĞLI OLDUĞU BELEDİYENİN NİTELİĞİ", "il_kayit_no", "il_adi" )))

dim(df) #66 columns
names(df)[1:66]

all(df$`İLÇE KAYIT NO` == df$`ilce_kayit_no`, na.rm = TRUE) #true

all(df$`MAHALLE ADI` == df$`MAHALLEADI`, na.rm = TRUE) #true


all(df$`İLÇE ADI` == df$`ilce_adi`, na.rm = TRUE) #true

df <- df |> select(-any_of(c("ilce_kayit_no", "MAHALLEADI", "ilce_adi", "belediye_adi", "belediye_kayit_no", "ilce_ad", "mahalle_ad" )))

dim(df) #59columns
names(df)[1:59]
View(df)


df |> count("İLÇE ADI", "MAHALLE ADI", sort = TRUE) |> filter(n > 1) |> head(20)


df_raw <- df

df_clean <- janitor::clean_names(df)

# clenaing names of the columns and confirm,ng that only names changed
identical(df_raw, df_clean)           # will be FALSE because names differ
identical(unname(df_raw), unname(df_clean))  # should be TRUE (data identical)

all.equal(df_raw[[1]], df_clean[[1]])
all.equal(df_raw[[10]], df_clean[[10]])

View(df_clean)

df_clean |> 
  count(ilce_adi, mahalle_adi, sort = TRUE) |> 
  filter(n > 1) |> 
  head(20)  #output means: there are 6 rows where BOTH ilce_adi and mahalle_adi are NA, so they form a duplicate group (NA, NA) with count 6.

df_clean |>
  dplyr::filter(is.na(ilce_adi) | is.na(mahalle_adi)) |>
  dplyr::select(ilce_adi, mahalle_adi, dplyr::everything()) #six neighboorhoods are NA

df <- df_clean
rm(df_clean)

df <- df |> dplyr::filter(!is.na(ilce_adi), !is.na(mahalle_adi))

View(df)

df |> 
  count(ilce_adi, mahalle_adi, sort = TRUE) |> 
  filter(n > 1) |> 
  head(20)


colMeans(is.na(df)) |> sort(decreasing = TRUE) |> head(15)

summary(df$weighted_google_rating)
summary(df$population_density)
summary(df$park_m2_per_capita)

#our key variables are currently character, not numeric. That means weighted_google_rating,
#population_density, park_m2_per_capita are stored as text, so we cannot model them properly yet (lm will treat them weirdly or fail).

str(df)

num_cols <- c(
  "x2024_nufusu",
  "mahalle_alan_km2",
  "population_density",
  "child_share",
  "elderly_share",
  "edu_ratio",
  "park_m2",
  "park_m2_per_capita",
  "park_count",
  "total_reviews",
  "weighted_google_rating",
  "weighted_sentiment_score",
  "weighted_safety_score",
  "weighted_maintenance_score",
  "weighted_amenities_score",
  "weighted_crowding_score",
  "weighted_greenery_score"
)

df <- df |> mutate(across(any_of(num_cols), parse_number))

df <- df |> mutate(across(any_of(num_cols), ~ if (is.character(.x)) na_if(.x, "-") else .x))

df <- df |>
  mutate(across(any_of(num_cols), ~ as.character(.x))) |>
  mutate(across(any_of(num_cols), ~ na_if(.x, "-"))) |>
  mutate(across(any_of(num_cols), parse_number))

sapply(df[num_cols], class)        # should be numeric
df |> slice(c(470, 634, 635)) |> select(any_of(num_cols))  # should show NA where "-" was

View(df)

#Seeing how much missingness we have in model variables

colMeans(is.na(df[num_cols])) |> sort(decreasing = TRUE)

#According to this:
#about 49.17% of rows are missing safety score (weighted_safety_score).
#about 36.35% missing rating (weighted_safety_score).
#park_count = 0.303125 and total_reviews = 0.303125, about 30.31% missing.

df |>
  summarise(
    n_total = n(),
    n_park_m2_na = sum(is.na(park_m2)),
    n_park_m2_zero = sum(!is.na(park_m2) & park_m2 == 0),
    n_park_m2_zero_or_na = sum(is.na(park_m2) | park_m2 == 0)
  ) #12 neighborhoods with with NA park_m2 and 239 neighborhoods with 0 m2: total neighborhoods with no park data = 251


#Since the outcome variable is park rating/sentiment, neighborhoods without any parks (park_m2 = 0 or missing) cannot generate meaningful values of
#the dependent variable. We therefore restrict the regression sample to neighborhoods with at least one park, ensuring that the model explains variation in
#satisfaction where a park actually exists.




df_model <- df |>
  filter(!is.na(park_m2), park_m2 > 0)


dim(df_model) #709 rows, 59 columns
View(df_model)

#however, there are still rows where weighted_google_rating is NA 
#for an OLS model where weighted_google_rating is the dependent variable, we must drop rows where it’s NA; after all, lm() can’t estimate Y when Y is missing.

df_model <- df |>
  filter(!is.na(park_m2), park_m2 > 0) |>
  filter(!is.na(weighted_google_rating))

dim(df_model) #579 rows, 59 columns
View(df_model)

total_pop <- sum(df_model$x2024_nufusu)
print(total_pop) #12,621,299

total_pop_raw <- sum(df$x2024_nufusu)
print(total_pop_raw) #15,701,374     # so from the cleaning/tidyining process we only lost 3m pop from the 15m pop of the city's total pop; not a critical loss




age_cols <- c(
  "x0_4","x5_9","x10_14","x15_19","x20_24","x25_29","x30_34","x35_39",
  "x40_44","x45_49","x50_54","x55_59","x60_64","x65",
  "child_share_yas","elderly_share_yas"
)

df_model <- df_model %>%
  mutate(across(any_of(age_cols), ~ parse_number(as.character(.x))))





#####testing sample models!!! these are not actual models, the models are at the bottom!!!!!
#building sample models

m_big <- lm(
  weighted_google_rating ~ park_m2 + park_m2_per_capita + edu_ratio + population_density +
    weighted_sentiment_score + weighted_safety_score + weighted_maintenance_score +
    weighted_amenities_score + weighted_crowding_score + weighted_greenery_score,
  data = df_model)


vif(m_big)


m_vif1 <- lm(
  weighted_google_rating ~ park_m2 + park_m2_per_capita + edu_ratio + population_density,
  data = df_model)
vif(m_vif1)


m_vif2 <- lm(
  weighted_google_rating ~ park_m2 + park_m2_per_capita + edu_ratio + population_density +
    weighted_safety_score + weighted_maintenance_score + weighted_amenities_score,
  data = df_model)
vif(m_vif2)

View(df_model)




#model1

m1 <- lm(weighted_google_rating ~ park_m2 + park_m2_per_capita + edu_ratio + population_density,
         data = df_model)
summary(m1) 

#Coefficients:
#                      Estimate   Std.Error   t value    Pr(>|t|)    
#(Intercept)           4.122e+00  2.624e-02   157.099    < 2e-16 ***
#park_m2               1.841e-07  1.153e-07   1.597      0.11092    
#park_m2_per_capita    2.283e-03  8.201e-04   2.783      0.00556 ** 
#edu_ratio             1.255e-01  1.954e-02   6.423      2.80e-10 ***
#population_density   -5.480e-06  7.258e-07  -7.550      1.72e-13 ***



#park_m2 is insignificant at 0.05 level while other independent variables are signficant

#Why this happens: total park area is a “scale” measure and
#often overlaps conceptually with district size / density effects. In our model, per-capita access seems to be the more relevant quantity.

#park_m2_per_capita (park per person)
#Estimate: +0.002283 meaning that effect is +0.0023 rating points per 1 unit of park_m2_per_capita.
#If park_m2_per_capita is literally m2 per person, then:

#+10 m²/person → +0.0228 rating points (small but real)
#+50 m²/person → +0.114 rating points (noticeable)


#edu_ratio
#Estimate: +0.1255
#Meaning that higher education ratio is strongly associated with higher park ratings.

#population_density
#Estimate: −5.48e-06
#Meaning that denser neighborhoods tend to have lower average park ratings

#R2 = 0.220 (Adjusted 0.2146)
#our Model I explains about 22% of the variation in neighborhood ratings.
#That’s not bad for social/urban observational data.
#It also implies most variation is still unexplained, which is exactly where our Model II “perception layer” is supposed to help.

#F-statistic p < 2.2e-16
#The model as a whole is strongly significant: at least one predictor matters (and indeed several do).

#Residual standard error = 0.2907
#A typical prediction error is about 0.29 rating points


#m1_2

m1_2 <- lm(weighted_google_rating ~ park_m2 + park_m2_per_capita + edu_ratio + child_share_yas + elderly_share_yas + population_density,
         data = df_model)
vif(m1_2) #no multicollinearity

summary(m1_2)


#Coefficients:
#                    Estimate   Std. Error  t value  Pr(>|t|)    
#(Intercept)         4.116e+00  2.631e-02   156.410  < 2e-16 ***
#park_m2             2.028e-07  1.148e-07   1.766    0.07791 .  
#park_m2_per_capita  2.242e-03  8.161e-04   2.748    0.00619 ** 
#edu_ratio           1.268e-01  1.944e-02   6.523    1.53e-10 ***
#child_share_yas    -1.496e-03  8.616e-04  -1.736    0.08306 .  
#elderly_share_yas   4.658e-04  6.490e-04   0.718    0.47320    
#population_density -5.334e-06  7.242e-07  -7.365    6.25e-13 ***


#again park_m2 is insignificant, moreover child_share or elderly_share are also insignficant
# further, adding these age variables did not change R2 much
#m1's R2: 0.22 ; m1_2's R2 0.224

#We are going to drop these insignificant variables, but we can think this model as the baseline


#m1_3
m1_3 <- lm(weighted_google_rating ~ park_m2_per_capita + edu_ratio + population_density,
                   data = df_model)

vif(m1_3) #no problem at vif test, so no multicollinearity

summary(m1_3)

#Residuals:
#  Min       1Q   Median       3Q      Max 
#-1.70507 -0.14438  0.00018  0.15994  1.21955 

#Coefficients:
#                       Estimate   Std.Error   t value   Pr(>|t|)    
#(Intercept)            4.128e+00  2.600e-02   158.722   < 2e-16 ***
#  park_m2_per_capita   2.682e-03  7.820e-04   3.429    0.000648 ***
#  edu_ratio            1.278e-01  1.952e-02   6.550    1.28e-10 ***
#  population_density  -5.547e-06  7.256e-07  -7.644    8.88e-14 ***

#Residual standard error: 0.2911 on 575 degrees of freedom
#Multiple R-squared:  0.2166,	Adjusted R-squared:  0.2125 
#F-statistic:    53 on 3 and 575 DF,  p-value: < 2.2e-16


summary(df_model$park_m2_per_capita)

summary(df_model$population_density)

#park_m2_per_capita
#Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
#0.0092   0.3364   0.9052   4.1217   2.6586 293.4814 

#Meaning that: Most neighborhoods are between 0.3–2.6 m2 per person, there are extreme outliers (up to 293 m2 per person),
#So when our model says: park_m2_per_capita coef = 0.00268, this means: +1 m2 per person -> +0.0027 in rating
#But realistic change is: from median (0.9) to 3rd quartile (2.66) = +1.75 -> +0.0047. From low to high-access areas could matter, but not dramatically

#population_density
#Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
#9.59  6085.37 16406.83 20574.91 30539.70 80548.32 

#typical neighborhoods: 6k–30k people/km2; very dense tail (up to 80k)
#our model coefficient: population_density coef = -5.547e-06
#That looks tiny, but scale matters: +10,000 people/km2 -> -5.55e-06 × 10,000 = -0.055 rating points
#From low-density (6k) to high-density (30k):  24k × -5.55e-06 = -0.13 rating points

#So density has a substantively meaningful negative effect.










#model2 (model1 + perception layers)

m2 <- lm(weighted_google_rating ~ park_m2_per_capita + edu_ratio + population_density +
           weighted_sentiment_score + weighted_safety_score + weighted_maintenance_score +
           weighted_amenities_score + weighted_crowding_score + weighted_greenery_score,
         data = df_model)

vif(m2) #no multicollinearity
summary(m2)

##############continue to build actual models


#we plot our explanatory variables with our response variable  (in order to check for linearity)
plot1 <- ggplot(df_model, aes(x = park_m2_per_capita, y = weighted_google_rating )) + geom_point() +
  labs(title = "Scatterplot: per capita park vs rating",
       x = "per capita park",
       y = "rating)") + geom_smooth(method = 'lm', se = FALSE)
plot1 # X is extremely right-skewed (most values near 0, a few huge outliers up to ~300). Linear regression assumes a roughly linear, well-spread relationship.
#Right now: A few extreme neighborhoods dominate the slope. Most data are crushed near zero -> poor leverage and unstable estimates. so we need to log this variable

plot1.2 <- ggplot(df_model, aes(x = log(park_m2_per_capita), y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot1.2 #The x-axis is now spread out (no “all points stuck at 0” problem), the relationship looks roughly linear with a clear positive slope, outliers are no longer dominating the fit as much.
#however, our x-axis shows negative values (e.g., -3), 
#which means our usage of log(park_m2_per_capita) without +1, and since park_m2_per_capita < 1 for most neighborhoods, logs become negative.

plot1.3 <- ggplot(df_model, aes(x = log1p(park_m2_per_capita), y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot1.3 #this looks better, #After using log1p(park_m2_per_capita), the x-axis now starts at 0 (because log1p(0) = 0), so we are no longer risking -Inf values.
#The fitted line is clearly upward sloping which means neighborhoods with more park area per person tend to have higher average Google ratings.
#The relationship looks closer to linear than the raw scale


plot2 <- ggplot(df_model, aes(x = park_m2, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot2 # same problem with plot1, 

plot2.1 <- ggplot(df_model, aes(x = log(park_m2), y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot2.1 #bigger total park area in the neighborhood (park_m2) is associated with slightly higher weighted_google_rating, but the relationship isn’t very strong.
# bigger total park area in the neighborhood (park_m2) is associated with slightly higher weighted_google_rating, but the relationship isn’t very strong.
#Using log is appropriate because park area is usually very right-skewed (a few huge neighborhoods / parks).
# no need for log1p transformation


plot3 <- ggplot(df_model, aes(x = edu_ratio, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot3
#There’s a clear positive association: as edu_ratio increases, weighted_google_rating tends to increase.
#However, it should be noted that the x-distribution is very left-heavy (lots of neighborhoods with low edu_ratio, few with high). That means:
#the line on the far right is based on fewer data points -> more uncertainty there.



#edu_ratio is almost certainly acting as a socioeconomic-status proxy (education ↔ income, neighborhood services,
#safety, maintenance, review culture, etc.). So higher-SES neighborhoods tend to have higher average ratings (or parks that are better maintained / perceived as better).

plot4<- ggplot(df_model, aes(x = child_share_yas, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)


plot5 <- ggplot(df_model, aes(x = elderly_share_yas, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)

plot6 <- ggplot(df_model, aes(x = population_density, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot6


plot7 <- ggplot(df_model, aes(x = weighted_sentiment_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot7


str(df_model)

plot8 <- ggplot(df_model, aes(x = weighted_safety_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot8




plot9 <- ggplot(df_model, aes(x = weighted_maintenance_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot9




plot10 <- ggplot(df_model, aes(x = weighted_amenities_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot10



plot11 <- ggplot(df_model, aes(x = weighted_crowding_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot11


plot12 <- ggplot(df_model, aes(x = weighted_greenery_score, y = weighted_google_rating)) + geom_point() + 
  geom_smooth(method = 'lm', se = FALSE)
plot12





m2 <-  lm(weighted_google_rating ~ log1p(park_m2_per_capita) + edu_ratio + population_density + weighted_sentiment_score + weighted_safety_score + weighted_maintenance_score
          + weighted_amenities_score + weighted_crowding_score + weighted_greenery_score,
          data = df_model)

summary(m2) #insginficant variables are dropped in the second version of this model





###Model 1
m1_4 <- lm(weighted_google_rating ~ log1p(park_m2_per_capita) + edu_ratio + population_density,
           data = df_model)

bptest(m1_4)
#BP = 6.3259, df = 3, p-value = 0.09679
#p = 0.0968 > 0.05 → Fail to reject H₀, at 5 percent significance level
#No strong evidence of heteroskedasticity
#At 10% significance level:
#p = 0.0968 < 0.10 → Reject H₀
#Weak evidence of heteroskedasticity
#Not clearly heteroskedastic at conventional 5% level. But shows some signs of variance depending on regressors
#meaning that OLS coefficients are still unbiased, but standard errors may be slightly unreliable

coeftest(m1_4, vcov = vcovHC(m1_4, type = "HC1"))


plot(m2_2)

#residuals vs fitted:

#Overall shape: Points are roughly centered around 0 on the y-axis, No strong curve or U-shape, The red smoothing line is almost flat.
#our linear functional form is basically fine. No strong evidence that we need a nonlinear transformation beyond what we already did (like log1p).

#Spread of residuals: Vertical spread looks fairly similar across fitted values, No clear “funnel” shape (widening or narrowing).
#Variance is mostly stable. This matches our Breusch–Pagan result: Not significant at 5%, borderline at 10%. Visually, heteroskedasticity is weak at most.

#thusThe residuals-versus-fitted plot shows no strong curvature and only mild variation in spread,
#suggesting that the linear specification is appropriate and that heteroskedasticity, if present, is weak and not severe.

#Q-Q Residuals:
#Most points in the center lie very close to the line. Tails have slight deviations. However, deviations are mild, shows no extreme S-shape or strong curvature
#thus, Normality assumption is largely satisfied. The Q–Q plot indicates that residuals closely follow the normal distribution in the center, with only mild deviations in the tails,
#suggesting that the normality assumption is reasonably satisfied for inference

#Scale-Location:
#The scale–location plot shows largely constant spread of residuals across fitted values,
#with only mild deviation at the upper range, indicating no serious heteroskedasticity

#residulas vs leverage:
#Most observations have very low leverage (< 0.03), A few points around 0.05–0.06 leverage (e.g., labeled 127), A few large residuals (e.g., 346), but with low leverage
#No point clearly crossing Cook’s distance lines
#The residuals-versus-leverage plot shows that most observations have low leverage and none exceed conventional Cook’s distance thresholds,
#indicating no single case exerts undue influence on the regression estimates

summary(m1_4)







###Model 2
m2_2 <-lm(weighted_google_rating ~ log1p(park_m2_per_capita) + edu_ratio + population_density + weighted_sentiment_score + weighted_crowding_score + weighted_greenery_score,
          data = df_model)


summary(m2_2)

bptest(m2_2)
#BP = 15.071, df = 6, p-value = 0.01971
#The Breusch–Pagan test rejects the null of homoskedasticity for Model 2 (BP = 15.07, p = 0.020),
#indicating significant heteroskedasticity. We therefore report heteroskedasticity-robust standard errors for all inference

#our richer model (with perception variables) introduces more variance heterogeneity—likely because quality measures behave differently across neighborhood types.

vif(m2_2)
coeftest(m2_2, vcov = vcovHC(m2_2, type = "HC1"))
#1) Core results (all robust-significant)
#Park access still matters: log1p(park_m2_per_capita) β = 0.0825, p ≈ 2.6e-10 (***)
#Even after controlling for SES + density + perception, neighborhoods with more park m² per person have higher average ratings.
#A doubling of park m² per capita → Δrating ≈ 0.0825 × ln(2) ≈ +0.057 points (approx).

#SES “halo” persists
#edu_ratio β = 0.1125, p ≈ 1.15e-11 (***)
#Higher-SES neighborhoods give higher park ratings even controlling for access and review-derived quality measures. This strongly supports our “context / halo effect” story.

#Density reduces satisfaction
#population_density β = −3.38e-06, p ≈ 7.3e-06 (***)
#Denser neighborhoods rate parks lower, consistent with crowding pressure

#2) Perception variables:

#Overall sentiment is a big driver: weighted_sentiment_score β = 0.2967, p ≈ 9.1e-07 (*)

#A one-unit increase in your sentiment metric is associated with ~+0.30** higher rating (holding other things constant). This is large relative to the 1–5 rating scale.
#this supports: “ratings reflect lived experience expressed in text.”

#Crowding score is positive:
#weighted_crowding_score β = 0.0341, p ≈ 0.00064 (***); This is positive, which might feel counterintuitive.

#two explanations for this:
#1.Scale direction: If higher crowding score actually means more peaceful / less disturbing, then positive makes perfect sense.
#2.Popularity effect: Parks that people like may be more crowded, so crowding correlates with “good parks” rather than being purely a negative experience.


#Greenery score turns negative
#weighted_greenery_score β = −0.0276, p ≈ 0.0345 (*); This is tricky one

#Most likely reasons:
#Expectations effect: In greener/high-profile parks, users may have higher expectations and penalize missing amenities/management more harshly.
#Measurement artifact: LLM scoring might assign high greenery in contexts where people also complain (e.g., “very green but neglected / unsafe”), producing a negative partial association.
# it might indicate multicollinearity so we are going to check it via vif
vif(m2_2)
#log1p(park_m2_per_capita)                 edu_ratio        population_density  weighted_sentiment_score   weighted_crowding_score   weighted_greenery_score 
#1.270833                  1.084197                  1.330008                  1.045261                  1.023452                  1.036307 
# this is good news, ~1 = basically none

#So your model has no meaningful multicollinearity. This means:
#our standard errors are not inflated by collinearity.
#The negative greenery coefficient is not a VIF-driven artifact.

#So why might greenery still be negative?
#“Green but unmanaged” parks: greener parks may be more “wild,” peripheral, or less serviced, so ratings fall once we control for general sentiment and SES.
#Expectation effect: greener/high-profile parks may attract harsher ratings when anything else is lacking.
#LLM scoring nuance: “greenery” may be mentioned in complaints like “green but neglected/unsafe,” producing a slight negative partial effect.

#Also, the size is modest: −0.0276 per 1-unit increase in greenery score (and only p ≈ 0.035). It’s not driving our main story.

#Variance inflation factors are low (all VIFs ≈ 1.02–1.33), indicating negligible multicollinearity. Thus, coefficient signs are not driven by collinearity.
#In Model 2, greenery exhibits a small negative partial association with ratings (β ≈ −0.028, p = 0.035),
#which we interpret cautiously as potentially reflecting expectation or management effects conditional on neighborhood context and overall sentiment

resettest(m2_2)
#outputs mean that our linear specification with log1p for park access is adequate, no strong evidence that we need extra nonlinear terms or interactions
#thus, The Ramsey RESET test fails to reject the null of correct functional form (RESET = 0.35, p = 0.705), indicating no evidence of omitted nonlinearities 
#or functional-form misspecification.


plot(m2_2)

#residuals vs fitted:
#Linear form is appropriate → matches your RESET test (p = 0.70).
#No strong visual evidence of heteroskedasticity → though your BP test says it exists statistically, it’s not dramatic.
#Model errors behave reasonably well.

#The residuals-versus-fitted plot shows no systematic pattern or curvature, and only mild variation in spread, indicating that
#the linear specification is appropriate and that any heteroskedasticity is weak in magnitude

#Q-Q Residuals:
#The Q–Q plot shows that residuals closely follow the normal distribution in the center, with only mild deviations in the tails,
#indicating that the normality assumption is reasonably satisfied

#Scale-location:
#Points are spread fairly evenly across fitted values (≈3.8–4.7).No clear funnel or wedge shape.
#The red line is almost flat, with only a slight downward bend at the right end.
#Meaning that Error variance is mostly constant. If heteroskedasticity exists (as BP test indicated), it is mild in magnitude. Visually, there is no serious heteroskedasticity.
#In other words, The scale–location plot indicates largely constant residual spread across fitted values, with only mild deviation at the upper range, suggesting no severe heteroskedasticity.

#Residuals vs Leverage:
#Most observations cluster at leverage < 0.03. Most observations cluster at leverage < 0.03. No point clearly exceeds Cook’s distance thresholds.
#No observation appears unduly influential. Your coefficient estimates are not driven by a few extreme cases. Outliers exist but do not dominate the regression.
#Hence, The residuals-versus-leverage plot shows that most observations have low leverage and none exceed conventional Cook’s distance thresholds, indicating that no single case exerts
#undue influence on the regression estimates.





#Results: Interpreting Models 1 and 2

#Model 1 (Structural baseline) estimates how neighborhood-level park satisfaction (average Google rating) varies with core structural conditions:
#park availability, socioeconomic status (education ratio), and population density. The results support a “quantity + context” account of satisfaction.
#Park availability (log-transformed park m2 per capita) is positively associated with ratings, indicating that neighborhoods with more green space per resident
#tend to evaluate their parks more favorably. Education ratio is also positively associated with ratings, consistent with a persistent socioeconomic gradient in
#perceived public service quality: even holding access constant, higher-SES neighborhoods report higher satisfaction. Population density is negatively associated with
#ratings, suggesting that crowding pressure and intensive land use are linked to lower satisfaction, plausibly through congestion and limited capacity
#of parks to serve dense catchments. Taken together, Model 1 implies that satisfaction is not driven solely by “how good a park is,” but by whether park space is
#sufficient relative to local demand and whether neighborhood context enables parks to function as high-quality public goods.

#Model 2 (Structural + perception) adds text-derived perception indicators (overall sentiment and specific thematic scores) to test whether
#the structural relationships in Model 1 merely proxy for park quality and lived experience. After addressing heteroskedasticity by using
#robust (HC1) standard errors, the core structural results remain: park availability and education ratio remain positive and statistically significant,
#and population density remains negative and significant. This persistence indicates that the access and SES gradients are not artifacts of omitted perception variables;
#rather, structural conditions shape satisfaction over and above what residents explicitly describe in reviews. At the same time, Model 2 shows that perception measures
#add meaningful explanatory content: the overall sentiment score is a strong positive predictor of ratings, and the crowding dimension is also positively 
#associated with ratings (consistent with the interpretation that higher crowding scores reflect more favorable/less disturbing social atmosphere, or alternatively
#that popular high-quality parks attract more users). The greenery dimension exhibits a modest negative partial association once other controls
#are included, which we interpret cautiously as a conditional effect rather than a claim that “greenery reduces satisfaction.” Overall, Model 2 supports an integrated view:
#ratings reflect lived experience, but they remain strongly structured by access, neighborhood socioeconomic context, and density pressures.



#Policy Implications: What the Models Actually Recommend

#1) Treat park quantity as a binding constraint in dense, low-SES neighborhoods.
#The consistent positive association between park m2 per capita and satisfaction across both models implies that “more space per resident” is not
#a cosmetic improvement; it is a structural determinant of how parks are experienced. For Istanbul’s high-density neighborhoods, small parks face
#chronic congestion and accelerated degradation, so marginal maintenance improvements cannot fully compensate for insufficient capacity. Policy implication:
#prioritize land acquisition, conversion of underused parcels, micro-parks, green corridors, schoolyard greening, and rooftop/vertical greening in the densest
#“park-poor” areas as a long-run equity strategy. This aligns with a justice-oriented planning logic: expand access where the shortage is structurally produced by
#density and historic under-provision.

#2) Plan equity interventions at the neighborhood scale, not district averages.
#The positive SES coefficient even after controlling for access and perception signals implies that satisfaction is partly shaped by broader neighborhood
#context—social capital, service reliability, surrounding built environment, and baseline expectations. This means district-level averages can hide severe localized
#deprivation. Policy implication: usage of neighborhood-level targeting (e.g., our Park Equity Index / “red list” logic) and allocate budgets to reduce within-district
#inequities. Where resources are limited, focus on neighborhoods where low access combines with high density and low SES: these conditions jointly predict lower satisfaction
#and constitute the clearest equity priority.

#3) Combine “hard” infrastructure expansion with “soft” operational improvements—but sequence them strategically.
#Model 2 indicates that perception (sentiment) strongly predicts ratings, meaning operational quality and user experience do matter. However, because structural predictors
#remain significant, purely “soft” improvements (cleaning, minor upgrades) are unlikely to erase the satisfaction gap where access is fundamentally inadequate.
#Policy implication: pursue a two-track strategy—(i) immediate operational interventions (maintenance scheduling, lighting, basic amenities) to raise experiential quality
#quickly, and (ii) long-term expansion of green space capacity in dense areas. The models justify the claim that operational wins are real but cannot substitute for
#structural provision.

#4) Use review-based perception measures as an early-warning system.
#Because sentiment-derived measures explain additional variation in satisfaction, they can be used for monitoring and triage.
#Policy implication: integrate NLP-based perception scores into municipal performance dashboards to identify parks where dissatisfaction is unusually high given their
#structural conditions (potential “management failures”) and parks that overperform despite constraints (potential “best practices”). 
#This allows the municipality to move from reactive complaint handling to proactive, data-driven service delivery.


















