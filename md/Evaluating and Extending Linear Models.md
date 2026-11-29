# Evaluating and Extending Linear Models


[Source](https://whittkilburn.github.io/inpolr/ch11.html)

``` r
options(paged.print = F, digits = 4)
```

``` r
library(tidyverse)
library(collapse)
library(magrittr)
library(survey)
library(memisc)
library(car)
```

``` r
load("data/anes 2020 survey data.rdata")
anes_20 %<>%
  fmutate(partyid7pt = fct_recode(V201231x,
                                  NULL = "-9. Refused",
                                  NULL = "-8. Don't know"),
          partyid_num = as.numeric(partyid7pt),
          attend_num = as.numeric(attend))
anes_20 %<>%
  fmutate(
    sex = fct_recode(V201600, NULL = "-9. Refused"),
    race_category = fct_recode(V201549x,
      NULL = "-9. Refused",
      NULL = "-8. Don't know"
    ),
    race_category = ifelse(race_category == "1. White, non-Hispanic", 0, 1),
    age = V201507x,
    age = na_if(age, -9),
    edu = V201511x,
    edu = fct_recode(edu,
      NULL = "-9. Refused",
      NULL = "-8. Don't know"
    ),
    edu = fct_recode(edu,
      "1. Less than HS" = "1. Less than high school credential",
      "2. HS cred." = "2. High school credential",
      "3. Some post HS" = "3. Some post-high school, no bachelor's degree",
      "4. Bachelor's degree" = "4. Bachelor's degree",
      "5. Graduate degree" = "5. Graduate degree"
    ),
    never_married = ifelse(V201508 == "6. Never married", 1, 0)
  )
make_design <- function() svydesign(data = anes_20, ids = ~V200015c,
                    strata = ~V200015d, weights = ~V200015b, nest = TRUE)
anes2020_design <- make_design()
regmodel4 <- svyglm(partyid_num ~ edu + sex + race_category +
                      age + attend_num + never_married,
                    design = anes2020_design)
summary(regmodel4)
```


    Call:
    svyglm(formula = partyid_num ~ edu + sex + race_category + age + 
        attend_num + never_married, design = anes2020_design)

    Survey design:
    svydesign(data = anes_20, ids = ~V200015c, strata = ~V200015d, 
        weights = ~V200015b, nest = TRUE)

    Coefficients:
                            Estimate Std. Error t value Pr(>|t|)    
    (Intercept)              4.78583    0.19440   24.62  < 2e-16 ***
    edu2. HS cred.           0.03507    0.17483    0.20     0.84    
    edu3. Some post HS       0.01743    0.16464    0.11     0.92    
    edu4. Bachelor's degree -0.39171    0.16140   -2.43     0.02 *  
    edu5. Graduate degree   -0.91912    0.16854   -5.45  2.6e-06 ***
    sex2. Female            -0.38690    0.06697   -5.78  9.0e-07 ***
    race_category           -1.39717    0.09976  -14.01  < 2e-16 ***
    age                     -0.01182    0.00261   -4.52  5.2e-05 ***
    attend_num               0.39982    0.03046   13.12  2.9e-16 ***
    never_married           -0.60429    0.09479   -6.38  1.3e-07 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for gaussian family taken to be 4.116)

    Number of Fisher Scoring iterations: 2

# Assumptions

## Residuals vs fitted values

- any clear curvature or systematic trends suggest nonlinearities
  present in the relationship between Y and X
- if residuals clearly increase or decrease in spread as fitted values
  increase, indicates error variance not constant
- points that deviate from others suggest outliers or influential data
  points

### Q-Q Plot

The plot pairs quantiles of the model residuals with residuals from a
hypothetical normal distribution, plotting them in pairs

``` r
residuals <- residuals(regmodel4)
qqnorm(residuals)
qqline(residuals, col = "red")
```

![](Evaluating-and-Extending-Linear-Models_files/figure-commonmark/eelm-1-1.png)

Deviations from normality at each end is demonstrated.

### Residuals vs fitted values

``` r
fitted_values <- fitted(regmodel4)
plot(fitted_values, residuals,
     xlab = "Fitted Values", ylab = "Residuals", pch = 20)
abline(h = 0, col = "red", lwd = 2)
```

![](Evaluating-and-Extending-Linear-Models_files/figure-commonmark/eelm-2-1.png)

Notable outliers and a slight fanning at the lower and upper ends
suggest heteroskdasticity.

This heteroskedasticity may arise for a few reasons. First, it could
stem from the complex survey design of the data, where nonconstant error
variance results from differing regional strata or interview clusters.
Fortunately, the svyglm() estimator adjusts for this design effect by
producing robust standard errors, so we need not be overly concerned
about this source. Second, the heteroskedasticity may relate to the
distribution of the party identification variable, which is concentrated
at the extreme points of the scale (Strong Democrat or Strong
Republican). The model’s demographic predictors may generate larger
residuals for these strong partisans.

Addressing this issue could involve respecifying the model. Potential
remedies include adding omitted variables to reduce bias, introducing
interaction terms to account for conditional relationships, or
considering alternative estimators. For instance, the assumption of one
slope across all education levels may not hold, suggesting a more
flexible specification.

### Collinearity of independent variables

Variance inflation factors (VIFs)

``` r
vif(regmodel4)
```

                   GVIF Df GVIF^(1/(2*Df))
    edu           1.587  4           1.059
    sex           1.373  1           1.172
    race_category 1.461  1           1.209
    age           1.509  1           1.228
    attend_num    1.168  1           1.081
    never_married 1.690  1           1.300

All values are close to 1, with the highest being 1.690 for
never_married, suggesting only a small degree of variance inflation.
*Generally, VIF values exceeding 5 or 10 are considered a threshold for
problematic multicollinearity that may require further attention*.

Note that multicollinearity is not inherently problematic. While it can
inflate standard errors and reduce the precision of individual slope
estimates, it does not affect the overall fit or predictive power of the
model.

## Unusual observations

Three key sources:

- outliers, which have excessively large residuals
- high leverage obervations, which have unusual values on independent
  variables
- influential observations, with both large residuals and high leverage

### Outliers

Observations with unusually large residuals, meaning the actual values
deviate significantly from model predictions. This was already seen
visually above.

Studentized residuals are standardized versions of the residuals,
adjusted to account for the variability of each residual and the
influence of the observation on the model.

These residuals are calculated by dividing each residual by its
estimated standard deviation. This adjustment makes it easier to compare
residuals across observations and detect outliers.

*Typically, studentized residuals greater than 2 (or greater than 3 in
large datasets, such as the ANES survey) signal potential outliers*.

``` r
stand_residuals <- rstudent(regmodel4)
summary(stand_residuals)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    -2.5333 -0.9212 -0.0548 -0.0432  0.8356  2.6594 

In the book, the results were

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##  -4.304  -0.719  -0.041  -0.016   0.687   5.181

``` r
sum(abs(stand_residuals) > 3)
```

    [1] 0

To determine whether these outliers meaningfully affect the model, we
next investigate their leverage and influence on the regression results.
(There aren’t any, but in the text there were 31)

## Leverage and influence

Observations with high leverage are those that are far from the “center”
of the independent variables — meaning they are distant from the mean
values across all predictors. High leverage points can have a
substantial impact on the regression results because of their unique
positions.

High leverage alone does not always indicate a problematic observation.
For an observation to disproportionately influence the model, it must
combine high leverage with an unusually large residual (an outlier).
This combination indicates that the observation significantly alters the
slope estimates or fitted values.

A conventional rule of thumb is that leverage values (or “hat values”)
exceeding 2 to 3 times the ratio of model parameters (number of slopes +
intercept) to the sample size are considered unusually large. For
instance, in the case of regmodel4, with approximately 20 to 30 model
parameters and a sample size of 4433, the threshold for high leverage
would be around 0.004 to 0.006.

``` r
hat_values <- hatvalues(regmodel4)
summary(hat_values)
```

        Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
    3.15e-05 8.89e-04 1.56e-03 2.26e-03 2.64e-03 2.69e-02 

The results for regmodel4 indicate that some observations exceed the
leverage threshold, as the maximum value is notably higher than the
third quartile. These points warrant further examination to assess their
influence on the model.

Cook’s distance combines two key diagnostics — a standardized residual
and leverage — into a single statistic to identify influential
observations. It measures how much the fitted regression values would
change if a particular observation were removed. Observations with large
Cook’s distance values can disproportionately affect the regression
results.

``` r
influence <- cooks.distance(regmodel4)
summary(influence)
```

        Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
    0.00e+00 2.75e-05 1.04e-04 2.24e-04 2.65e-04 5.43e-03 

A common rule of thumb is that observations with a Cook’s distance
greater than $\frac{4}{n}$ may be considered influential. Since Cook’s
distance is always positive, and with $n=4433$, this threshold is
$\frac{4}{4433}\approx 0.0009$. Given that the maximum Cook’s distance
in the model is only 0.005, none of the observations appear to be
especially problematic.

# Interactions in linear models

## Religious belonging and behaviour interaction in party identification

Both being evangelical protestant and frequent service attendance are
associated with stronger Rep party identity. But, among evangelical
protestants, does more frequent service attendance lead to stronger Rep
party identification? The interaction answers this.

The model is:

$$Y = a + b_1X_{1evang} + b_2X_{2attend}+b_3X_{1evang} \times X_{2attend}$$

For non-evangelicals, since $X_{1evang} = 0$, the model leaves

$$Y = a + b_1X_{1evang} + b_2X_{2attend}$$
And for evangelicals:

$$Y = a + b_1X_{1evang} + (b_2 + b_3)X_{2attend}$$

``` r
anes_raw <- data.table::fread("data/anes/anes_timeseries_2020_csv_20220210.csv")
anes_raw %<>% fsubset(!is.na(V200015b))
```

``` r
V202468x <- anes_raw$V202468x %>% 
  replace(., . < 0, NA) %>% 
  as_factor()
```

``` r
anes_20 %<>% cbind(V202468x)
```

The variable `evang` is scored 1 for respondent belonging to the
evangelical Protestant tradition, 0 otherwise. To explore an interaction
between evangelical Protestant religious belonging and service
attendance, we will treat service attendance `attend` as a numeric
measure. The numeric variable for religious service attendance is
`attend_num`.

To simplify the model, we will treat formal educational attainment as a
numeric variable, `edu`. The `edu` variable from `regmodel4` is
converted to a numeric with `as.numeric()`.

We will add one additional control, household income, as a numeric
measure, to disentangle income from religious service attendance.

``` r
anes_20 %<>%
  fmutate(evang = ifelse(relig_trad == "2. Evangelical Protestant", 1, 0),
          edu = as.numeric(edu),
          income = as.numeric(V202468x))
```

``` r
anes2020_design <- make_design()
```

``` r
regmodel5 <- svyglm(partyid_num ~ edu + sex + race_category +
                      age + never_married + income + 
                      evang + attend_num, design = anes2020_design)
summary(regmodel5)
```


    Call:
    svyglm(formula = partyid_num ~ edu + sex + race_category + age + 
        never_married + income + evang + attend_num, design = anes2020_design)

    Survey design:
    svydesign(data = anes_20, ids = ~V200015c, strata = ~V200015d, 
        weights = ~V200015b, nest = TRUE)

    Coefficients:
                  Estimate Std. Error t value Pr(>|t|)    
    (Intercept)    5.25381    0.17663   29.75  < 2e-16 ***
    edu           -0.22473    0.03849   -5.84  6.8e-07 ***
    sex2. Female  -0.37528    0.06671   -5.63  1.4e-06 ***
    race_category -1.41992    0.10135  -14.01  < 2e-16 ***
    age           -0.01318    0.00265   -4.97  1.2e-05 ***
    never_married -0.58866    0.10233   -5.75  9.0e-07 ***
    income         0.00582    0.00702    0.83     0.41    
    evang          0.52950    0.10085    5.25  4.7e-06 ***
    attend_num     0.35509    0.03159   11.24  3.0e-14 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for gaussian family taken to be 4.119)

    Number of Fisher Scoring iterations: 2

Both evangelical and attendance have positive slopes with small
p-values, indicating Republican tendencies. OTOH, being single and being
female tend to move away from Republicans.

Text we create an interaction with `evang` and `attend_num` by
multiplying them.

``` r
regmodel6 <- svyglm(partyid_num ~ edu + sex + race_category +
                      age + never_married + income + 
                      evang + attend_num +
                      evang * attend_num, 
                    design = anes2020_design)
summary(regmodel6)
```


    Call:
    svyglm(formula = partyid_num ~ edu + sex + race_category + age + 
        never_married + income + evang + attend_num + evang * attend_num, 
        design = anes2020_design)

    Survey design:
    svydesign(data = anes_20, ids = ~V200015c, strata = ~V200015d, 
        weights = ~V200015b, nest = TRUE)

    Coefficients:
                     Estimate Std. Error t value Pr(>|t|)    
    (Intercept)       5.14124    0.18812   27.33  < 2e-16 ***
    edu              -0.22240    0.03848   -5.78  8.9e-07 ***
    sex2. Female     -0.37733    0.06644   -5.68  1.2e-06 ***
    race_category    -1.41818    0.10197  -13.91  < 2e-16 ***
    age              -0.01292    0.00268   -4.81  2.0e-05 ***
    never_married    -0.57506    0.10154   -5.66  1.3e-06 ***
    income            0.00617    0.00695    0.89    0.379    
    evang             1.02962    0.22750    4.53  5.1e-05 ***
    attend_num        0.40424    0.03521   11.48  2.2e-14 ***
    evang:attend_num -0.22359    0.09446   -2.37    0.023 *  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for gaussian family taken to be 4.11)

    Number of Fisher Scoring iterations: 2

``` r
mtable("Model 1" = regmodel5, "Model 2" = regmodel6,
                    sdigits = 2)
```


    Calls:
    Model 1: svyglm(formula = partyid_num ~ edu + sex + race_category + age + 
        never_married + income + evang + attend_num, design = anes2020_design)
    Model 2: svyglm(formula = partyid_num ~ edu + sex + race_category + age + 
        never_married + income + evang + attend_num + evang * attend_num, 
        design = anes2020_design)

    ======================================================
                                Model 1       Model 2     
    ------------------------------------------------------
      (Intercept)                 5.254***      5.141***  
                                 (0.177)       (0.188)    
      edu                        -0.225***     -0.222***  
                                 (0.038)       (0.038)    
      sex: 2. Female/1. Male     -0.375***     -0.377***  
                                 (0.067)       (0.066)    
      race_category              -1.420***     -1.418***  
                                 (0.101)       (0.102)    
      age                        -0.013***     -0.013***  
                                 (0.003)       (0.003)    
      never_married              -0.589***     -0.575***  
                                 (0.102)       (0.102)    
      income                      0.006         0.006     
                                 (0.007)       (0.007)    
      evang                       0.529***      1.030***  
                                 (0.101)       (0.228)    
      attend_num                  0.355***      0.404***  
                                 (0.032)       (0.035)    
      evang x attend_num                       -0.224*    
                                               (0.094)    
    ------------------------------------------------------
      Log-likelihood          -8918.29      -8897.44      
      N                        4356          4356         
    ======================================================
      Significance: *** = p < 0.001; ** = p < 0.01;   
                    * = p < 0.05  

The negative interaction value indicates that, for evangelicals,
increased service attendance tends to decrease Rep party association
compared to non-evangelicals, specifically for each 1 unit increase in
attendance, the slope of `attend_num` decreases by 0.224! The p-value is
significant, although perhaps on the cusp.

For evangelicals, the magnitude of the relationship is
$0.404 - 0.224 = 0.181$, while for non-evangelicals it is 0.404.

A test is whether the combined effect for evangelicals is
distinguishable from 0 in the population.

``` r
linearHypothesis(regmodel6,
                 hypothesis.matrix = "attend_num + evang:attend_num = 0")
```


    Linear hypothesis test:
    attend_num  + evang:attend_num = 0

    Model 1: restricted model
    Model 2: partyid_num ~ edu + sex + race_category + age + never_married + 
        income + evang + attend_num + evang * attend_num

      Res.Df Df Chisq Pr(>Chisq)  
    1     42                      
    2     41  1  4.61      0.032 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

The linear hypothesis tests if the slope for religious attendance among
evangelicals is significantly different from 0. Here it is, indicating
the religious attendance has a weak significant relationship with party
interaction among evangelicals.

``` r
regmodel6$coefficients
```

         (Intercept)              edu     sex2. Female    race_category 
            5.141239        -0.222404        -0.377325        -1.418182 
                 age    never_married           income            evang 
           -0.012916        -0.575061         0.006173         1.029622 
          attend_num evang:attend_num 
            0.404239        -0.223595 

Being a nominal evangelical (who never attends religious services) is
associated with an increase of `1.02962` points on the party
identification scale (shifting toward stronger Republican
identification), compared to a non-evangelical who also never attends
services.

As service attendance increases, influence of being evangelical depends
on the combination of the slpe and interactive term. For non-attending
evangelicals, the impact is $1.02962 + (-0.22359 * 0) = 1.02962$. As
attendance increases from 0 to 3, the impact lessens to
$1.02962+(-0.22359*3)=0.35885$. With weekly attendence, the effect of
being evangelical decreases to about a third of the level for nominal,
non-attending evangelicals.

### Model based predictions

Create the prediction dataset specifying “average” values for the
independent variables, and specific values for combinations of
interaction terms. Here we compare an evangelical who does not attend vs
one that attends, assuming a male with some post-high school education,
45 year old, with an income 65k to 70k, married or divorced.

``` r
rep2 <- partial(rep, times = 2)
predictiondata <- data.frame(
  edu = rep2(3),
  sex = rep2("1. Male"),
  race_category = rep2(0),
  age = rep2(45),
  never_married = rep2(0),
  income = rep2(12),
  evang = rep2(1),
  attend_num = c(3, 0)
)
```

``` r
predictions <-
  predict(regmodel6, predictiondata, interval = "confidence")
confint(predictions)
```

      2.5 % 97.5 %
    1 5.306  5.771
    2 4.568  5.425

``` r
predict(regmodel6, predictiondata, interval = "prediction")
```

      link   SE
    1 5.54 0.12
    2 5.00 0.22

The model based predictions show that a weekly attending evangelical
Protestant, given the other characteristics on average identifies as an
Independent-leaning Republican (5.33), while a nominal evangelical
identifies closely on the scale (4.79), but more Independent. (I don’t
know where these numbers come from.)

# Testing and refining linear models

Presenting and interpreting regression results requires thoughtful model
specification and a clear strategy for communicating findings. A
standard approach involves presenting a series of nested models,
starting with a parsimonious specification focused on the primary
relationships of interest and gradually adding covariates as control
variables. The models are combined into a table such as reg_table
presented in this chapter. It is not uncommon to see three or four
models specified this way. This stepwise approach, a sensitivity
analysis, assesses the stability of the primary slopes of interest, as
additional control variables are introduced. It also helps distinguish
between potential sources of spuriousness (confounding variables) and
mediation (variables that explain part of the relationship). Whether a
variable serves as a confounder or mediator should be guided by prior
theory and literature.

When interpreting model estimates, pay close attention to patterns in
slope changes across model specifications; a decrease in magnitude when
adding controls may indicate partial mediation or confounding effects.
Remember, adding variables to a model effectively moves their
relationship with the dependent variable out of the error term and into
the model, isolating their contribution. A good linear model requires
careful, theory drive model specification and clear sensitivity analysis
to provide for drawing valid conclusions and effective communication
about the sensitivity of the model to alternative specifications.
