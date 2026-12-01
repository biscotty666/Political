# Evaluating and Extending Linear Models


[Source](https://whittkilburn.github.io/inpolr/ch12.html)

``` r
options(paged.print = F, digits = 4)
```

``` r
libraries <- c(
  "tidyverse", "tidyverse", "collapse", "zeallot", "sjPlot",
  "magrittr", "survey", "jtools", "car", "effects"
)
invisible(lapply(libraries, library, character.only = TRUE))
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
,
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
```

# Binary logistic regression

Examines the probability of the dependent variable being 0 or 1. Fits an
S-curve constrained at 0 and 1 rather than a linear curve. The dependent
variable is modeled as log-odds $logit=\ln(\frac{p}{(1-p)})$. Given

    ##              sex
    ## death_penalty 1. Male 2. Female
    ##        Oppose     773       944
    ##        Favor     1487      1466

The probability of a male supporting the death penalty is
$\frac{1487}{1487 + 1466} \approx .66$. The odds of a males supporting
the death penalty are $\frac{.66}{.34}=1.94$ to 1. For every male who
opposes it, 1.94 support it. For females, it is 1.56. The relative odds
(odds ratio) is $\frac{1.56}{1.94}\approx .80$. The odds of females
supporting the death penalty is 80% of men. Note that if the probability
of an event is less than .5, the odds are less than 1, if the prob is
greater than .5, the odds are greater than 1

$$logit(p) = log\left(\frac{p}{(1-p)}\right)= \beta_0 +\beta_1x_1+\beta_2x_2+...+\beta_kx_k$$
\## Modeling support vs opposition to the death penalty

Assume a model giving the following estimate:

$$logit(death penalty support) = 1.5 - .302*x_{education}$$
With education level at 0, log-odds are 1.5 in support of the death
penalty. For each unit of increase in the education level, there is a
decrease in support of .302 units in log-odds. Exponentiating, this
corresponds to an odd-ratio of 4.482 for 0 education, with a decrease of
$(1-.739)$ or 26.1 percent for each unit increase in education.

To extract probabilities, for example, at education level 2:

$$ln(\frac{p}{(1-p)}) = 1.5 - .302 \times 2 = .896 \\
\frac{p}{(1-p)}=e^{.896} = 2.45 \\
p = 2.45 \times (1-p) \\
p + 2.45p = 2.45 \\
p = \frac{2.45}{1+2.45} = .71$$

The probability of someone with a high school diploma supporting the
death penalty is about .71.

``` r
load("data/anes 2020 survey data.rdata")
make_design <- function() svydesign(data = anes_20, ids = ~V200015c,
                    strata = ~V200015d, weights = ~V200015b, nest = TRUE)
anes_design <- make_design()
```

Variable V201345x measures support toward the death penalty in capital
crimes.

``` r
prop.table(svytable(~V201345x, anes_design))*100
```

    V201345x
         1. Favor strongly  2. Favor not strongly 3. Oppose not strongly 
                     42.06                  21.10                  19.36 
        4. Oppose strongly 
                     17.47 

Simplify, with an eye to a binary outcome.

``` r
anes_20 %<>%
  fmutate(death_penalty = fct_recode(V201345x,
                "Favor" = "1. Favor strongly",
                "Favor" = "2. Favor not strongly",
                "Oppose" = "3. Oppose not strongly",
                "Oppose" = "4. Oppose strongly"),
          death_penalty = fct_rev(death_penalty))
str(anes_20$death_penalty)
```

     Factor w/ 2 levels "Oppose","Favor": 1 1 1 1 1 2 1 NA 2 1 ...

`glm` identifies the reference category by the factor labels in
alphabetical order, meaning “Favor” (even though it is 2). To avoid use
of factor levels, they can be simply converted to numeric 0s and 1s.

``` r
anes_20 %<>%
  fmutate(death_penalty = as.numeric(death_penalty)-1)
str(anes_20$death_penalty)
```

     num [1:4783] 0 0 0 0 0 1 0 NA 1 0 ...

We will model support or opposition to the death penalty as a function
of

- age (in years),
- sex (dichotomous identity, 0 male and 1 female),
- racial identification (dichotomous categories, 0 for white
  non-Hispanic and 1 for all others),
- educational attainment (the 1 through 5 attainment scale).

A second model will add religious affiliation, service attendence, and
interaction between the two affect death penalty support.

``` r
anes_20 %<>%
  fmutate(
    age = V201507x,
    sex = fct_recode(V201600,
      NULL = "-9. Refused"
    ),
    race_category = fct_recode(V201549x,
      NULL = "-9. Refused",
      NULL = "-8. Don't know"
    ),
    race_minority = ifelse(race_category == "1. White, non-Hispanic", 0, 1),
    education = fct_recode(V201511x,
                                NULL = "-9. Refused",
                                NULL = "-8. Don't know"),
    education = as.numeric(education)
  )
table(anes_20$education)
```


       1    2    3    4    5 
     197  731 1624 1207  939 

# Estimating the model

Using `family=binomial(link="logit")`, as in the example, results in a
warning. Using `family=quasibinomial(link="logit")`, as in the text,
gives the same result with no warning and no AIC value.

``` r
glm_anes <- partial(glm, family = binomial(link="logit"),
                    data = anes_20, weight = V200015b)
model1 <- glm_anes(death_penalty ~ sex + age + education + race_minority)
```

    Warning in eval(family$initialize): non-integer #successes in a binomial glm!

``` r
summary(model1)
```


    Call:
    glm(formula = ..1, family = binomial(link = "logit"), data = anes_20, 
        weights = V200015b)

    Coefficients:
                  Estimate Std. Error z value Pr(>|z|)    
    (Intercept)    1.66159    0.13813   12.03  < 2e-16 ***
    sex2. Female  -0.21467    0.06414   -3.35  0.00082 ***
    age            0.00571    0.00188    3.03  0.00242 ** 
    education     -0.34993    0.02877  -12.16  < 2e-16 ***
    race_minority -0.58360    0.06837   -8.54  < 2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 5821.4  on 4396  degrees of freedom
    Residual deviance: 5589.0  on 4392  degrees of freedom
      (386 observations deleted due to missingness)
    AIC: 5458

    Number of Fisher Scoring iterations: 4

``` r
glm_anes_alt <- partial(glm, family = quasibinomial(link="logit"),
                    data = anes_20, weight = V200015b)
model1_alt <- glm_anes_alt(death_penalty ~ sex + age + education + race_minority)
summary(model1_alt)
```


    Call:
    glm(formula = ..1, family = quasibinomial(link = "logit"), data = anes_20, 
        weights = V200015b)

    Coefficients:
                  Estimate Std. Error t value Pr(>|t|)    
    (Intercept)    1.66159    0.13847   12.00  < 2e-16 ***
    sex2. Female  -0.21467    0.06430   -3.34  0.00085 ***
    age            0.00571    0.00189    3.03  0.00250 ** 
    education     -0.34993    0.02884  -12.13  < 2e-16 ***
    race_minority -0.58360    0.06854   -8.52  < 2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for quasibinomial family taken to be 1.005)

        Null deviance: 5821.4  on 4396  degrees of freedom
    Residual deviance: 5589.0  on 4392  degrees of freedom
      (386 observations deleted due to missingness)
    AIC: NA

    Number of Fisher Scoring iterations: 4

## Interpreting the model summary

All variables are significant. Being female, increasing education, and
being a minority decrease support, while being older increases support.
To see the odds-ratio associated with each variable:

``` r
exp(model1$coefficients)
```

      (Intercept)  sex2. Female           age     education race_minority 
           5.2677        0.8068        1.0057        0.7047        0.5579 

The odds of supporting the death penalty are 5.2677 to 1 for a white
male with 0 education, and an age of 0. Since the last 2 are illogical
or out of sample, the intercept is not meaningful.

The odds of females supporting the death penalty are 0.8068 times the
odds for males. The percentage change is $(1-.8068)\times 100 = 19.32$
percent lower for females than males, holding all other variables
consistent.

For age, the percentage increase is $(1.0057-1)\times 100 = .57\%$ for
each year.

Confidence intervals for the model:

``` r
confint(model1)
```

                      2.5 %    97.5 %
    (Intercept)    1.392267  1.933840
    sex2. Female  -0.340497 -0.089034
    age            0.002025  0.009411
    education     -0.406541 -0.293761
    race_minority -0.717751 -0.449725

``` r
confint(model1_alt)
```

    Waiting for profiling to be done...

                      2.5 %   97.5 %
    (Intercept)    1.391602  1.93452
    sex2. Female  -0.340810 -0.08872
    age            0.002016  0.00942
    education     -0.406682 -0.29362
    race_minority -0.718085 -0.44939

The output displays the lower and upper bounds for each coefficient on
the log-odds scale. For example, the 95% confidence interval for
`sex2. Female` is (-0.3405, -0.0890). The interval lies entirely below
zero, reflecting the fact that the coefficient is statistically
significant. To interpret the confidence interval on the odds ratio
scale, we exponentiate the lower and upper bounds: exp(−.3405)=.7114 and
exp(−.0890)=.9148. In percentage change terms, the population odds of
supporting the death penalty for females are between 29% and 8.5% lower
than for males, holding other factors constant.

## Estimating the model with the complex survey design

``` r
anes_design <- make_design()
model2 <- svyglm(death_penalty ~ sex + age + education + race_minority,
                 family = quasibinomial(link = "logit"),
                 design = anes_design)
summary(model2)
```


    Call:
    svyglm(formula = death_penalty ~ sex + age + education + race_minority, 
        design = anes_design, family = quasibinomial(link = "logit"))

    Survey design:
    svydesign(data = anes_20, ids = ~V200015c, strata = ~V200015d, 
        weights = ~V200015b, nest = TRUE)

    Coefficients:
                  Estimate Std. Error t value Pr(>|t|)    
    (Intercept)    1.66159    0.19315    8.60  3.9e-11 ***
    sex2. Female  -0.21467    0.09703   -2.21    0.032 *  
    age            0.00571    0.00230    2.49    0.017 *  
    education     -0.34993    0.04283   -8.17  1.7e-10 ***
    race_minority -0.58360    0.09621   -6.07  2.3e-07 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for quasibinomial family taken to be 1.004)

    Number of Fisher Scoring iterations: 4

The coefficients are the same, but the standard error and p-values are
different.

# Model-based predicted probabilities

One method to calculate probabilities is to first specify a table of
covariate (independent variable) values as the basis for generating the
predicted probabilities. Here we vary only education:

``` r
rep5 <- partial(rep, times = 5)
predictiondata <- data.frame(
  education = 1:5,
  sex = rep5("2. Female"),
  race_minority = rep5(0),
  age = rep5(47.5)
)
(preds_f <- predict(model2, predictiondata, type = "response"))
```

      response   SE
    1    0.797 0.02
    2    0.735 0.02
    3    0.661 0.01
    4    0.579 0.02
    5    0.492 0.02

Note that the argument type=“response” is necessary; without it,
predict() will generate predictions on the logistic regression model
log-odds scale.

``` r
predictiondata2 <- data.frame(
  education = 1:5,
  sex = rep5("1. Male"),
  race_minority = rep5(0),
  age = rep5(47.5)
)
(preds_m <- predict(model2, predictiondata2, type="response"))
```

      response   SE
    1    0.830 0.02
    2    0.774 0.02
    3    0.707 0.02
    4    0.630 0.02
    5    0.546 0.02

``` r
c(preds_f, preds_m) %<-%
  map(list(preds_f, preds_m), as.data.frame)
```

``` r
c(preds_f, preds_m) %<-%
  map(list(preds_f, preds_m),
      \(x) x %>% fmutate(
        lower = response - (1.96 * SE),
        upper = response + (1.96 * SE)
      ))
```

``` r
c(logit_female_predictions, logit_male_predictions) %<-%
  map(
    list(preds_f, preds_m),
    \(x) data.frame(
      education = 1:5,
      predicted = x$response,
      lower = x$lower,
      upper = x$upper
    )
  )
```

``` r
ggplot(logit_female_predictions, aes(x = education, y = predicted)) +
  geom_point(color = "blue", size = 3) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
    width = .1, color = "blue"
  ) +
  labs(
    x = "Education (1 less than high school, 5 graduate degree)",
    y = "Probability of supporting the death penalty",
    subtitle = "'white non-hispanic' female respondents"
  ) +
  theme_minimal() +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(limits = c(0, 1))
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-1-1.png)

``` r
logit_female_predictions %<>% fmutate(sex = "female")
logit_male_predictions %<>% fmutate(sex = "male")
(logit_predictions <- rowbind(logit_male_predictions,
                             logit_female_predictions))
```

       education predicted  lower  upper    sex
    1          1    0.8296 0.7919 0.8674   male
    2          2    0.7744 0.7397 0.8090   male
    3          3    0.7075 0.6772 0.7378   male
    4          4    0.6303 0.5992 0.6613   male
    5          5    0.5457 0.5042 0.5873   male
    6          1    0.7971 0.7581 0.8362 female
    7          2    0.7347 0.7008 0.7686 female
    8          3    0.6612 0.6326 0.6897 female
    9          4    0.5790 0.5478 0.6102 female
    10         5    0.4922 0.4485 0.5359 female

``` r
ggplot(logit_predictions) +
  geom_point(aes(x = education, y = predicted, color = sex), size = 3) +
  geom_errorbar(aes(x = education, y = predicted, color = sex, 
                    ymin = lower, ymax = upper), width = .1) +
  labs(x = "Education Level", y = "Predicted Probability",
       color = "Sex") +
  theme_minimal() +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(limits = c(0, 1))
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-2-1.png)

## Using the `effects` or `jtools` packages for quick plots with calculations

``` r
plot(predictorEffects(model2))
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-3-1.png)

``` r
Effect("education", model2)
```


     education effect
    education
         1      2      3      4      5 
    0.7797 0.7139 0.6375 0.5534 0.4662 

``` r
effect_plot(model1, pred = age, interval = T)
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-4-1.png)

# Assessing model fit

``` r
summary(model1)
```


    Call:
    glm(formula = ..1, family = binomial(link = "logit"), data = anes_20, 
        weights = V200015b)

    Coefficients:
                  Estimate Std. Error z value Pr(>|z|)    
    (Intercept)    1.66159    0.13813   12.03  < 2e-16 ***
    sex2. Female  -0.21467    0.06414   -3.35  0.00082 ***
    age            0.00571    0.00188    3.03  0.00242 ** 
    education     -0.34993    0.02877  -12.16  < 2e-16 ***
    race_minority -0.58360    0.06837   -8.54  < 2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 5821.4  on 4396  degrees of freedom
    Residual deviance: 5589.0  on 4392  degrees of freedom
      (386 observations deleted due to missingness)
    AIC: 5458

    Number of Fisher Scoring iterations: 4

The “goodness of fit” statistic $G$ is the null deviance minus the
residual deviance, in this case 232.4. To find the p-value (the test is
distributed as $\chi^2$), use the difference in degrees of freedom
between the two models

``` r
1 - pchisq(232.4, 4)
```

    [1] 0

## Base anova

Base R functions and various packages perform model comparison tests
automatically, and in some cases, apply adjustments for the survey
design. For example, applying the anova() function to the fitted model
and null (intercept only model) yields the results of a more specific,
design-adjusted test comparing the two model likelihoods.

``` r
null_model <- svyglm(death_penalty ~ 1, # intercept only
             family = quasibinomial(link = "logit"), 
             design = anes_design)
```

``` r
anova(null_model, model2, test = "Chisq")
```

    Working (Rao-Scott) LRT for sex age education race_minority
     in svyglm(formula = death_penalty ~ sex + age + education + race_minority, 
        design = anes_design, family = quasibinomial(link = "logit"))
    Working 2logLR =  112.6 p= <2e-16 
    (scale factors:  1.4 1.1 0.87 0.62 )

The output reports a modified test, the “Working (Rao-Scot)” likelihood
ratio test, which adjusts the standard likelihood ratio test to account
for the complex survey design. In this example, the test statistic is
283.8, reflecting the improvement in model fit from adding predictors.

## `car` Anova

Gives a p-value for each statistic

``` r
Anova(model2)
```

    Analysis of Deviance Table (Type II tests)

    Response: death_penalty
                  Df Chisq Pr(>Chisq)    
    sex            1  4.89      0.027 *  
    age            1  6.19      0.013 *  
    education      1 66.74    3.1e-16 ***
    race_minority  1 36.79    1.3e-09 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

## Psuedo R squared

McFadden’s Pseudo R$^2$ does not have the same interpretation as R$^2$
with regards to the percentage of variance explaned.

$$\text{Psuedo-R}^2= 1 - \frac{\text{fitted model deviance}}{\text{null deviance}}$$

``` r
1 - (model1$deviance / model1$null.deviance)
```

    [1] 0.03993

Pseudo-R2 values in logistic regression are typically much smaller and
should not be interpreted as “percent of variance explained”. Still, a
value of .03993 suggests that the model provides a modest improvement in
fit over the null model.

The adjusted version penalizes complexity by subtracting the number of
parameters from the residual deviance.

$$\text{Adjusted Psuedo-R}^2= 1 - \frac{\text{fitted model deviance}-k}{\text{null deviance}}$$

# Model summary tables and coefficient graphics

``` r
summ(model2, exp = T)
```

|                    |                                          |
|:-------------------|-----------------------------------------:|
| Observations       |                                     4397 |
| Dependent variable |                            death_penalty |
| Type               | Survey-weighted generalized linear model |
| Family             |                            quasibinomial |
| Link               |                                    logit |

 

|                         |      |
|:------------------------|-----:|
| Pseudo-R² (Cragg-Uhler) | 0.06 |
| Pseudo-R² (McFadden)    | 0.04 |
| AIC                     |   NA |

 

|                          | exp(Est.) | S.E. | t val. |    p |
|:-------------------------|----------:|-----:|-------:|-----:|
| (Intercept)              |      5.27 | 0.19 |   8.60 | 0.00 |
| sex2. Female             |      0.81 | 0.10 |  -2.21 | 0.03 |
| age                      |      1.01 | 0.00 |   2.49 | 0.02 |
| education                |      0.70 | 0.04 |  -8.17 | 0.00 |
| race_minority            |      0.56 | 0.10 |  -6.07 | 0.00 |
|  Standard errors: Robust |           |      |        |      |

``` r
plot_summs(model2, plot.distributions = T)
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-5-1.png)

# Checking model assumptions and diagnostics

For continuous independent variables, must check that the relationship
to the dependent variable is reasonably linear. The deviance residuals
should be randomly distributed around zero with a more or less straight
trend line.

``` r
deviance_residuals <- residuals(model2, type = "deviance")
```

``` r
ggplot(data.frame(fitted = fitted(model2), 
                  residuals = deviance_residuals), 
  aes(x = fitted, y = residuals)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  labs(x = "fitted values", y = "deviance residuals") +
  theme_minimal()
```

    `geom_smooth()` using formula = 'y ~ x'

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-6-1.png)

The two bands are common for categorical variables. There is a fanning
problem in the lower right quadrant, suggesting that, for example, the
relationship between age and the outcome is not linear at higher levels.
Use diagnostic tools from `car` or VIF.

# Interactions

How does the probability of supporting the death penalty over levels of
educational attainment differ between men and women?

In this example, consider the relationship between religious identity
and frequency of religious service attendance.

``` r
anes_20 %<>%
  fmutate(
    Catholic = ifelse(relig_trad == "4. Roman Catholic", 1, 0),
    attend_num = as.numeric(attend))

anes_design <- make_design()
```

``` r
model3 <- svyglm(death_penalty ~ sex + age + education + race_minority +
                   Catholic + attend_num + Catholic * attend_num,
                 family = quasibinomial(link = "logit"), design = anes_design)
summary(model3)
```


    Call:
    svyglm(formula = death_penalty ~ sex + age + education + race_minority + 
        Catholic + attend_num + Catholic * attend_num, design = anes_design, 
        family = quasibinomial(link = "logit"))

    Survey design:
    svydesign(data = anes_20, ids = ~V200015c, strata = ~V200015d, 
        weights = ~V200015b, nest = TRUE)

    Coefficients:
                        Estimate Std. Error t value Pr(>|t|)    
    (Intercept)          1.53048    0.19001    8.05  4.0e-10 ***
    sex2. Female        -0.22467    0.09678   -2.32   0.0251 *  
    age                  0.00539    0.00240    2.25   0.0298 *  
    education           -0.35463    0.04400   -8.06  3.9e-10 ***
    race_minority       -0.60556    0.09967   -6.08  2.8e-07 ***
    Catholic             0.75080    0.22359    3.36   0.0017 ** 
    attend_num           0.09007    0.04427    2.03   0.0481 *  
    Catholic:attend_num -0.34877    0.10414   -3.35   0.0017 ** 
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for quasibinomial family taken to be 1.007)

    Number of Fisher Scoring iterations: 4

For Catholics, increased attendence is associated with decreased support
for the death penalty.

The total effect of attendance on the log-odds of supporting the death
penalty for Catholics is the sum of the main effect of attendance
attend_num and the interaction term: 0.09007+(−0.34877)=−0.25870. This
negative combined effect means that, for Catholics, as attendance
increases, the support for the death penalty decreases.

For non-Catholics, the log-odds of supporting the death penalty increase
by 0.09007 for each unit increase in attendance. Among Catholics, the
log-odds of supporting the death penalty decrease by 0.2587 for each
unit increase in attendance, reflecting a reversal in the direction of
the relationship between attendance and support depending on religious
affiliation.

Converting any of these quantities into exponentiated coefficients – as
odds ratios – proceeds in the usual fashion. The combined or total
interaction effect is summed on the log-odds scale, then exponentiated
to interpret it as an odds ratio. The attendance total effect for
Catholics is 0.09007−0.34877=−0.2587, then exp(−0.2587)≈0.772. Thus each
unit increase in attendance decreases the odds of supporting the death
penalty by approximately 22.8 percent.

## Predicted probabilities

``` r
plot_model(model3, type = "pred", terms=c("attend_num", "Catholic"))
```

![](Linear-Models-Binary-Outcomes_files/figure-commonmark/pol-lmbo-7-1.png)

The graphic displays a ‘crossover’ interaction – while for non-Catholics
(an amorphous large group) support for the death penalty increases from
approximately 65 percent at the lowest (or non-attendance) of services
but increases to a little over 70 percent at weekly service. Among
Catholics there is a steep decline, roughly 18 percent from
non-attendance (73 percent support) to weekly attendance (about 55
percent) support.

## Key considerations in data preparation, model specification, and interpretation

In preparing data, formulating a model, estimating it, and interpreting
the results, there are a few key considerations to keep in mind.

The linearity assumption in the slopes relating X to log-odds of Y means
that for severely skewed independent variables, prior to estimation it
may be necessary to transform variables – such as the log
transformations in right-skewed measures reviewed in Chapter 5.
Different R packages provide tools for selecting appropriate
transformations; see Fox and Weisberg (2011) for a review.

Beyond being clear about whether the data at hand require estimation
with a complex survey estimator such as svyglm() versus glm(), potential
variables for inclusion in the model need to be scaled appropriately.
Determine whether the variables are scaled as continuous (numeric)
measures or categorical (factor) measures. For model specification,
avoid reinventing the wheel and base the model off the literature as
closely as possible. Existing theory provides a guide to the inclusion
of specific variables, ensuring that the model is based on established
knowledge. Once estimated, check the linearity between continuous
predictors and the dependent variable by inspecting residuals. If
multicollinearity is a potential concern, check the VIF. Always examine
residual plots, leverage plots, and influence measures to identify any
potential issues with the model.
