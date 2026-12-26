---
title: Fixture linear model
description: Fixture math beside currency.
author: pi
editor: lam
date: 2026-09-05T08:15:30.999Z
tags:
  - statistics
  - R
---
## Model

The slope $\beta_1$ and the error $\epsilon_i$ appear inline. A licence costs
$50 per seat, or $1.50 to $7 per dollar saved.

$$
y_i = \beta_0 + \beta_1 x_i + \epsilon_i
$$

```r
fit <- lm(df$y ~ df$x)
```

| Quantity | Value |
|---|---|
| Conditional | $p(x|y)$ |
| Ratio | $\frac{p(x|y)}{p(y)}$ |
| Label | $\text{a|b}$ |

```{r}
summary(fit)
```

```{python echo=FALSE}
print("invented")
```

- ```{r}
  plot(fit)
  ```

Cost per outcome: see [[fixture-survey-costs|the cost sheet]] [@fixture2024].
