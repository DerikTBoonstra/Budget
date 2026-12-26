library("tidyverse");library("qqplotr");theme_set(theme_minimal());library("patchwork")

tax_bracket <- tibble("rate" = c(.1, .12, .22, .24, .32, .35, .37), 
                      "lower" = c(0, 12400, 50400, 105700, 201775, 256225, 640600), 
                      "upper" = c(12400, 50400, 105700, 201775, 256225, 640600, Inf), 
                      "fixed" = cumsum(replace_na(lag((upper - lower) * rate), 0)))

annual_salary <- 82500
retirement_rate <- 0.0825
FICA_rate <- 0.0765
single_std_deduction <- 16100

retirement <- annual_salary* retirement_rate

taxable_income <- annual_salary - (retirement + single_std_deduction)
taxable_income

rate_idx <- which.max(taxable_income < tax_bracket$upper)

fed_tax <- with(tax_bracket, {
  (taxable_income - lower[rate_idx])*rate[rate_idx] + fixed[rate_idx]
})
fed_tax

FICA_deduction <- annual_salary*FICA_rate

(annual_salary - (retirement + fed_tax + FICA_deduction))/12
