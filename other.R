library(shiny)
library(tidyverse)

tax_bracket <- tibble("rate" = c(.1, .12, .22, .24, .32, .35, .37), 
                      "lower" = c(0, 12400, 50400, 105700, 201775, 256225, 640600), 
                      "upper" = c(12400, 50400, 105700, 201775, 256225, 640600, Inf), 
                      "fixed" = cumsum(replace_na(lag((upper - lower) * rate), 0)))

FICA_rate <- 0.0765
single_std_deduction <- 16100

theme_set(theme_minimal())

ui <- fluidPage(
  tags$head(tags$style(HTML("
    #summary table tr:last-child td {
      border: 2px solid #000;
      font-weight: bold;
    }
    #summary table {
      font-size: 16px;
    }
    #brackets table {
      font-size: 11px;
    }
    #brackets table td, #brackets table th {
      padding: 3px 6px;
    }
  "))),
  titlePanel("Salary Budget"),
  fluidRow(
    column(3,
           wellPanel(
             numericInput("annual_salary", "Annual Salary", value = 82500, min = 0, step = 500),
             numericInput("retirement_rate", "Retirement Rate (%)", value = 6.65, min = 0, max = 100, step = 0.05)
           )
    ),
    column(6,
           h4("Deductions"),
           tableOutput("summary")
    ),
    column(3,
           h5("Tax Brackets"),
           tableOutput("brackets")
    )
  ),
  hr(),
  fluidRow(
    column(3,
           wellPanel(
             numericInput("employer_rate", "Employer Contribution (%)", value = 8.5, min = 0, max = 100, step = 0.05),
             numericInput("years", "Years", value = 30, min = 1, max = 50, step = 1),
             numericInput("return_rate", "Annual Return (%)", value = 10, min = 0, max = 20, step = 0.5),
             numericInput("raise_rate", "Annual Raise (%)", value = 2, min = 0, max = 20, step = 0.5)
           )
    ),
    column(9,
           h4("Projected Retirement Balance"),
           plotOutput("retirement_plot", height = "400px")
    )
  )
)

server <- function(input, output) {
  
  calc <- reactive({
    annual_salary <- input$annual_salary
    retirement_rate <- input$retirement_rate / 100
    
    retirement <- annual_salary * retirement_rate
    taxable_income <- annual_salary - (retirement + single_std_deduction)
    
    rate_idx <- which.max(taxable_income < tax_bracket$upper)
    fed_tax <- with(tax_bracket, {
      (taxable_income - lower[rate_idx]) * rate[rate_idx] + fixed[rate_idx]
    })
    fed_tax <- max(fed_tax, 0)
    
    FICA_deduction <- annual_salary * FICA_rate
    net <- annual_salary - (retirement + fed_tax + FICA_deduction)
    
    tibble(
      Item = c("Gross",
               sprintf("Retirement (%.2f%%)", input$retirement_rate),
               "Federal income tax",
               "FICA (7.65%)",
               "Net take-home"),
      Annual = c(annual_salary, retirement, fed_tax, FICA_deduction, net)
    ) |>
      mutate(Monthly = Annual / 12,
             across(c(Annual, Monthly), ~ paste0("$", formatC(round(.x), format = "d", big.mark = ","))))
  })
  
  projection <- reactive({
    n <- input$years
    r <- input$return_rate / 100
    g <- input$raise_rate / 100
    emp_rate <- input$retirement_rate / 100
    er_rate <- input$employer_rate / 100
    
    salary <- input$annual_salary * (1 + g)^(0:(n - 1))
    emp_contrib <- salary * emp_rate
    er_contrib <- salary * er_rate
    
    bal_emp <- numeric(n); bal_er <- numeric(n)
    for (i in seq_len(n)) {
      prev_emp <- if (i == 1) 0 else bal_emp[i - 1]
      prev_er  <- if (i == 1) 0 else bal_er[i - 1]
      bal_emp[i] <- prev_emp * (1 + r) + emp_contrib[i]
      bal_er[i]  <- prev_er  * (1 + r) + er_contrib[i]
    }
    
    tibble(
      Year = rep(1:n, 3),
      Source = rep(c("Your contributions", "Employer contributions", "Investment growth"), each = n),
      Value = c(cumsum(emp_contrib),
                cumsum(er_contrib),
                (bal_emp + bal_er) - cumsum(emp_contrib) - cumsum(er_contrib))
    ) |>
      mutate(Source = factor(Source, levels = c("Your contributions", "Employer contributions", "Investment growth")))
  })
  
  output$summary <- renderTable({ calc() }, align = "lrr")
  
  output$brackets <- renderTable({
    tax_bracket |>
      mutate(rate = paste0(rate * 100, "%"),
             lower = formatC(lower, format = "d", big.mark = ","),
             upper = ifelse(is.infinite(upper), "—", formatC(upper, format = "d", big.mark = ",")),
             fixed = paste0("$", formatC(round(fixed), format = "d", big.mark = ",")))
  }, align = "lrrr")
  
  output$retirement_plot <- renderPlot({
    d <- projection()
    total <- d |> group_by(Year) |> summarise(Value = sum(Value)) |> slice_max(Year)
    
    ggplot(d, aes(Year, Value, fill = Source)) +
      geom_area(alpha = 0.85) +
      scale_y_continuous(labels = scales::label_dollar(scale = 1e-3, suffix = "K")) +
      scale_fill_manual(values = c("Your contributions" = "#4C72B0",
                                   "Employer contributions" = "#55A868",
                                   "Investment growth" = "#C44E52")) +
      labs(x = "Years of Service", y = NULL, fill = NULL,
           subtitle = paste0("Balance after ", max(d$Year), " years: $",
                             formatC(round(total$Value), format = "d", big.mark = ","))) +
      theme(legend.position = "bottom",
            plot.subtitle = element_text(size = 16))
  })
}

shinyApp(ui, server)