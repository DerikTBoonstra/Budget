library(shiny)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    #purchase table tr:last-child td {
      border: 2px solid #000;
      font-weight: bold;
    }
    #financing table tr:nth-last-child(2) td,
    #financing table tr:last-child td {
      border: 2px solid #000;
      font-weight: bold;
    }
  "))),
  titlePanel("Car Payment Calculator"),
  fluidRow(
    column(3,
           wellPanel(
             numericInput("price", "Vehicle Price", value = 30000, min = 0, step = 500),
             numericInput("down", "Down Payment", value = 6000, min = 0, step = 250),
             numericInput("term", "Term (months)", value = 48, min = 12, max = 84, step = 12),
             numericInput("apr", "APR (%)", value = 4.59, min = 0, max = 30, step = 0.01),
             numericInput("trade", "Trade-In Net Value", value = 0, min = 0, step = 250),
             checkboxInput("roll_ttl", "Finance TTL & fees", value = TRUE),
             numericInput("doc_fee", "Doc Fee", value = 225, min = 0, step = 25),
             checkboxInput("doc_included", "Doc fee already in price", value = FALSE)
           )
    ),
    column(5,
           h4("Purchase Price"),
           tableOutput("purchase")
    ),
    column(4,
           h4("Financing"),
           tableOutput("financing")
    )
  ),
  hr(),
  fluidRow(
    column(3,
           wellPanel(
             numericInput("gross", "Annual Gross Income", value = 82500, min = 0, step = 500),
             numericInput("insurance", "Monthly Insurance", value = 100, min = 0, step = 10)
           )
    ),
    column(9,
           h4(textOutput("rule_header")),
           tableOutput("rule")
    )
  )
)

server <- function(input, output) {
  
  calc <- reactive({
    price <- input$price
    doc_fee <- input$doc_fee
    trade <- input$trade
    down <- input$down
    r <- input$apr / 100 / 12
    n <- input$term
    
    doc_add <- if (input$doc_included) 0 else doc_fee
    
    taxable_price <- max(price + doc_add - trade, 0)
    sales_tax <- taxable_price * 0.0625
    ttl <- sales_tax + 100
    total_price <- taxable_price + ttl
    
    amount_financed <- if (input$roll_ttl) {
      max(total_price - down, 0)
    } else {
      max(taxable_price - down, 0)
    }
    
    payment <- if (r == 0) amount_financed / n else
      amount_financed * r / (1 - (1 + r)^(-n))
    
    list(price = price, doc_add = doc_add, trade = trade,
         taxable_price = taxable_price, ttl = ttl, total_price = total_price,
         down = down, amount_financed = amount_financed,
         payment = payment, total_interest = payment * n - amount_financed,
         total_paid = payment * n)
  })
  
  fmt <- function(x) paste0("$", formatC(round(x), format = "d", big.mark = ","))
  
  output$purchase <- renderTable({
    d <- calc()
    data.frame(
      Item = c("Car price", "Doc fee", "Trade-in", "Taxable car price",
               "TTL", "Total car price"),
      Amount = c(fmt(d$price), fmt(d$doc_add), fmt(-d$trade), fmt(d$taxable_price),
                 fmt(d$ttl), fmt(d$total_price))
    )
  }, align = "lr")
  
  output$financing <- renderTable({
    d <- calc()
    data.frame(
      Item = c("Total car price", "Down payment", "Amount financed",
               "Total interest", "Total of payments", "Monthly payment"),
      Amount = c(fmt(d$total_price), fmt(-d$down), fmt(d$amount_financed),
                 fmt(d$total_interest), fmt(d$total_paid), fmt(d$payment))
    )
  }, align = "lr")
  
  output$rule_header <- renderText({
    ceiling_10 <- input$gross / 12 * 0.10
    max_payment <- max(ceiling_10 - input$insurance, 0)
    paste0("20/4/10 Rule: ", fmt(max_payment))
  })
  
  output$rule <- renderTable({
    d <- calc()
    gross_monthly <- input$gross / 12
    
    down_pct <- (d$down + d$trade) / d$price * 100
    ceiling_10 <- gross_monthly * 0.10
    transport <- d$payment + input$insurance
    transport_pct <- transport / gross_monthly * 100
    
    tag <- function(ok) if (ok) "PASS" else "FAIL"
    
    data.frame(
      Rule = c("20% down", "4-year term", "10% of gross"),
      Actual = c(sprintf("%.1f%% (%s)", down_pct, fmt(d$down + d$trade)),
                 paste(input$term, "months"),
                 sprintf("%.1f%% (%s)", transport_pct, fmt(transport))),
      Status = c(tag(down_pct >= 20), tag(input$term <= 48), tag(transport <= ceiling_10))
    )
  }, align = "llc")
}

shinyApp(ui, server)