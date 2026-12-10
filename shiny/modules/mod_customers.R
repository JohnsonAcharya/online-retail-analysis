# ============================================================
# Module: Customer Performance Dashboard
# File: shiny/modules/mod_customers.R
# ============================================================


# ------------------------------------------------------------
# Customer Dashboard UI
# ------------------------------------------------------------

customers_ui <- function(id){
  ns <- NS(id)

  tagList(

    # Customer KPI Cards
    fluidRow(
      valueBoxOutput(ns("unique_customers"), width = 3),
      valueBoxOutput(ns("repeat_customers"), width = 3),
      valueBoxOutput(ns("average_orders"), width = 3),
      valueBoxOutput(ns("average_customer_revenue"), width = 3)
    ),

    fluidRow(
      box(
        title = "Customer Performance",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
       p(
         "Explore customer purchasing behavior, ",
         "revenue contribution, and repeat purchases."
       )
      )
    ),


    # --------------------------------------------------------
    # Top 10 Customers by Revenue
    # --------------------------------------------------------

    fluidRow(
      box(
        title = "Top 10 Customers by Revenue",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        plotOutput(
          ns("top_customers_revenue"),
          height = "450px"
        )
      )
    ),



    # --------------------------------------------------------
    # Customer Purchase Frequency
    # --------------------------------------------------------

    fluidRow(
      box(
        title = "Customer Purchase Frequency",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        plotOutput(
          ns("customer_purchase_frequency"),
          height = "400px"
        )
      )
    ),

    # --------------------------------------------------------
    # Customer Revenue Distribution
    # --------------------------------------------------------

    fluidRow(
      box(
        title = "Customer Revenue Distribution",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        plotOutput(
          ns("customer_revenue_distribution"),
          height = "400px"
        )
      )
    ),



    # --------------------------------------------------------
    # Top 10 Customers Performance Table
    # --------------------------------------------------------

    fluidRow(
      box(
        title = "Top 10 Customers — Performance Details",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tableOutput(
          ns("customer_performance_table")
        )
      )
    ),


    # --------------------------------------------------------
    # Key Customer Insights
    # --------------------------------------------------------

    fluidRow(
      box(
        title = "Key Customer Insights",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        uiOutput(
          ns("customer_insights")
        )
      )
    )


  )
}


# ------------------------------------------------------------
# Customer Dashboard Server
# ------------------------------------------------------------


customers_server <- function(id, data) {

  moduleServer(id, function(input, output, session) {

    # --------------------------------------------------------
    # 1. Merchandise Sales Filter
    # --------------------------------------------------------

    merchandise_sales_data <- reactive({

      data |>
        filter(
          !is_cancelled,
          quantity > 0,
          unit_price > 0,
          !is_cancelled_pair
        ) |>
        mutate(
          stock_code = stringr::str_to_upper(stock_code)
        ) |>
        anti_join(
          non_merchandise,
          by = "stock_code"
        )

    })


    # --------------------------------------------------------
    # 2. Customer Summary
    # --------------------------------------------------------

    customer_summary_data <- reactive({

      merchandise_sales_data() |>
        filter(!is.na(customer_id)) |>
        group_by(customer_id) |>
        summarise(

          total_orders = n_distinct(invoice_no),

          total_revenue = sum(
            sales_amount,
            na.rm = TRUE
          ),

          total_units = sum(
            quantity,
            na.rm = TRUE
          ),

          .groups = "drop"

        )

    })


    # --------------------------------------------------------
    # 3. Unique Customers KPI
    # --------------------------------------------------------

    output$unique_customers <- renderValueBox({

      total_customers <- nrow(customer_summary_data())

      valueBox(
        value = scales::comma(total_customers),
        subtitle = "Unique Customers",
        icon = icon("users"),
        color = "blue"
      )

    })


    # --------------------------------------------------------
    # 4. Repeat Customers KPI
    # --------------------------------------------------------

    output$repeat_customers <- renderValueBox({

      repeat_customers <- customer_summary_data() |>
        filter(total_orders > 1) |>
        nrow()

      valueBox(
        value = scales::comma(repeat_customers),
        subtitle = "Repeat Customers",
        icon = icon("user-check"),
        color = "green"
      )

    })


    # --------------------------------------------------------
    # 5. Average Orders per Customer KPI
    # --------------------------------------------------------

    output$average_orders <- renderValueBox({

      customer_data <- customer_summary_data()

      avg_orders <- if (nrow(customer_data) > 0) {
        mean(customer_data$total_orders)
      } else {
        0
      }

      valueBox(
        value = round(avg_orders, 2),
        subtitle = "Average Orders per Customer",
        icon = icon("shopping-cart"),
        color = "purple"
      )

    })


    # --------------------------------------------------------
    # 6. Average Revenue per Customer KPI
    # --------------------------------------------------------

    output$average_customer_revenue <- renderValueBox({

      customer_data <- customer_summary_data()

      avg_revenue <- if (nrow(customer_data) > 0) {
        mean(customer_data$total_revenue)
      } else {
        0
      }

      valueBox(
        value = scales::label_currency(
          prefix = "£",
          big.mark = ",",
          accuracy = 0.01
        )(avg_revenue),

        subtitle = "Average Revenue per Customer",
        icon = icon("sterling-sign"),
        color = "yellow"
      )

    })



    # --------------------------------------------------------
    # 7. Top 10 Customers by Revenue
    # --------------------------------------------------------

    output$top_customers_revenue <- renderPlot({

      top_customers <- customer_summary_data() |>
        arrange(desc(total_revenue)) |>
        slice_head(n = 10) |>
        mutate(
          customer_label = paste(
            "Customer",
            customer_id
          ),
          customer_label = forcats::fct_reorder(
            customer_label,
            total_revenue
          )
        )

      validate(
        need(
          nrow(top_customers) > 0,
          "No customer sales data is available."
        )
      )

      ggplot(
        top_customers,
        aes(
          x = total_revenue,
          y = customer_label
        )
      ) +

        geom_col() +

        scale_x_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ","
          )
        ) +

        labs(
          title = "Top 10 Customers by Revenue",
          subtitle = "Customers ranked by total merchandise revenue",
          x = "Total Revenue",
          y = NULL
        ) +

        theme_minimal() +

        theme(
          axis.text.y = element_text(size = 10),
          plot.title = element_text(face = "bold")
        )

    })



    # --------------------------------------------------------
    # 8. Customer Purchase Frequency
    # --------------------------------------------------------

    output$customer_purchase_frequency <- renderPlot({

      frequency_data <- customer_summary_data() |>
        count(
          total_orders,
          name = "customer_count"
        ) |>
        mutate(
          order_frequency = factor(
            total_orders,
            levels = sort(unique(total_orders))
          )
        )

      validate(
        need(
          nrow(frequency_data) > 0,
          "No customer purchase data is available."
        )
      )

      ggplot(
        frequency_data,
        aes(
          x = order_frequency,
          y = customer_count
        )
      ) +

        geom_col() +

        scale_y_continuous(
          labels = scales::label_comma()
        ) +

        labs(
          title = "Customer Purchase Frequency",
          subtitle = "Number of customers by distinct invoice count",
          x = "Number of Orders",
          y = "Number of Customers"
        ) +

        theme_minimal() +

        theme(
          axis.text.x = element_text(
            angle = 45,
            hjust = 1
          ),
          plot.title = element_text(face = "bold")
        )

    })


    # --------------------------------------------------------
    # 9. Customer Revenue Distribution
    # --------------------------------------------------------

    output$customer_revenue_distribution <- renderPlot({

      revenue_data <- customer_summary_data()

      validate(
        need(
          nrow(revenue_data) > 0,
          "No customer revenue data is available."
        ),
        need(
          all(revenue_data$total_revenue > 0),
          "Customer revenue must be positive for this log-scale chart."
        )
      )

      ggplot(
        revenue_data,
        aes(x = total_revenue)
      ) +

        geom_histogram(
          bins = 30,
          fill = "steelblue",
          color = "white",
          alpha = 0.85
        ) +

        scale_x_log10(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ","
          )
        ) +

        scale_y_continuous(
          labels = scales::label_comma()
        ) +

        labs(
          title = "Customer Revenue Distribution",
          subtitle = "Distribution of total revenue per customer (logarithmic X-axis)",
          x = "Total Customer Revenue (£) — Log Scale",
          y = "Number of Customers"
        ) +

        theme_minimal() +

        theme(
          plot.title = element_text(face = "bold")
        )

    })


    # --------------------------------------------------------
    # 10. Customer Performance Table
    # --------------------------------------------------------

    output$customer_performance_table <- renderTable({

      customer_summary_data() |>
        arrange(desc(total_revenue)) |>
        slice_head(n = 10) |>
        transmute(
          `Customer ID` = customer_id,
          `Total Orders` = total_orders,
          `Total Units` = total_units,
          `Total Revenue (£)` = round(total_revenue, 2),
          `Average Order Value (£)` = round(
            total_revenue / total_orders,
            2
          )
        )

    }, striped = TRUE, bordered = TRUE, hover = TRUE)



    # --------------------------------------------------------
    # 11. Key Customer Insights
    # --------------------------------------------------------

    output$customer_insights <- renderUI({

      summary_data <- customer_summary_data()

      validate(
        need(
          nrow(summary_data) > 0,
          "No customer data is available."
        )
      )

      # Highest Revenue Customer
      highest_revenue_customer <- summary_data |>
        slice_max(
          total_revenue,
          n = 1,
          with_ties = FALSE
        )

      # Highest Purchase Frequency Customer
      highest_frequency_customer <- summary_data |>
        slice_max(
          total_orders,
          n = 1,
          with_ties = FALSE
        )

      # Repeat Customer Count
      repeat_customer_count <- summary_data |>
        filter(total_orders > 1) |>
        nrow()

      # Repeat Customer Percentage
      repeat_customer_percentage <-
        repeat_customer_count / nrow(summary_data) * 100

      tagList(

        tags$p(
          tags$strong("Highest Revenue Customer: "),
          highest_revenue_customer$customer_id,
          " (",
          scales::label_currency(
            prefix = "£",
            big.mark = ","
          )(highest_revenue_customer$total_revenue),
          ")"
        ),

        tags$p(
          tags$strong("Most Frequent Customer: "),
          highest_frequency_customer$customer_id,
          " (",
          scales::comma(highest_frequency_customer$total_orders),
          " orders)"
        ),

        tags$p(
          tags$strong("Total Customers Analysed: "),
          scales::comma(nrow(summary_data))
        ),

        tags$p(
          tags$strong("Repeat Customers: "),
          scales::comma(repeat_customer_count),
          " (",
          round(repeat_customer_percentage, 2),
          "%)"
        )

      )

    })



  })

}
