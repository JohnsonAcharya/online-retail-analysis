
# ============================================================
# Module: Country Performance Dashboard
# File: mod_countries.R
# Phase: 5.6.1
# ============================================================

# -----------------------------
# UI
# -----------------------------

countries_ui <- function(id) {

  ns <- NS(id)

  tagList(

    h2("Country Performance Dashboard"),

    p(
      "Explore sales performance, customer activity, ",
      "and order trends across countries."
    ),

    fluidRow(

      valueBoxOutput(
        ns("total_countries"),
        width = 3
      ),

      valueBoxOutput(
        ns("total_revenue"),
        width = 3
      ),

      valueBoxOutput(
        ns("total_orders"),
        width = 3
      ),

      valueBoxOutput(
        ns("unique_customers"),
        width = 3
      )

    ),

    # Country Revenue and Orders Charts

    fluidRow(

      box(
        title = "Top 10 Countries by Revenue",
        status = "primary",
        solidHeader = TRUE,
        width = 6,

        plotOutput(
          ns("country_revenue_plot"),
          height = "450px"
        )
      ),

      box(
        title = "Top 10 Countries by Orders",
        status = "success",
        solidHeader = TRUE,
        width = 6,

        plotOutput(
          ns("country_orders_plot"),
          height = "450px"
        )
      )

    ),


    # Country Comparison Charts

    fluidRow(

      box(
        title = "Revenue vs. Customers by Country",
        status = "primary",
        solidHeader = TRUE,
        width = 6,

        plotOutput(
          ns("country_revenue_customers"),
          height = "450px"
        )
      ),

      box(
        title = "Average Order Value by Country",
        status = "info",
        solidHeader = TRUE,
        width = 6,

        plotOutput(
          ns("country_average_order_value"),
          height = "450px"
        )
      )

    ),


    # Country Performance Table

    fluidRow(

      box(
        title = "Country Performance Summary",
        status = "primary",
        solidHeader = TRUE,
        width = 12,

        p(
          "Country-level sales, customer and order performance."
        ),

        tableOutput(
          ns("country_performance_table")
        )
      )

    ),


    # Country Business Insights

    fluidRow(

      box(
        title = "Key Country Insights",
        status = "success",
        solidHeader = TRUE,
        width = 12,

        uiOutput(
          ns("country_insights")
        )
      )

    )



  )
}



# -----------------------------
# Server
# -----------------------------

countries_server <- function(id, data) {

  moduleServer(id, function(input, output, session) {

    # 1. Merchandise sales data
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



    # 2. Country summary

    country_summary_data <- reactive({

      merchandise_sales_data() |>
        group_by(country) |>
        summarise(

          total_orders = n_distinct(invoice_no),

          total_revenue = sum(
            sales_amount,
            na.rm = TRUE
          ),

          unique_customers = n_distinct(
            customer_id[!is.na(customer_id)]
          ),

          total_units = sum(
            quantity,
            na.rm = TRUE
          ),

          .groups = "drop"

        )

    })



    # 3. KPI: Total Countries
    output$total_countries <- renderValueBox({

      valueBox(

        value = n_distinct(
          country_summary_data()$country
        ),

        subtitle = "Total Countries",

        icon = icon("globe"),

        color = "blue"

      )

    })


    # 4. KPI: Total Revenue
    output$total_revenue <- renderValueBox({

      total_revenue <- sum(
        country_summary_data()$total_revenue,
        na.rm = TRUE
      )

      valueBox(

        value = scales::label_currency(
          prefix = "£",
          big.mark = ",",
          accuracy = 1
        )(total_revenue),

        subtitle = "Total Revenue",

        icon = icon("sterling-sign"),

        color = "green"

      )

    })


    # 5. KPI: Total Orders
    output$total_orders <- renderValueBox({

      total_orders <- n_distinct(
        merchandise_sales_data()$invoice_no
      )

      valueBox(

        value = scales::label_comma()(total_orders),

        subtitle = "Total Orders",

        icon = icon("shopping-cart"),

        color = "purple"

      )

    })


    # 6. KPI: Unique Customers
    output$unique_customers <- renderValueBox({

      unique_customers <- n_distinct(
        merchandise_sales_data()$customer_id,
        na.rm = TRUE
      )

      valueBox(

        value = scales::label_comma()(unique_customers),

        subtitle = "Unique Customers",

        icon = icon("users"),

        color = "yellow"

      )

    })



    # 7. Top 10 Countries by Revenue

    output$country_revenue_plot <- renderPlot({

      top_countries <- country_summary_data() |>
        arrange(desc(total_revenue)) |>
        slice_head(n = 10) |>
        mutate(
          country = forcats::fct_reorder(
            country,
            total_revenue
          )
        )

      validate(
        need(
          nrow(top_countries) > 0,
          "No country revenue data is available."
        )
      )

      ggplot(
        top_countries,
        aes(
          x = total_revenue,
          y = country
        )
      ) +

        geom_col(
          fill = "steelblue"
        ) +

        scale_x_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ","
          )
        ) +

        labs(
          title = "Top 10 Countries by Revenue",
          subtitle = "Countries ranked by total merchandise revenue",
          x = "Total Revenue (£)",
          y = NULL
        ) +

        theme_minimal() +

        theme(
          axis.text.y = element_text(size = 10),
          plot.title = element_text(face = "bold")
        )

    })


    # 8. Top 10 Countries by Orders

    output$country_orders_plot <- renderPlot({

      top_countries <- country_summary_data() |>
        arrange(desc(total_orders)) |>
        slice_head(n = 10) |>
        mutate(
          country = forcats::fct_reorder(
            country,
            total_orders
          )
        )

      validate(
        need(
          nrow(top_countries) > 0,
          "No country order data is available."
        )
      )

      ggplot(
        top_countries,
        aes(
          x = total_orders,
          y = country
        )
      ) +

        geom_col(
          fill = "seagreen"
        ) +

        scale_x_continuous(
          labels = scales::label_comma()
        ) +

        labs(
          title = "Top 10 Countries by Orders",
          subtitle = "Countries ranked by distinct invoice count",
          x = "Total Orders",
          y = NULL
        ) +

        theme_minimal() +

        theme(
          axis.text.y = element_text(size = 10),
          plot.title = element_text(face = "bold")
        )

    })



    # 9. Revenue vs. Customers by Country

    output$country_revenue_customers <- renderPlot({

      comparison_data <- country_summary_data()

      validate(
        need(
          nrow(comparison_data) > 0,
          "No country comparison data is available."
        )
      )

      ggplot(
        comparison_data,
        aes(
          x = unique_customers,
          y = total_revenue
        )
      ) +

        geom_point(
          color = "steelblue",
          size = 3,
          alpha = 0.75
        ) +

        scale_x_continuous(
          labels = scales::label_comma()
        ) +

        scale_y_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ","
          )
        ) +

        labs(
          title = "Revenue vs. Customers by Country",
          subtitle = "Relationship between customer count and merchandise revenue",
          x = "Unique Customers",
          y = "Total Revenue (£)"
        ) +

        theme_minimal() +

        theme(
          plot.title = element_text(face = "bold")
        )

    })


    # 10. Average Order Value by Country

    output$country_average_order_value <- renderPlot({

      aov_data <- country_summary_data() |>
        mutate(
          average_order_value = total_revenue / total_orders
        ) |>
        arrange(desc(average_order_value)) |>
        slice_head(n = 10) |>
        mutate(
          country = forcats::fct_reorder(
            country,
            average_order_value
          )
        )

      validate(
        need(
          nrow(aov_data) > 0,
          "No average order value data is available."
        )
      )

      ggplot(
        aov_data,
        aes(
          x = average_order_value,
          y = country
        )
      ) +

        geom_col(
          fill = "darkorange"
        ) +

        scale_x_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ","
          )
        ) +

        labs(
          title = "Top 10 Countries by Average Order Value",
          subtitle = "Average merchandise revenue per distinct invoice",
          x = "Average Order Value (£)",
          y = NULL
        ) +

        theme_minimal() +

        theme(
          axis.text.y = element_text(size = 10),
          plot.title = element_text(face = "bold")
        )

    })



    # 11. Country Performance Table

    output$country_performance_table <- renderTable({

      country_summary_data() |>
        mutate(

          average_order_value = total_revenue / total_orders

        ) |>
        arrange(desc(total_revenue)) |>
        transmute(

          Country = country,

          `Total Orders` = total_orders,

          `Unique Customers` = unique_customers,

          `Total Units Sold` = total_units,

          `Total Revenue (£)` = round(
            total_revenue,
            2
          ),

          `Average Order Value (£)` = round(
            average_order_value,
            2
          )

        )

    },
    striped = TRUE,
    bordered = TRUE,
    hover = TRUE,
    rownames = FALSE
    )



    # 12. Automated Country Insights

    output$country_insights <- renderUI({

      summary <- country_summary_data()

      validate(
        need(
          nrow(summary) > 0,
          "No country performance data is available."
        )
      )

      # Calculate average order value
      summary <- summary |>
        mutate(
          average_order_value = total_revenue / total_orders
        )

      # Highest revenue country
      top_revenue <- summary |>
        slice_max(
          total_revenue,
          n = 1,
          with_ties = FALSE
        )

      # Highest order country
      top_orders <- summary |>
        slice_max(
          total_orders,
          n = 1,
          with_ties = FALSE
        )

      # Highest customer country
      top_customers <- summary |>
        slice_max(
          unique_customers,
          n = 1,
          with_ties = FALSE
        )

      # Highest AOV country
      top_aov <- summary |>
        slice_max(
          average_order_value,
          n = 1,
          with_ties = FALSE
        )

      # Revenue contribution
      total_revenue <- sum(
        summary$total_revenue,
        na.rm = TRUE
      )

      revenue_contribution <- (
        top_revenue$total_revenue / total_revenue
      ) * 100

      tagList(

        h4("Leading Country by Revenue"),

        p(
          strong(top_revenue$country),
          " generates ",
          scales::label_currency(
            prefix = "£",
            big.mark = ",",
            accuracy = 1
          )(top_revenue$total_revenue),
          " in merchandise revenue."
        ),

        hr(),

        h4("Leading Country by Orders"),

        p(
          strong(top_orders$country),
          " has ",
          scales::label_comma()(top_orders$total_orders),
          " distinct orders."
        ),

        hr(),

        h4("Leading Country by Customers"),

        p(
          strong(top_customers$country),
          " has ",
          scales::label_comma()(
            top_customers$unique_customers
          ),
          " unique customers."
        ),

        hr(),

        h4("Highest Average Order Value"),

        p(
          strong(top_aov$country),
          " has an average order value of ",
          scales::label_currency(
            prefix = "£",
            big.mark = ",",
            accuracy = 0.01
          )(top_aov$average_order_value),
          "."
        ),

        hr(),

        h4("Leading Country Revenue Contribution"),

        p(
          strong(top_revenue$country),
          " contributes ",
          round(revenue_contribution, 2),
          "% of total merchandise revenue."
        )

      )

    })


  })

}
