
# ============================================================
# Cancellation Analysis Dashboard
# Module: mod_cancellations.R
# ============================================================


# ----------------------------
# 1. Dashboard UI
# ----------------------------

cancellations_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::h3("Cancellation Analysis Dashboard"),

    shiny::p(
      "Explore cancelled transactions, cancellation trends, ",
      "products, and country-level cancellation activity."
    ),

    # Cancellation KPI Cards
    shiny::fluidRow(

      valueBoxOutput(
        ns("cancelled_invoices"),
        width = 3
      ),

      valueBoxOutput(
        ns("cancelled_lines"),
        width = 3
      ),

      valueBoxOutput(
        ns("cancelled_value"),
        width = 3
      ),

      valueBoxOutput(
        ns("cancellation_rate"),
        width = 3
      ),


      # Monthly Cancellation Trends

      box(
        title = "Monthly Cancelled Invoices",
        status = "danger",
        solidHeader = TRUE,
        width = 6,

        plotOutput(
          ns("monthly_cancelled_invoices"),
          height = "300px"
        )
      ),

      box(
        title = "Monthly Cancelled Value",
        status = "warning",
        solidHeader = TRUE,
        width = 6,

        shiny::plotOutput(
          ns("monthly_cancelled_value"),
          height = "300px"
        )
      ),

      shiny::p(
        "Note: December 2011 contains partial-month data only, ",
        "through 9 December 2011."
      ),



      # Product Cancellation Analysis

      box(
        title = "Top 10 Cancelled Products by Value",
        status = "danger",
        solidHeader = TRUE,
        width = 12,

        plotOutput(
          ns("top_cancelled_products"),
          height = "450px"
        )
      ),



      # Country Cancellation Analysis

      shinydashboard::box(
        title = "Top 10 Countries by Cancelled Value",
        status = "danger",
        solidHeader = TRUE,
        width = 6,

        shiny::plotOutput(
          ns("country_cancellations"),
          height = "400px"
        )
      ),

      # Weekday Cancellation Analysis

      box(
        title = "Cancellations by Weekday",
        status = "warning",
        solidHeader = TRUE,
        width = 6,

        shiny::plotOutput(
          ns("weekday_cancellations"),
          height = "400px"
        )
      ),


      # Cancellation Performance Table

      box(
        title = "Country Cancellation Performance",
        status = "danger",
        solidHeader = TRUE,
        width = 12,

        shiny::tableOutput(
          ns("cancellation_performance_table")
        )
      ),

      # Automated Cancellation Insights

      box(
        title = "Automated Cancellation Insights",
        status = "info",
        solidHeader = TRUE,
        width = 12,

        shiny::uiOutput(
          ns("cancellation_insights")
        )
      )

    )


  )
}


# ----------------------------
# 2. Dashboard Server
# ----------------------------

cancellations_server <- function(id, data) {

  shiny::moduleServer(id, function(input, output, session) {

    # Dedicated cancellation dataset
    # Do not apply the merchandise-sales filter here.

    cancelled_data <- shiny::reactive({

      shiny::req(data)

      data |>
        dplyr::filter(is_cancelled)

    })



    # Monthly cancellation summary

    monthly_cancellation_data <- shiny::reactive({

      cancelled_data() |>
        dplyr::mutate(
          invoice_month = lubridate::floor_date(
            invoice_date,
            unit = "month"
          )
        ) |>
        dplyr::group_by(invoice_month) |>
        dplyr::summarise(

          cancelled_invoices = dplyr::n_distinct(
            invoice_no
          ),

          cancelled_value = sum(
            abs(sales_amount),
            na.rm = TRUE
          ),

          cancelled_lines = dplyr::n(),

          .groups = "drop"

        ) |>
        dplyr::arrange(invoice_month)

    })



    # Product cancellation summary

    product_cancellation_data <- shiny::reactive({

      cancelled_data() |>
        dplyr::mutate(
          description = dplyr::coalesce(
            as.character(description),
            "Unknown product"
          )
        ) |>
        dplyr::group_by(
          stock_code,
          description
        ) |>
        dplyr::summarise(

          cancelled_invoices = dplyr::n_distinct(
            invoice_no
          ),

          cancelled_lines = dplyr::n(),

          cancelled_quantity = sum(
            abs(quantity),
            na.rm = TRUE
          ),

          cancelled_value = sum(
            abs(sales_amount),
            na.rm = TRUE
          ),

          .groups = "drop"

        ) |>
        dplyr::mutate(
          product_label = paste(
            stock_code,
            description,
            sep = " - "
          )
        ) |>
        dplyr::arrange(
          dplyr::desc(cancelled_value)
        )

    })


    # Country cancellation summary

    country_cancellation_data <- shiny::reactive({

      cancelled_data() |>
        dplyr::mutate(
          country = dplyr::coalesce(
            as.character(country),
            "Unknown country"
          )
        ) |>
        dplyr::group_by(country) |>
        dplyr::summarise(

          cancelled_invoices = dplyr::n_distinct(
            invoice_no
          ),

          cancelled_lines = dplyr::n(),

          cancelled_quantity = sum(
            abs(quantity),
            na.rm = TRUE
          ),

          cancelled_value = sum(
            abs(sales_amount),
            na.rm = TRUE
          ),

          .groups = "drop"

        ) |>
        dplyr::arrange(
          dplyr::desc(cancelled_value)
        )

    })



    # Weekday cancellation summary

    weekday_cancellation_data <- shiny::reactive({

      cancelled_data() |>
        dplyr::mutate(
          weekday = lubridate::wday(
            invoice_date,
            label = TRUE,
            abbr = FALSE,
            week_start = 1
          )
        ) |>
        dplyr::filter(
          !is.na(weekday)
        ) |>
        dplyr::group_by(weekday) |>
        dplyr::summarise(

          cancelled_invoices = dplyr::n_distinct(
            invoice_no
          ),

          cancelled_lines = dplyr::n(),

          cancelled_value = sum(
            abs(sales_amount),
            na.rm = TRUE
          ),

          .groups = "drop"

        ) |>
        dplyr::arrange(weekday)

    })



    # Cancellation Performance Table Data

    cancellation_performance_table_data <- shiny::reactive({

      country_cancellation_data() |>

        dplyr::mutate(
          cancellation_contribution = if (
            sum(cancelled_value, na.rm = TRUE) > 0
          ) {
            cancelled_value /
              sum(cancelled_value, na.rm = TRUE) * 100
          } else {
            0
          }
        ) |>

        dplyr::arrange(
          dplyr::desc(cancelled_value)
        ) |>

        dplyr::transmute(

          Country = country,

          `Cancelled Invoices` = cancelled_invoices,

          `Cancelled Lines` = cancelled_lines,

          `Cancelled Quantity` = cancelled_quantity,

          `Cancelled Value (£)` = round(
            cancelled_value,
            2
          ),

          `Contribution (%)` = round(
            cancellation_contribution,
            2
          )

        )

    })



    # Render Cancellation Performance Table

    output$cancellation_performance_table <- shiny::renderTable({

      table_data <- cancellation_performance_table_data()

      shiny::validate(
        shiny::need(
          nrow(table_data) > 0,
          "No cancellation performance data available."
        )
      )

      table_data

    },

    striped = TRUE,
    bordered = TRUE,
    hover = TRUE,
    spacing = "s",
    digits = 2

    )


    # Automated Cancellation Insights

    cancellation_insights_data <- shiny::reactive({

      country_data <- country_cancellation_data()
      product_data <- product_cancellation_data()
      monthly_data <- monthly_cancellation_data()
      weekday_data <- weekday_cancellation_data()
      kpis <- cancellation_kpis()

      if (
        nrow(country_data) == 0 ||
        nrow(product_data) == 0 ||
        nrow(monthly_data) == 0 ||
        nrow(weekday_data) == 0
      ) {
        return(NULL)
      }

      top_country <- country_data |>
        dplyr::slice_max(
          cancelled_value,
          n = 1,
          with_ties = FALSE
        )

      top_product <- product_data |>
        dplyr::slice_max(
          cancelled_value,
          n = 1,
          with_ties = FALSE
        )

      top_month <- monthly_data |>
        dplyr::slice_max(
          cancelled_value,
          n = 1,
          with_ties = FALSE
        )

      top_weekday <- weekday_data |>
        dplyr::slice_max(
          cancelled_invoices,
          n = 1,
          with_ties = FALSE
        )

      country_contribution <- if (
        kpis$cancelled_value > 0
      ) {
        top_country$cancelled_value /
          kpis$cancelled_value * 100
      } else {
        0
      }

      list(

        total_cancelled_invoices =
          kpis$cancelled_invoices,

        total_cancelled_lines =
          kpis$cancelled_lines,

        total_cancelled_value =
          kpis$cancelled_value,

        top_country =
          top_country$country[[1]],

        top_country_value =
          top_country$cancelled_value[[1]],

        top_country_contribution =
          country_contribution,

        top_product =
          top_product$product_label[[1]],

        top_product_value =
          top_product$cancelled_value[[1]],

        top_month =
          format(
            top_month$invoice_month[[1]],
            "%B %Y"
          ),

        top_month_value =
          top_month$cancelled_value[[1]],

        top_weekday =
          as.character(top_weekday$weekday[[1]]),

        top_weekday_invoices =
          top_weekday$cancelled_invoices[[1]]

      )

    })



    # Render Automated Cancellation Insights

    output$cancellation_insights <- shiny::renderUI({

      insights <- cancellation_insights_data()

      shiny::validate(
        shiny::need(
          !is.null(insights),
          "Insufficient cancellation data to generate insights."
        )
      )

      shiny::tagList(

        shiny::tags$ul(

          shiny::tags$li(
            shiny::strong("Total cancellations: "),
            paste(
              scales::comma(
                insights$total_cancelled_invoices
              ),
              "cancelled invoices across",
              scales::comma(
                insights$total_cancelled_lines
              ),
              "transaction lines."
            )
          ),

          shiny::tags$li(
            shiny::strong("Cancelled value: "),
            paste0(
              "£",
              scales::comma(
                round(insights$total_cancelled_value, 2)
              ),
              " in cancelled transaction value."
            )
          ),

          shiny::tags$li(
            shiny::strong("Leading country: "),
            paste0(
              insights$top_country,
              " contributed £",
              scales::comma(
                round(insights$top_country_value, 2)
              ),
              " (",
              round(
                insights$top_country_contribution,
                2
              ),
              "% of cancelled value)."
            )
          ),

          shiny::tags$li(
            shiny::strong("Leading product: "),
            paste0(
              insights$top_product,
              " recorded £",
              scales::comma(
                round(insights$top_product_value, 2)
              ),
              " in cancelled value."
            )
          ),

          shiny::tags$li(
            shiny::strong("Peak cancellation month: "),
            paste0(
              insights$top_month,
              " recorded £",
              scales::comma(
                round(insights$top_month_value, 2)
              ),
              " in cancelled value."
            )
          ),

          shiny::tags$li(
            shiny::strong("Peak cancellation weekday: "),
            paste0(
              insights$top_weekday,
              " recorded ",
              scales::comma(
                insights$top_weekday_invoices
              ),
              " cancelled invoices."
            )
          )

        )

      )

    })


    # Weekday Cancellation Chart

    output$weekday_cancellations <- shiny::renderPlot({

      weekday_data <- weekday_cancellation_data()

      shiny::validate(
        shiny::need(
          nrow(weekday_data) > 0,
          "No weekday cancellation data available."
        )
      )

      ggplot2::ggplot(
        weekday_data,
        ggplot2::aes(
          x = weekday,
          y = cancelled_invoices
        )
      ) +

        ggplot2::geom_col(
          fill = "#E67E22",
          width = 0.7
        ) +

        ggplot2::scale_y_continuous(
          labels = scales::label_comma()
        ) +

        ggplot2::labs(
          x = "Weekday",
          y = "Cancelled Invoices",
          title = "Cancelled Invoices by Weekday"
        ) +

        ggplot2::theme_minimal() +

        ggplot2::theme(
          plot.title = ggplot2::element_text(
            face = "bold"
          ),
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          )
        )

    })


    # Country Cancellation Chart

    output$country_cancellations <- shiny::renderPlot({

      country_data <- country_cancellation_data() |>
        dplyr::slice_max(
          order_by = cancelled_value,
          n = 10,
          with_ties = FALSE
        )

      shiny::validate(
        shiny::need(
          nrow(country_data) > 0,
          "No country cancellation data available."
        )
      )

      ggplot2::ggplot(
        country_data,
        ggplot2::aes(
          x = reorder(country, cancelled_value),
          y = cancelled_value
        )
      ) +

        ggplot2::geom_col(
          fill = "#C0392B",
          width = 0.7
        ) +

        ggplot2::coord_flip() +

        ggplot2::scale_y_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ",",
            accuracy = 1
          )
        ) +

        ggplot2::labs(
          x = NULL,
          y = "Cancelled Value (£)",
          title = "Top 10 Countries by Cancelled Value"
        ) +

        ggplot2::theme_minimal() +

        ggplot2::theme(
          plot.title = ggplot2::element_text(
            face = "bold"
          )
        )

    })


    # Top 10 Cancelled Products Chart

    output$top_cancelled_products <- shiny::renderPlot({

      product_data <- product_cancellation_data() |>
        dplyr::slice_max(
          order_by = cancelled_value,
          n = 10,
          with_ties = FALSE
        )

      shiny::validate(
        shiny::need(
          nrow(product_data) > 0,
          "No product cancellation data available."
        )
      )

      ggplot2::ggplot(
        product_data,
        ggplot2::aes(
          x = reorder(
            product_label,
            cancelled_value
          ),
          y = cancelled_value
        )
      ) +

        ggplot2::geom_col(
          fill = "#C0392B",
          width = 0.7
        ) +

        ggplot2::coord_flip() +

        ggplot2::scale_y_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ",",
            accuracy = 1
          )
        ) +

        ggplot2::labs(
          x = NULL,
          y = "Cancelled Value (£)",
          title = "Top 10 Products by Cancelled Value"
        ) +

        ggplot2::theme_minimal() +

        ggplot2::theme(
          plot.title = ggplot2::element_text(
            face = "bold"
          ),
          axis.text.y = ggplot2::element_text(
            size = 9
          )
        )

    })



    # Monthly Cancelled Invoices Chart

    output$monthly_cancelled_invoices <- shiny::renderPlot({

      monthly_data <- monthly_cancellation_data()

      shiny::validate(
        shiny::need(
          nrow(monthly_data) > 0,
          "No cancellation data available."
        )
      )

      ggplot2::ggplot(
        monthly_data,
        ggplot2::aes(
          x = invoice_month,
          y = cancelled_invoices
        )
      ) +

        ggplot2::geom_line(
          color = "#C0392B",
          linewidth = 1
        ) +

        ggplot2::geom_point(
          color = "#C0392B",
          size = 2
        ) +

        ggplot2::scale_x_date(
          date_breaks = "1 month",
          date_labels = "%b %Y"
        ) +

        ggplot2::scale_y_continuous(
          labels = scales::label_comma()
        ) +

        ggplot2::labs(
          x = NULL,
          y = "Cancelled Invoices",
          title = "Monthly Cancellation Volume"
        ) +

        ggplot2::theme_minimal() +

        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          ),
          plot.title = ggplot2::element_text(
            face = "bold"
          )
        )

    })



    # Monthly Cancelled Value Chart

    output$monthly_cancelled_value <- shiny::renderPlot({

      monthly_data <- monthly_cancellation_data()

      shiny::validate(
        shiny::need(
          nrow(monthly_data) > 0,
          "No cancellation data available."
        )
      )

      ggplot2::ggplot(
        monthly_data,
        ggplot2::aes(
          x = invoice_month,
          y = cancelled_value
        )
      ) +

        ggplot2::geom_line(
          color = "#E67E22",
          linewidth = 1
        ) +

        ggplot2::geom_point(
          color = "#E67E22",
          size = 2
        ) +

        ggplot2::scale_x_date(
          date_breaks = "1 month",
          date_labels = "%b %Y"
        ) +

        ggplot2::scale_y_continuous(
          labels = scales::label_currency(
            prefix = "£",
            big.mark = ",",
            accuracy = 1
          )
        ) +

        ggplot2::labs(
          x = NULL,
          y = "Cancelled Value (£)",
          title = "Monthly Cancellation Value"
        ) +

        ggplot2::theme_minimal() +

        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          ),
          plot.title = ggplot2::element_text(
            face = "bold"
          )
        )

    })



    # Cancellation KPI calculations

    cancellation_kpis <- shiny::reactive({

      cancelled <- cancelled_data()

      total_invoices <- dplyr::n_distinct(
        data$invoice_no,
        na.rm = TRUE
      )

      cancelled_invoices <- dplyr::n_distinct(
        cancelled$invoice_no,
        na.rm = TRUE
      )

      cancelled_lines <- nrow(cancelled)

      cancelled_value <- sum(
        abs(cancelled$sales_amount),
        na.rm = TRUE
      )

      cancellation_rate <- if (total_invoices > 0) {
        (cancelled_invoices / total_invoices) * 100
      } else {
        0
      }

      list(
        cancelled_invoices = cancelled_invoices,
        cancelled_lines = cancelled_lines,
        cancelled_value = cancelled_value,
        cancellation_rate = cancellation_rate
      )

    })



    # 1. Cancelled Invoices

    output$cancelled_invoices <- shinydashboard::renderValueBox({

      kpi <- cancellation_kpis()

      shinydashboard::valueBox(
        value = scales::comma(
          kpi$cancelled_invoices
        ),
        subtitle = "Cancelled Invoices",
        icon = shiny::icon("file-invoice"),
        color = "red"
      )

    })


    # 2. Cancelled Lines

    output$cancelled_lines <- shinydashboard::renderValueBox({

      kpi <- cancellation_kpis()

      shinydashboard::valueBox(
        value = scales::comma(
          kpi$cancelled_lines
        ),
        subtitle = "Cancelled Lines",
        icon = shiny::icon("list"),
        color = "yellow"
      )

    })


    # 3. Cancelled Value

    output$cancelled_value <- shinydashboard::renderValueBox({

      kpi <- cancellation_kpis()

      shinydashboard::valueBox(
        value = scales::label_currency(
          prefix = "£",
          big.mark = ",",
          accuracy = 0.01
        )(kpi$cancelled_value),
        subtitle = "Cancelled Value",
        icon = shiny::icon("sterling-sign"),
        color = "purple"
      )

    })


    # 4. Cancellation Rate

    output$cancellation_rate <- shinydashboard::renderValueBox({

      kpi <- cancellation_kpis()

      shinydashboard::valueBox(
        value = paste0(
          round(kpi$cancellation_rate, 2),
          "%"
        ),
        subtitle = "Cancellation Rate",
        icon = shiny::icon("percent"),
        color = "blue"
      )

    })



    # Return the reactive dataset for use
    # in subsequent dashboard development steps.

    return(
      list(
        cancelled_data = cancelled_data,
        cancellation_kpis = cancellation_kpis,
        monthly_cancellation_data = monthly_cancellation_data,
        product_cancellation_data = product_cancellation_data,
        country_cancellation_data = country_cancellation_data,
        weekday_cancellation_data = weekday_cancellation_data,
        cancellation_performance_table_data =
          cancellation_performance_table_data,
        cancellation_insights_data =
          cancellation_insights_data
      )
    )



  })

}
