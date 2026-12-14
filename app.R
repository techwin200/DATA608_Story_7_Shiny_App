# Story 7: Who Shops at Instacart? An interactive customer segmentation
# Kerwin Charles, DATA 608
#
# Run locally:  shiny::runApp()   (from this folder)
# Data: data/instacart_app.rds, built from the Story 6 Instacart files by prepare_data.R

# Install any missing packages the first time the app runs locally. On Posit Connect
# Cloud the packages come from manifest.json, so nothing is installed here.
required_packages <- c("shiny", "bslib", "dplyr", "tidyr", "ggplot2", "plotly", "DT")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  if (is.na(getOption("repos")["CRAN"]) || getOption("repos")["CRAN"] == "@CRAN@") {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages)
}

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

# The app's data ships with the app. If it's missing, rebuild it from the original
# Instacart data (prepare_data.R downloads it from the course repository).
if (!file.exists("data/instacart_app.rds")) source("prepare_data.R")
app <- readRDS("data/instacart_app.rds")
cust <- app$customers
scores <- app$scores
shares <- app$counts / rowSums(app$counts)
facts <- app$facts
summ <- app$summary_full

pct <- function(x, d = 0) paste0(formatC(100 * x, format = "f", digits = d), "%")
f0 <- function(x) format(round(x), big.mark = ",", trim = TRUE)

# Okabe-Ito colors, distinct for the common forms of color blindness
okabe <- c("#0072B2", "#009E73", "#D55E00", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000")
story_colors <- c("Family staples" = "#0072B2", "Home cooks" = "#009E73", "Freezer & convenience" = "#D55E00",
                  "Drinks, snacks & household" = "#CC79A7", "Produce top-up" = "#E69F00", "Light users" = "#9a9a9a")

measures <- c("Orders in the year" = "n_orders", "Items per order" = "basket",
              "Days between orders" = "gap", "Organic share of items" = "organic",
              "Weekend share of items" = "weekend", "Items in the year" = "items")
is_share <- function(m) m %in% c("organic", "weekend")

# ---- Clustering --------------------------------------------------------------
# k = 5 starts from the Story 6 cluster centers (found on all 176,629 customers), so the
# default view reproduces the story's segments. Other k values are fitted fresh.
run_clusters <- function(k) {
  X <- scores
  if (k == 5) {
    km <- kmeans(X, centers = app$centers5, iter.max = 100, algorithm = "Lloyd")
  } else {
    set.seed(608)
    km <- kmeans(X, centers = k, nstart = 10, iter.max = 200, algorithm = "Lloyd")
  }
  # Lift: each cluster's aisle share relative to the average customer
  lift <- sapply(seq_len(k), function(c) colMeans(shares[km$cluster == c, , drop = FALSE]) / app$overall_share)
  common <- app$overall_share > 0.004
  sig <- apply(lift, 2, function(l) names(which.max(l * common)))
  # Order clusters by size so colors are stable and the biggest comes first
  sizes <- tabulate(km$cluster, k)
  ord <- order(-sizes)
  labels <- character(k)
  labels[ord] <- if (k == 5) app$story_names[ord] else paste0("C", seq_len(k), ": ", sig[ord])
  list(cluster = factor(labels[km$cluster], levels = labels[ord]), lift = lift[, ord, drop = FALSE],
       labels = labels[ord], sizes = sizes[ord], k = k)
}

clusters_story <- run_clusters(5)

cluster_colors <- function(cl) {
  if (cl$k == 5) story_colors[cl$labels] else setNames(okabe[seq_len(cl$k)], cl$labels)
}

# ---- UI ----------------------------------------------------------------------
theme <- bs_theme(version = 5, bootswatch = "flatly")

overview_tab <- nav_panel(
  "Overview",
  layout_columns(
    col_widths = c(12),
    card(
      card_header(h4("Five ways of shopping, and a few customers who buy most of the groceries")),
      p(HTML(paste0(
        "Instacart's ", f0(facts$n_customers), " customers in this data placed ", f0(facts$n_orders),
        " orders in a year. Grouping them by <b>what</b> they buy reveals five shopping styles, which differ just as much in ",
        "<b>how often</b> and <b>how much</b> they buy. <b>Family staples</b> and <b>Home cooks</b> together are ",
        pct(sum(summ$cust_share[summ$segment %in% c("Family staples", "Home cooks")])), " of customers but ",
        pct(sum(summ$item_share[summ$segment %in% c("Family staples", "Home cooks")])),
        " of all items, while light users (fewer than ", facts$min_items, " items in the year) are ",
        pct(summ$cust_share[summ$segment == "Light users"]), " of customers but only ",
        pct(summ$item_share[summ$segment == "Light users"]), " of items. ",
        "Volume is concentrated: the heaviest 20% of customers buy ", pct(facts$top20_share), " of everything. ",
        "The styles overlap, so they're best read as each customer's main tendency rather than a fixed label. ",
        "Use the <b>Explore segments</b> tab to change the number of clusters and the comparison, and ",
        "<b>Customer records</b> to look up individual customers.")))
    )
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE,
         card_header("Segments by frequency and basket size (all customers)"),
         plotlyOutput("overview_bubbles", height = "430px"),
         card_footer("Bubble area = share of all items bought. Hover for details.")),
    card(full_screen = TRUE,
         card_header("What each segment over-buys"),
         plotlyOutput("overview_lift", height = "430px"),
         card_footer("For each segment, the three aisles it buys most compared with the average customer."))
  )
)

explore_tab <- nav_panel(
  "Explore segments",
  layout_sidebar(
    sidebar = sidebar(
      width = 290,
      sliderInput("k", "Number of clusters", min = 2, max = 8, value = 5, step = 1),
      helpText("5 reproduces the Story 6 segments. Other values re-run k-means on the sample."),
      selectInput("measure", "Compare clusters on", choices = measures, selected = "basket"),
      radioButtons("view", "Show the comparison as",
                   choices = c("Median and middle 50%" = "summary", "Full distribution" = "box"),
                   selected = "summary"),
      checkboxGroupInput("show_clusters", "Highlight clusters on the map", choices = NULL),
      sliderInput("min_orders", "Only customers with at least this many orders", min = 4, max = 100, value = 4)
    ),
    layout_columns(
      col_widths = c(7, 5, 12),
      card(full_screen = TRUE,
           card_header("Customers on the shopping map"),
           plotlyOutput("map", height = "430px"),
           card_footer("Each dot is a customer (first two principal components of aisle shares). Hover to see the customer's record.")),
      card(full_screen = TRUE,
           card_header(textOutput("measure_title", inline = TRUE)),
           plotlyOutput("measure_plot", height = "430px")),
      card(full_screen = TRUE,
           card_header("Cluster signatures: aisles bought more (blue) or less (red) than the average customer"),
           plotlyOutput("heatmap", height = "520px"))
    )
  )
)

records_tab <- nav_panel(
  "Customer records",
  card(
    card_header("Individual customers in the sample"),
    p("Rows follow the clusters and filters chosen on the Explore segments tab. Sort or search any column."),
    DTOutput("table")
  )
)

about_tab <- nav_panel(
  "About",
  card(
    card_header("About this app"),
    h5("Data"),
    p(HTML("The data is the Instacart dataset from DATA 608 Story 6: purchases by ", f0(facts$n_customers),
      " customers of the Instacart grocery delivery service over a 365-day period before 2020, originally posted to Kaggle. ",
      "For each customer it records the number of items bought in each of 134 store aisles, and the date pattern of every order. ",
      "There are no prices, so the number of items stands in for spending, and there is too little information to measure recency. ",
      "The overview uses all customers. The interactive tabs use a random sample of ", f0(facts$n_sample),
      " of the ", f0(facts$n_clustered), " customers who bought at least ", facts$min_items,
      " items, so k-means can be re-run quickly in the browser. The file <code>prepare_data.R</code> rebuilds the app's data from the original files.")),
    h5("Methods"),
    p("Each customer's basket is summarized as the share of their items from each aisle, square-root transformed so that big aisles ",
      "don't dominate, and reduced to 15 principal components. Customers are then grouped with k-means. ",
      "The default of five clusters starts from the centers found in the full Story 6 analysis, so the overview and the default ",
      "Explore view agree with the static report. A cluster's signature is its share of items in each aisle divided by the average ",
      "customer's share. Organic items are products with \"organic\" in their name."),
    h5("How to use it, and what it adds to the static analysis"),
    p("Start with the Overview, which shows the main finding with the default settings. On Explore segments, move the ",
      "number-of-clusters slider to see how the segments split or merge: at two clusters the only division is fresh food versus ",
      "packaged food, and beyond five the large segments mostly split into near-copies. Changing the comparison menu shows how the ",
      "segments differ on frequency, basket size, organic and weekend shopping. Switching the view to the full distribution shows ",
      "how much they overlap. The order filter lets you check whether the segments still hold among the most frequent shoppers. ",
      "Hover over any dot on the map to see that customer's record, or use the Customer records tab to sort and search them."),
    p("These are questions the static report could only answer for one fixed choice: how sensitive the segments are to the number of ",
      "clusters, how individual customers sit inside each segment, and whether the patterns change among heavier users.")
  )
)

ui <- page_navbar(
  title = "Who Shops at Instacart?",
  theme = theme,
  fillable = FALSE,
  overview_tab, explore_tab, records_tab, about_tab,
  nav_spacer(),
  nav_item(tags$span(class = "text-muted small", "Kerwin Charles · DATA 608 Story 7"))
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {

  clusters <- reactive(run_clusters(input$k)) |> bindCache(input$k)

  observeEvent(clusters(), {
    cl <- clusters()
    updateCheckboxGroupInput(session, "show_clusters", choices = cl$labels, selected = cl$labels)
  })

  filtered <- reactive({
    cl <- clusters()
    d <- cust |> mutate(cluster = cl$cluster, PC1 = scores[, 1], PC2 = scores[, 2])
    d |> filter(n_orders >= input$min_orders)
  })

  # ---- Overview ----
  output$overview_bubbles <- renderPlotly({
    d <- summ |> mutate(segment = as.character(segment),
                        tip = paste0("<b>", segment, "</b><br>", pct(cust_share), " of customers, ",
                                     pct(item_share), " of items<br>Median orders: ", orders,
                                     "<br>Median items per order: ", round(basket, 1),
                                     "<br>Organic share: ", pct(organic)))
    pos <- c("Family staples" = "top center", "Home cooks" = "bottom center", "Freezer & convenience" = "top center",
             "Drinks, snacks & household" = "top center", "Produce top-up" = "top center", "Light users" = "top center")
    plot_ly(d, x = ~orders, y = ~basket, type = "scatter", mode = "markers+text",
            text = ~segment, textposition = unname(pos[d$segment]), hovertext = ~tip, hoverinfo = "text",
            marker = list(size = ~sqrt(item_share) * 110, sizemode = "diameter", opacity = 0.65,
                          color = unname(story_colors[d$segment]), line = list(color = "white", width = 1)),
            textfont = list(color = unname(story_colors[d$segment]), size = 12)) |>
      layout(xaxis = list(title = "Median orders in the year (frequency)", range = c(3, 17)),
             yaxis = list(title = "Median items per order (basket size)", range = c(1.5, 14)),
             showlegend = FALSE)
  })

  output$overview_lift <- renderPlotly({
    cl <- clusters_story
    top <- lapply(seq_along(cl$labels), function(i) {
      l <- cl$lift[, i] * (app$overall_share > 0.004)
      a <- names(sort(l, decreasing = TRUE))[1:3]
      data.frame(segment = cl$labels[i], aisle = a, lift = cl$lift[a, i])
    }) |> bind_rows() |>
      mutate(row = paste0(aisle, " · ", segment))
    top$row <- factor(top$row, levels = rev(top$row))
    plot_ly(top, y = ~row, x = ~lift, type = "scatter", mode = "markers", color = ~segment,
            colors = story_colors[unique(top$segment)], marker = list(size = 11),
            text = ~paste0(segment, ": ", aisle, " bought ", round(lift, 1), "× as much as the average customer"),
            hoverinfo = "text") |>
      add_segments(x = 1, xend = ~lift, y = ~row, yend = ~row, color = ~segment, showlegend = FALSE,
                   line = list(width = 2), hoverinfo = "skip") |>
      layout(showlegend = FALSE,
             xaxis = list(title = "Times the average customer's share (log scale)", type = "log",
                          tickvals = c(1, 2, 4, 8, 16), ticktext = c("1×", "2×", "4×", "8×", "16×")),
             yaxis = list(title = "", tickfont = list(size = 11)))
  })

  # ---- Explore ----
  output$map <- renderPlotly({
    d <- filtered(); cl <- clusters(); cols <- cluster_colors(cl)
    shown <- d |> filter(cluster %in% input$show_clusters)
    hidden <- d |> filter(!cluster %in% input$show_clusters)
    shown <- shown |> mutate(tip = paste0("<b>Customer ", user_id, "</b><br>", cluster,
                                          "<br>Orders: ", n_orders, " · Items: ", items,
                                          "<br>Items per order: ", basket, " · Organic: ", pct(organic),
                                          "<br>Most-bought aisle: ", top_aisle))
    p <- plot_ly()
    if (nrow(hidden) > 0)
      p <- p |> add_markers(data = hidden, x = ~PC1, y = ~PC2, marker = list(color = "#dddddd", size = 3),
                            hoverinfo = "skip", showlegend = FALSE)
    p |> add_markers(data = shown, x = ~PC1, y = ~PC2, color = ~cluster, colors = cols,
                     marker = list(size = 4, opacity = 0.55), text = ~tip, hoverinfo = "text") |>
      layout(xaxis = list(title = "Component 1 (right = more fresh produce)"),
             yaxis = list(title = "Component 2"),
             legend = list(orientation = "v", x = 1.02, y = 1)) |>
      toWebGL()
  })

  output$measure_title <- renderText({
    paste(names(measures)[measures == input$measure], "by cluster")
  })

  output$measure_plot <- renderPlotly({
    d <- filtered(); cl <- clusters(); cols <- cluster_colors(cl); m <- input$measure
    d$value <- d[[m]]
    lab <- names(measures)[measures == m]
    if (input$view == "box") {
      p <- plot_ly(d, y = ~cluster, x = ~value, type = "box", color = ~cluster, colors = cols,
                   orientation = "h", boxpoints = FALSE)
    } else {
      s <- d |> group_by(cluster) |>
        summarise(n = n(), q25 = quantile(value, 0.25), med = median(value), q75 = quantile(value, 0.75), .groups = "drop") |>
        mutate(tip = paste0("<b>", cluster, "</b><br>", f0(n), " customers<br>Median: ",
                            if (is_share(m)) pct(med) else round(med, 1),
                            "<br>Middle 50%: ", if (is_share(m)) pct(q25) else round(q25, 1), " to ",
                            if (is_share(m)) pct(q75) else round(q75, 1)))
      p <- plot_ly(s, y = ~cluster, x = ~med, type = "scatter", mode = "markers", color = ~cluster, colors = cols,
                   marker = list(size = 12), error_x = ~list(type = "data", symmetric = FALSE,
                                                             array = q75 - med, arrayminus = med - q25, thickness = 4),
                   text = ~tip, hoverinfo = "text")
    }
    p |> layout(showlegend = FALSE, yaxis = list(title = "", autorange = "reversed"), margin = list(b = 60),
                xaxis = list(title = lab, tickformat = if (is_share(m)) ".0%" else ""))
  })

  output$heatmap <- renderPlotly({
    cl <- clusters()
    common <- app$overall_share > 0.004
    top <- unique(unlist(lapply(seq_len(cl$k), function(i) names(sort(cl$lift[, i] * common, decreasing = TRUE))[1:4])))
    z <- log2(cl$lift[top, , drop = FALSE])
    if (length(top) > 2) {
      ord <- hclust(dist(z), method = "average")$order
      z <- z[ord, , drop = FALSE]
    }
    hover <- outer(rownames(z), cl$labels, function(a, s) paste0(s, "<br>", a))
    hover <- matrix(paste0(hover, "<br>", round(2^z, 2), "× the average share"), nrow = nrow(z))
    plot_ly(x = cl$labels, y = rownames(z), z = pmax(pmin(z, 2.5), -2.5), type = "heatmap",
            colorscale = list(c(0, "#b2182b"), c(0.5, "#f7f7f7"), c(1, "#2166ac")), zmin = -2.5, zmax = 2.5,
            text = hover, hoverinfo = "text",
            colorbar = list(title = "vs average", tickvals = log2(c(0.25, 0.5, 1, 2, 4)),
                            ticktext = c("¼×", "½×", "1×", "2×", "4×"))) |>
      layout(xaxis = list(title = "", side = "top"),
             yaxis = list(title = "", automargin = TRUE, tickmode = "array", tickvals = rownames(z),
                          ticktext = rownames(z), tickfont = list(size = 11)))
  })

  # ---- Records ----
  output$table <- renderDT({
    d <- filtered() |> filter(cluster %in% input$show_clusters) |>
      transmute(`Customer` = user_id, `Cluster` = cluster, `Story 6 segment` = segment,
                `Orders` = n_orders, `Items` = items, `Items per order` = basket,
                `Days between orders` = gap, `Organic share` = organic, `Weekend share` = weekend,
                `Most-bought aisle` = top_aisle)
    datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE)) |>
      formatPercentage(c("Organic share", "Weekend share"), 0)
  })
}

shinyApp(ui, server)
