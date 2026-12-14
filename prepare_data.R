# prepare_data.R
# Builds data/instacart_app.rds, the small data file the Shiny app reads, from the
# Story 6 Instacart files. Run it once from this folder:  Rscript prepare_data.R
#
# Everything happens inside this folder. The raw Instacart data (about 200 MB zipped,
# 700 MB unzipped) is downloaded from the course GitHub repository into
# DataStory6_files/ here the first time the script runs, and reused after that.

if (!requireNamespace("data.table", quietly = TRUE)) {
  if (is.na(getOption("repos")["CRAN"]) || getOption("repos")["CRAN"] == "@CRAN@") {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
  install.packages("data.table")
}
suppressPackageStartupMessages({ library(data.table) })

data_dir <- "DataStory6_files"
if (!file.exists(file.path(data_dir, "user_features.csv"))) {
  zip_url <- "https://github.com/georgehagstrom/DATA608Fall2026/raw/main/website/assignments/stories/data/DataStory6_files.zip"
  options(timeout = max(1800, getOption("timeout")))
  message("Downloading the Instacart data from the course repository (about 200 MB)...")
  download.file(zip_url, "DataStory6_files.zip", mode = "wb")
  unzip("DataStory6_files.zip")
}
stopifnot(file.exists(file.path(data_dir, "user_features.csv")))

uf       <- fread(file.path(data_dir, "user_features.csv"))
orders   <- fread(file.path(data_dir, "orders.csv"))
aisles   <- fread(file.path(data_dir, "aisles.csv"))
products <- fread(file.path(data_dir, "products.csv"))
depts    <- fread(file.path(data_dir, "departments.csv"))

aisle_cols <- names(uf)[2:135]

# Organic items per customer (joins all 33.8 million order lines; cached after the first run)
stats_file <- file.path(data_dir, "user_product_stats.csv")
if (!file.exists(stats_file)) {
  aop <- fread(file.path(data_dir, "all_order_products.csv"), select = c("order_id", "product_id"))
  organic_ids <- products[grepl("organic", tolower(product_name)), product_id]
  aop <- aop[orders[, .(order_id, user_id)], on = "order_id", nomatch = 0]
  fwrite(aop[, .(items_rows = .N, organic_items = sum(product_id %in% organic_ids)), by = user_id], stats_file)
  rm(aop)
}
user_stats <- fread(stats_file)

# ---- Customer features (same definitions as Story 6) -----------------------
A <- as.matrix(uf[, ..aisle_cols])
items <- rowSums(A)
per_user <- orders[eval_set != "test",
                   .(n_orders = .N, gap = mean(days_since_prior_order, na.rm = TRUE)), by = user_id]
cust <- data.table(user_id = uf$user_id, items = items, weekend = (uf$Saturday + uf$Sunday) / items)
cust <- merge(cust, per_user, by = "user_id", sort = FALSE)
cust <- merge(cust, user_stats[, .(user_id, organic_items)], by = "user_id", sort = FALSE)
setorder(cust, user_id); stopifnot(identical(cust$user_id, uf$user_id))
cust[, basket := items / n_orders][, organic := organic_items / items]

# ---- Clustering on basket composition (same as Story 6) ---------------------
min_items <- 30
keep <- items >= min_items
shares <- (A / items)[keep, ]
pca <- prcomp(sqrt(shares), center = TRUE, scale. = FALSE)
n_pc <- 15
X <- pca$x[, 1:n_pc]
set.seed(608)
km <- kmeans(X, centers = 5, nstart = 10, iter.max = 200, algorithm = "Lloyd")

overall <- colMeans(shares)
lift <- sapply(1:5, function(c) colMeans(shares[km$cluster == c, , drop = FALSE]) / overall)
signature <- c("Family staples" = "baby food formula", "Home cooks" = "fresh herbs",
               "Freezer & convenience" = "frozen meals", "Drinks, snacks & household" = "beers coolers",
               "Produce top-up" = "packaged produce")
story_names <- rep(NA_character_, 5)
for (nm in names(signature)) story_names[which.max(lift[signature[[nm]], ])] <- nm
stopifnot(!anyNA(story_names), !anyDuplicated(story_names))

cust[, segment := "Light users"]
cust[keep, segment := story_names[km$cluster]]

# Orient component 1 so that higher = more fresh produce (as in Story 6)
fresh_dir <- sign(cor(X[, 1], shares[, "fresh vegetables"]))

# ---- Full-data summary for the overview -------------------------------------
seg_levels <- c(names(signature), "Light users")
summary_full <- cust[, .(customers = .N, items_total = sum(items),
                         orders = median(as.numeric(n_orders)), basket = median(basket),
                         gap = median(gap), organic = mean(organic), weekend = mean(weekend)), by = segment]
summary_full[, cust_share := customers / sum(customers)][, item_share := items_total / sum(items_total)]
summary_full[, segment := factor(segment, levels = seg_levels)]
setorder(summary_full, segment)

by_items <- sort(cust$items, decreasing = TRUE)
top20_share <- sum(by_items[seq_len(round(0.2 * nrow(cust)))]) / sum(by_items)

# ---- Sample of customers for the interactive app ----------------------------
# k-means is re-run in the app whenever the number of clusters changes, so the app
# works on a random sample of 20,000 of the 176,629 customers who were clustered.
set.seed(2026)
n_sample <- 20000
idx <- sort(sample(which(keep), n_sample))       # positions in the full customer table
pos <- match(idx, which(keep))                     # positions in the clustered subset
top_aisle <- aisle_cols[max.col(A[idx, ], ties.method = "first")]

sample_dt <- data.table(
  user_id = cust$user_id[idx], segment = cust$segment[idx],
  items = cust$items[idx], n_orders = cust$n_orders[idx], basket = round(cust$basket[idx], 2),
  gap = round(cust$gap[idx], 1), organic = round(cust$organic[idx], 3), weekend = round(cust$weekend[idx], 3),
  top_aisle = top_aisle)
scores <- X[pos, ]
scores[, 1] <- fresh_dir * scores[, 1]
centers5 <- km$centers
centers5[, 1] <- fresh_dir * centers5[, 1]

app_data <- list(
  customers = as.data.frame(sample_dt),
  scores = round(scores, 4),
  counts = A[idx, ],                              # items per aisle for the sample
  aisles = aisle_cols,
  overall_share = overall,                        # average aisle shares, all clustered customers
  loadings = data.frame(aisle = rownames(pca$rotation), PC1 = fresh_dir * pca$rotation[, 1],
                        PC2 = pca$rotation[, 2]),
  var_share = (pca$sdev^2 / sum(pca$sdev^2))[1:n_pc],
  centers5 = centers5,
  story_names = story_names,
  summary_full = as.data.frame(summary_full),
  facts = list(n_customers = nrow(cust), n_clustered = sum(keep), n_orders = sum(cust$n_orders),
               top20_share = top20_share, min_items = min_items, n_sample = n_sample)
)

dir.create("data", showWarnings = FALSE)
saveRDS(app_data, "data/instacart_app.rds", compress = "xz")
cat("Wrote data/instacart_app.rds (", round(file.size("data/instacart_app.rds") / 1e6, 1), "MB )\n")
