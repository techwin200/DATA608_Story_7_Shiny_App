# Story 7: Who Shops at Instacart? (Shiny app)

Kerwin Charles, DATA 608

An interactive version of my Story 6 customer segmentation of Instacart shoppers. The app has four tabs:

- **Overview** opens on the main finding with the default settings: five shopping styles, which differ in how often and how much people buy, and a few customers who buy most of the groceries.
- **Explore segments** has five inputs:
  - the number of clusters (2–8)
  - the measure the clusters are compared on
  - the chart type (summary or full distribution)
  - which clusters are highlighted
  - a minimum number of orders
- **Customer records** is a searchable, sortable table of individual customers. Hovering over the map in Explore segments also shows each customer's record.
- **About** describes the data, the methods, and how to use the app.

**Deployed app:** <https://connect.posit.cloud/techwin200/content/01a27342-082d-da45-81d8-61a43420982e>

## Files

| File | Purpose |
|---|---|
| `app.R` | The Shiny app |
| `data/instacart_app.rds` | The app's data (1.4 MB), built by `prepare_data.R` |
| `prepare_data.R` | Rebuilds the app's data from the original Instacart files |
| `manifest.json` | Package list for Posit Connect Cloud. Create it with `rsconnect::writeManifest()`. |

## Getting the data

The app is self-contained. It only needs `data/instacart_app.rds`, which is included.

To rebuild that file from the original data, run `Rscript prepare_data.R` in this folder. (The app also runs this script by itself if the file is missing.) The script downloads the course's Instacart zip file (about 200 MB) into `DataStory6_files/` in this folder, and reuses it after that:
<https://github.com/georgehagstrom/DATA608Fall2026/raw/main/website/assignments/stories/data/DataStory6_files.zip>

The app works on a random sample of 20,000 of the 176,629 customers who bought at least 30 items, so k-means can be rerun quickly when the number of clusters changes. The overview numbers use all 206,209 customers.

## Running locally

```r
shiny::runApp()
```

`app.R` installs any missing packages (shiny, bslib, dplyr, tidyr, ggplot2, plotly, DT) the first time it runs.

## Deploying to Posit Connect Cloud

1. In R, from this folder, run `rsconnect::writeManifest()` to create `manifest.json`.
2. Push `app.R`, `manifest.json`, `data/instacart_app.rds` and this README to a **public** GitHub repository. The free plan requires a public repository.
3. Go to <https://connect.posit.cloud>, click **Publish**, choose **Shiny**, select the repository and branch, and pick `app.R` as the primary file.
