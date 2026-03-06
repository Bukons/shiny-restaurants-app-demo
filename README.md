# Restaurant Operations & Cost Intelligence Dashboard (Shiny Demo)

This repository contains a demonstration Shiny application that
simulates an operational analytics system for a multi-restaurant group.

The goal of this project is to show how data originating from an ERP
system can be transformed into a decision-support interface that helps
both restaurant operations and headquarters teams manage:

-   food cost (CMV / cost of goods sold)
-   purchasing decisions
-   supplier pricing comparisons
-   sales performance
-   inventory consistency
-   purchasing projections

All datasets included in this repository are synthetically generated.
The structure and analytical logic reflect real operational systems, but
**no proprietary data, supplier information or restaurant identities are
exposed**.

------------------------------------------------------------------------

# What problem this application addresses

Restaurant groups typically rely on ERP systems to record transactions
such as purchases, sales and inventory counts.

While ERPs are effective for **record keeping**, they rarely provide the
analytical views needed for **daily operational decision making**.

Common operational challenges include:

-   difficulty understanding which product categories drive purchasing
    costs
-   limited visibility into which items generate the highest food cost
-   inability to compare supplier prices across locations
-   reactive purchasing instead of demand-based purchasing
-   inventory inconsistencies caused by technical sheet errors or
    operational waste
-   lack of accountability between operational segments (kitchen, bar,
    management)

This application demonstrates how ERP data can be transformed into an
operational analytics tool that allows both **restaurant teams and
headquarters analysts** to explore cost drivers and purchasing decisions
in detail.

------------------------------------------------------------------------

# Operational context simulated in the demo

The application simulates a restaurant group composed of several
locations.

Users can analyze data:

-   for a single restaurant
-   or aggregated across all restaurants

The interface begins by selecting:

-   the restaurant
-   the month of analysis

In real deployments, users can also be automatically directed to their
own restaurant based on their login profile.

------------------------------------------------------------------------

# Main analytical modules

## CMV analysis

The **CMV tab** focuses on cost control.

Restaurants often divide operational responsibility across segments such
as:

-   kitchen
-   bar
-   management

This dashboard allows each segment to monitor its own contribution to
total food cost.

Three tables are presented:

### CMV summary

Displays cost of goods sold by operational segment.

This makes it possible to evaluate whether each segment is contributing
to the overall cost target.

### Purchases by segment

Shows the total purchasing value per segment.

Users can click on a segment to explore purchasing drivers.

Interactive drilldown allows users to explore:

1.  **subgroups of products** (for example red meat, vegetables, dairy)
2.  **specific items inside each subgroup**

Items are ranked by total purchasing value for the selected period.

Selecting an item opens a detailed modal view with additional analysis.

### Sales by segment

Sales are also aggregated by operational segment.

Clicking a segment reveals product groups, and then specific items
within each group.

This makes it possible to analyze:

-   which items generate the most revenue
-   how sales are distributed across operational segments

------------------------------------------------------------------------

# Supplier price comparison

When selecting a specific item, users can open the **Quotation view**.

This module compares the purchase price of the item across restaurants.

The interface highlights:

-   suppliers with the highest prices
-   suppliers with the lowest prices

This feature helps purchasing teams identify opportunities for:

-   supplier renegotiation
-   supplier consolidation
-   price anomalies between locations

------------------------------------------------------------------------

# Purchase estimation

The **Estimation module** helps restaurants plan future purchases.

It estimates how much of a specific item should be purchased based on:

-   historical consumption patterns
-   day-of-week demand patterns
-   current inventory levels

The estimation logic uses historical sales data to calculate average
consumption by weekday.

Users can select a future date and the system estimates:

-   expected consumption until that date
-   current stock coverage
-   suggested purchase quantity
-   suggested purchase quantity with a safety margin

This allows restaurant teams to move from **reactive purchasing to
demand-based purchasing**.

------------------------------------------------------------------------

# CMV projections

The **CMV Projections tab** extends the cost analysis by comparing the
current month against:

-   the previous month
-   the same month in the previous year

The interface highlights positive and negative deviations.

For purchases and CMV, **negative deviations are desirable**, since they
indicate cost reductions.

If the current month is still in progress, the system also estimates:

-   projected sales
-   maximum purchase budget

The purchase limit is calculated based on the cost target defined for
the restaurant.

For example, if the target CMV is **30%**, the system calculates how
much additional purchasing can occur without exceeding that threshold.

------------------------------------------------------------------------

# Purchasing intelligence

Two modules provide additional tools for purchasing teams.

## Quotation analysis

This module allows users to analyze supplier prices at the **product
subgroup level**.

Instead of analyzing a single item, users can evaluate price patterns
across all items belonging to a category.

This helps identify:

-   suppliers consistently above market prices
-   price volatility between restaurants
-   negotiation opportunities

------------------------------------------------------------------------

## Purchase estimation by subgroup

Similar to the item estimation module, but applied to **entire product
categories**.

This provides a faster overview for purchasing teams managing multiple
items.

------------------------------------------------------------------------

# Sales and purchasing trends

The **Purchases & Sales tab** provides time-series visualizations of
operational activity.

Users can analyze:

-   purchases
-   sales

At different aggregation levels:

-   product groups
-   product subgroups
-   individual items

The time resolution can also be changed between:

-   yearly
-   monthly
-   weekly

Users can visualize data in two ways:

-   **continuous time series**
-   **overlaid yearly comparisons**, where the same week or month is
    aligned across different years.

This view helps identify:

-   seasonal patterns
-   structural demand changes
-   operational anomalies

------------------------------------------------------------------------

# Inventory consistency analysis

The **Inventory Study tab** is designed for headquarters analysts.

Inventory inconsistencies are analyzed by identifying items with:

-   large positive adjustments
-   large negative adjustments
-   frequent losses
-   negative inventory balances

These patterns often indicate:

-   incorrect technical sheets
-   operational waste
-   inaccurate inventory counting
-   missing purchasing records

Users can analyze these patterns globally or filter by product subgroup.

------------------------------------------------------------------------

# Product segmentation management

The **Segmentation tab** allows administrative users to manage how
products are assigned to operational segments.

In restaurant environments, some items may belong to different segments
depending on their use.

Example:

-   wine normally belongs to the **management segment**
-   but a specific wine used in a recipe may belong to the **kitchen
    segment**

Segmentation can be configured:

-   globally for all restaurants
-   or specifically for individual locations

In real deployments these settings are stored in the database and
applied automatically during analysis.

------------------------------------------------------------------------

# Access monitoring

The **Access Log tab** allows administrative users to monitor
application usage.

It records:

-   which user accessed the application
-   when the access occurred
-   which modules were visited

This allows managers to understand whether the operational team is
actively using the analytical tools.

------------------------------------------------------------------------

# Architecture overview

Although this repository is a demonstration project, its architecture
mirrors patterns used in production data applications.

### Data layer

In production systems, the data pipeline typically involves:

ERP → Data Lake → Analytical Database → Shiny application

For this demo, all datasets are synthetically generated and stored
locally as CSV files.

The datasets simulate:

-   restaurants
-   suppliers
-   product catalogs
-   purchases
-   sales
-   inventory records
-   product segmentation rules
-   user access logs

------------------------------------------------------------------------

### Processing layer

Data transformations are performed using `dplyr`.

These pipelines calculate operational metrics such as:

-   CMV by segment
-   purchasing distribution
-   supplier price comparisons
-   historical consumption patterns
-   inventory inconsistencies

------------------------------------------------------------------------

### Presentation layer

The Shiny interface provides:

-   interactive tables
-   drill-down charts
-   modal analytical views
-   time-series exploration
-   purchasing projections
-   segmentation management

Interactive drilldowns allow users to move from **aggregated operational
views down to specific items**.

------------------------------------------------------------------------

# Example operational questions this dashboard helps answer

This type of system helps restaurant groups answer questions such as:

-   Which product categories drive most purchasing costs?
-   Which suppliers are consistently more expensive than others?
-   Which items should be purchased in the next days?
-   Which operational segment is contributing most to food cost?
-   Which items generate the highest revenue?
-   Which products frequently appear in inventory adjustments?
-   Are restaurants paying different prices for the same items?

------------------------------------------------------------------------

# Running the application

Install required packages:

``` r
install.packages(c(
"shiny",
"bslib",
"dplyr",
"tidyr",
"lubridate",
"ggplot2",
"DT",
"highcharter",
"scales",
"readr",
"stringr",
"purrr"
))
```

Generate synthetic demo data:

``` r
source("scripts/generate_demo_data.R")
generate_demo_data()
```

Run the application:

``` r
shiny::runApp("app.R")
```

------------------------------------------------------------------------

# Note

This repository is intended strictly for **demonstration purposes**.

All datasets are synthetic and the application has been simplified to
remove proprietary business rules and sensitive information while
preserving the analytical structure of the original system.
