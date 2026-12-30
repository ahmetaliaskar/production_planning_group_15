# Production Planning - Group 15

Shiny application for the Production Planning course (Nahmias).

**Live app:** https://01a1b063-ba5d-86b5-f942-aaaca58bdcaa.share.connect.posit.cloud

## Group members

- Ahmet Ali Askar
- Eren Yalçınkaya
- Bulut Sakallıoğlu
- Bilal İskender

## Contents of the application

| Menu | Tabs |
|---|---|
| Home | Overview and the modules (click a module to see its methods) |
| How to use | Short guide |
| Group members | The members of Group 15 |
| Data Library | Load many files or a folder once; preview the datasets |
| Forecasting (Assignment 2) | Moving Average, Weighted Moving Average, Simple Exponential Smoothing, Seasonal Factors (Quick and Dirty), Holt's Method, Seasonal Decomposition, Winters' Method, AR, MA, ARMA, ARIMA, **Compare Methods** |
| Aggregate Planning (Assignment 3) | Data and Costs, Zero-Inventory (Chase) Plan, Constant-Workforce (Level) Plan, Mixed Plan, Linear Programming, Transportation Method, Disaggregation (Square-Root Rule), **Compare Plans** |
| Facility Layout (Assignment 4) | From-To Chart, Assignment Model (Hungarian method), Pairwise Exchange (CRAFT idea) |
| Facility Location (Assignment 4) | Factor Rating and Break-Even, Load-Distance and Centre of Gravity, Single New Facility |
| Inventory Planning (Assignment 5) | ABC Analysis, EOQ and Reorder Point, Production Lot Size (EPQ), Quantity Discount (all units), Single Period (Newsvendor) |

Features for everyday use:

- **Data Library**: load many files or a whole folder at once (every Excel sheet becomes a dataset),
  then pick any dataset in any tab from its "data library" list
- **Load example data** button and an **empty Excel template** in every data panel
- Drag and drop a file onto the settings or onto the "Drop a file here" card
- Data check: text cells, empty rows, gaps (filled by interpolation), a "Total" row, dates out of order,
  negative and zero values, and numbers that can be read in two ways (1.280) are reported
- A wrong or missing input gives one clear warning at the top of the results
- Period names / dates from the file are used on the charts and tables
- **Hold-out test**: hide the last k periods to measure the real forecast accuracy (also in Compare Methods)
- Results download as **Excel (.xlsx)** with several sheets
- A (?) help sign next to every input; the texts are in `R/help_texts.R`

## Repository structure

```
app.R              main menu (navbarPage)
manifest.json      package list for Posit Connect Cloud
R/
  forecast_common.R     shared tools of the forecasting modules
  aggregate_common.R    "Data and Costs" tab and shared tools of aggregate planning
  app_theme.R           theme, colors, chart style and the Home page
  app_layout.R          layout of the method pages: page head, settings cards, main result with its chart
  example_data.R        built-in example data
  data_library.R        the Data Library (many files / a folder, every sheet a dataset)
  grid_input.R          editable tables, input checks, result tables (layout, location, inventory)
  inventory_common.R    time units, the item list and the common inputs of inventory planning
  help_texts.R          help texts of the (?) signs
  <method>.R            one module per method (<method>_ui / <method>_server)
```

Each method is a Shiny module: its UI function wraps every input and output id in `ns()`,
and its server function uses `moduleServer()`. `app.R` adds one `tabPanel` per module.

## Data files

Example files are in the `data/` folder:

| File | Use it in | Contents |
|---|---|---|
| `forecast_example.xlsx` / `.csv` | Forecasting tabs | 24 quarters; columns `Stationary`, `Trend`, `Seasonal` |
| `aggregate_example.xlsx` / `.csv` | Aggregate Planning - Data and Costs | 6 months; `Month`, `Demand`, `Working days` |
| `company_data.xlsx` | Data Library (several sheets) | Monthly sales of 4 products (stable, growing, seasonal, growing + seasonal; 36 months), quarterly sales (24 quarters), a 12-month aggregate plan, product families |
| `inventory_items.xlsx` / `.csv` | Inventory Planning tabs | 12 items; item code, annual demand, unit cost, ordering cost, interest rate, lead time, production rate |
| `newsvendor_demand.csv` | Single Period (Newsvendor), discrete table | Demand values and their frequency |
| `weekly_demand.csv` | Any forecasting tab | 52 weeks of demand |

Tip: load the whole `data/` folder in the **Data Library** tab with "Add a whole folder".

- Forecasting: an Excel (.xlsx, .xls) or .csv file with one or more numeric columns;
  the series is chosen in the app.
- Aggregate planning: period names, demand forecasts and working days.
- Inventory planning: item code, annual demand and unit cost; the other columns are optional.
  An item list uploaded in one Inventory Planning tab is used by all of them.
- Facility layout and location: type in the tables or paste a block copied from Excel.
- csv files can be separated by commas, semicolons (Turkish Excel) or tabs; 1,234.5 and 1.234,5 are both read.
