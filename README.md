# Sample Code - Working with Datasets Using R
A repository containing the sample scripts described in the [Working with Datasets Using R](https://docs.benchling.com/docs/working-with-datasets-using-r) developer guide.

Provided for educational purposes only; not for production use.

## Configuration and Setup
1. Create a [Benchling App](https://docs.benchling.com/docs/getting-started-benchling-apps)
2. Create a [Benchling Analysis](https://help.benchling.com/hc/en-us/articles/15298157390861-Creating-an-analysis)
3. Configure credentials:
   - Copy `.Renviron.example` to `.Renviron` and add your `BENCHLING_CLIENT_ID` and `BENCHLING_CLIENT_SECRET`
   - The script will prompt you for the analysis key when you run it

📖 **See `SETUP_GUIDE.md` for detailed step-by-step instructions**

## Local Testing 🧪

Want to test IC50 calculations without connecting to Benchling? Use the local test script:

```r
# From project root:
source("examples/local_test.R")

# Or from examples directory:
setwd("examples")
source("local_test.R")
```

**What it does:**
- Loads dose-response data from `examples/sample_ic50_data.csv` (21 observations, 7 concentrations × 3 replicates)
- Calculates IC50 using 4-parameter log-logistic model
- Uses utility functions from `utils.R`
- Creates interactive plotly visualization
- Generates results summary

**Output files:**
- `examples/local_test_output.html` - Interactive plot (open in browser)
- `examples/local_test_summary.csv` - Results table

**Prerequisites:** None! Works completely offline with sample data. Perfect for testing during development.

---

## Usage

### Main Script Files
* `get_dataframe.R` - Pulls input dataset from Benchling using `.Renviron` configuration
* `results_analysis.R` - Performs IC50 calculation, creates plot, and uploads to Benchling
* `app.R` - Full-featured Shiny web app with UI for IC50 analysis
* `utils.R` - Shared utility functions for IC50 calculation and plotting

### Full Workflow (Benchling Integration)

**Option 1: Shiny Web App (Easiest)**
```r
shiny::runApp("app.R")  # Opens web interface
```

**Option 2: Command Line Scripts**
```r
source('get_dataframe.R')     # Will prompt for analysis key
source('results_analysis.R')
```

⚠️ **Important:**
- Configure `.Renviron` with your client ID and secret first
- Scripts must run sequentially in the same R session
- The script will prompt you for the analysis key (it changes per analysis)

Once you're confident with the workflow, these techniques can be applied to more robust applications using tools like Shiny.
