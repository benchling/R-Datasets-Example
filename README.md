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

## Usage

### Script Files
* `get_dataframe.R` - Pulls input dataset from Benchling using `.Renviron` configuration
* `results_analysis.R` - Performs IC50 calculation, creates plot, and uploads to Benchling
* `app.R` - Shiny web app with UI for IC50 analysis
* `test_ic50_locally.R` - Test IC50 calculation without Benchling (uses `Mortality IC50.csv`)
* `Mortality IC50.csv` - Example dose-response data

### Getting Started

**Option 1: Shiny Web App (Easiest)**
```r
shiny::runApp("app.R")  # Opens web interface
```

**Option 2: Command Line Scripts**
```r
source('get_dataframe.R')     # Will prompt for analysis key
source('results_analysis.R')
```

**Option 3: Local Testing Only**
```bash
Rscript test_ic50_locally.R      # No Benchling credentials needed
```

⚠️ **Important:**
- Configure `.Renviron` with your client ID and secret first
- Scripts must run sequentially in the same R session
- The script will prompt you for the analysis key (it changes per analysis)

Once you're confident with the workflow, these techniques can be applied to more robust applications using tools like Shiny.
