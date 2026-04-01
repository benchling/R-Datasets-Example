# Sample Code - Working with Datasets Using R
A repository containing the sample scripts described in the [Working with Datasets Using R](https://docs.benchling.com/docs/working-with-datasets-using-r) developer guide.

Provided for educational purposes only; not for production use.

## Quick Setup

1. **Install R 4.5.3+** (if not already installed)
2. **Install dependencies:** `Rscript -e "renv::restore()"`
3. **Create Benchling App:** Get your Client ID and Secret from [Developer Console](https://docs.benchling.com/docs/getting-started-benchling-apps)
4. **Configure credentials:** `cp .Renviron.example .Renviron` and add your credentials
5. **Create Analysis:** [Create an analysis](https://help.benchling.com/hc/en-us/articles/15298157390861) with input dataset
6. **Run the workflow:** The script will prompt for your analysis key

<details>
<summary>📖 <strong>Detailed Setup Instructions</strong> (click to expand)</summary>

### Prerequisites

- R 4.5.3+ installed
- Access to a Benchling tenant with appropriate permissions
- Admin access to create Benchling Apps
- Access to Benchling Analyses feature

### Part 1: Create a Benchling App

A Benchling App provides the OAuth2 credentials needed to authenticate API requests.

1. **Navigate to Apps Settings:**
   - Log into your Benchling tenant: `https://<your-tenant>.benchling.com`
   - Go to **Settings** → **Developer Console** → **Apps**

2. **Create New App:**
   - Click **"Create App"**
   - **App Name:** e.g., "R Analysis Integration"
   - **Description:** e.g., "R scripts for IC50 analysis"
   - **Redirect URLs:** Not needed (server-to-server)

3. **Configure Permissions:**
   The app needs these scopes:
   - `analyses:read` - Read analysis metadata
   - `analyses:write` - Update analyses with outputs
   - `data-frames:read` - Read input datasets
   - `data-frames:write` - Create output datasets
   - `files:read` - Read file metadata
   - `files:write` - Create and upload files

4. **Get Credentials:**
   - After creating the app, copy the **Client ID** and **Client Secret**
   - ⚠️ **Important:** Store the Client Secret securely - you won't be able to see it again

### Part 2: Create a Benchling Analysis

Analyses are where you'll attach input datasets and receive output results.

1. **Navigate to Analyses:**
   - In Benchling, go to your project or notebook
   - Click **"Create"** → **"Analysis"**

2. **Configure Analysis:**
   - **Name:** e.g., "IC50 Dose-Response Calculation"
   - **Description:** Optional, explains what this analysis does

3. **Attach Input Dataset:**
   - Click **"Add Input"** → **"Dataset"**
   - Select or upload a CSV dataset with your mortality data
   - **Required columns:**
     - `Cell.Mortality.Concentration` - Drug concentration values
     - `Cell.Mortality.Mortality.24h` - Mortality percentage at 24 hours
     - `Cell.Line.Name` - Cell line identifier

   **Example data format:**
   ```csv
   Cell.Mortality.Concentration,Cell.Mortality.Mortality.24h,Cell.Line.Name
   0.3,3.979,HeLa
   1.0,17.07,HeLa
   3.0,18.356,HeLa
   10.0,25.288,HeLa
   30.0,54.813,HeLa
   100.0,76.379,HeLa
   300.0,81.514,HeLa
   ```

4. **Get the Analysis Key:**
   - Once created, generate an analysis key from the Analysis settings
   - Format looks like: `ana_XXXXXXXX:eyJhbGc...` (JWT token)
   - **Note:** Analysis keys are specific to each analysis run

### Part 3: Configure Environment Variables

**⭐ This is the recommended approach** - keeps credentials secure and out of your code.

1. **Create your `.Renviron` file:**
   ```bash
   cp .Renviron.example .Renviron
   ```

2. **Edit `.Renviron`** with your credentials:
   ```bash
   # Benchling App Credentials (from Part 1)
   BENCHLING_CLIENT_ID=xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx
   BENCHLING_CLIENT_SECRET=xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx

   # Analysis Key - Leave this commented out!
   # The script will prompt you for it when you run (recommended)
   # BENCHLING_ANALYSIS_KEY=ana_XXXXX:eyJhbGc...
   ```

3. **Verify `.Renviron` is gitignored:**
   ```bash
   git check-ignore .Renviron  # Should output: .Renviron
   ```

4. **Verify configuration in R:**
   ```r
   # Start R in your project directory
   Sys.getenv("BENCHLING_CLIENT_ID")      # Should show your client ID
   Sys.getenv("BENCHLING_CLIENT_SECRET")  # Should show your secret
   ```

   If variables are empty:
   - Ensure `.Renviron` is in your project root
   - Restart R after creating `.Renviron`
   - Check there are no quotes around values
   - Check there are no spaces around the `=` sign

### Part 4: Install Dependencies

```bash
# Restore the renv environment (installs all packages)
Rscript -e "renv::restore()"

# Or install packages individually
Rscript -e "renv::install(c('httr', 'jsonlite', 'base64enc', 'drc', 'plotly', 'htmlwidgets', 'pracma'))"
```

**Note:** On macOS, you may need CMake first:
```bash
brew install cmake
```

### Part 5: Run the Workflow

⚠️ **Important:** Scripts must run **sequentially in the same R session** because `results_analysis.R` depends on variables from `get_dataframe.R`.

**Option A: RStudio (Recommended)**
```r
source('get_dataframe.R')    # Will prompt: "Analysis Key: "
                             # Paste: ana_XXXXX:eyJhbGc...
ls()     # Verify: df, subdomain, analysis_id, access_token, folder_id
head(df) # Check data loaded correctly
source('results_analysis.R')
```

**Option B: Interactive R**
```r
source('get_dataframe.R')
# Prompts for analysis key, paste it and press Enter
source('results_analysis.R')
```

**Option C: Non-Interactive (Command Line)**
```bash
export BENCHLING_ANALYSIS_KEY="ana_XXXXX:eyJhbGc..."
Rscript -e "source('get_dataframe.R'); source('results_analysis.R')"
```

### Verify Success

The scripts print status codes as they run:
```
[1] "200"  # Dataframe upload successful
[1] "200"  # File upload successful
[1] "200"  # Analysis update successful
```

Check your Analysis in Benchling - you should see:
- **Dataset:** `Mortality_IC50` - CSV with IC50 statistics
- **File:** `mortality_24h.html` - Interactive plot

### Common Issues

**Error: "HTTP 401 Unauthorized"**
- Check your `client_id` and `client_secret` are correct
- Verify app has necessary permissions
- Regenerate client secret if needed

**Error: "HTTP 403 Forbidden"**
- App doesn't have required permissions
- Go back to App settings and add missing scopes

**Error: "HTTP 404 Not Found"**
- `analysis_id` is incorrect
- Check the analysis ID in the Benchling URL

**Error: "Bearer token expired"**
- Tokens expire after 900 seconds (15 minutes)
- Re-run `get_dataframe.R` to generate a new token

**Error: "Variables not found in results_analysis.R"**
- Must run `get_dataframe.R` first in the same R session
- Don't start a new R session between running the scripts

**Error: "Package not found"**
- Run `renv::restore()` to install all dependencies

### Data Flow

```
┌─────────────────────────────────────────┐
│        Benchling Analysis               │
│  Input Dataset (CSV)                    │
└──────────────┬──────────────────────────┘
               │
               ▼
    ┌──────────────────┐
    │ get_dataframe.R  │
    │ 1. Authenticate  │
    │ 2. Fetch dataset │
    └────────┬─────────┘
             │
             ▼
    Variables: df, subdomain,
    analysis_id, access_token
             │
             ▼
    ┌──────────────────┐
    │ results_analysis │
    │ 1. Calculate IC50│
    │ 2. Generate plot │
    │ 3. Upload both   │
    └────────┬─────────┘
             │
             ▼
┌─────────────────────────────────────────┐
│        Benchling Analysis               │
│  Output: Mortality_IC50 (CSV)           │
│  Output: mortality_24h.html (plot)      │
└─────────────────────────────────────────┘
```

### Additional Resources

- [Benchling API Documentation](https://docs.benchling.com/docs/api-overview)
- [Benchling Apps Guide](https://docs.benchling.com/docs/getting-started-benchling-apps)
- [Benchling Analyses Guide](https://help.benchling.com/hc/en-us/articles/15298157390861)
- [Working with Datasets Using R](https://docs.benchling.com/docs/working-with-datasets-using-r)

</details>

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
