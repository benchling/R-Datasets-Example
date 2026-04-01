# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This repository contains sample R scripts demonstrating integration with Benchling's API for dataset analysis workflows. The code retrieves datasets from Benchling analyses, performs IC50 calculations, generates visualizations, and uploads results back to Benchling.

**Purpose:** Educational example code showing how to work with Benchling datasets using R. Not intended for production use.

## Main Scripts

- **`get_dataframe.R`** - Authenticates with Benchling and downloads dataset from an analysis
- **`results_analysis.R`** - Performs IC50 calculation, creates plot, uploads results to Benchling
- **`test_ic50_locally.R`** - Test IC50 calculation locally without Benchling credentials
- **`app.R`** - Shiny web app for IC50 analysis with UI

**Configuration:** All scripts use `.Renviron` for credentials. Command-line scripts prompt for analysis key; Shiny app provides text input.

## Environment & Dependencies

### R Environment Management
- Uses `renv` for dependency management (R 4.5.3)
- To restore the environment: `Rscript -e "renv::restore()"`
- To install new packages: `Rscript -e "renv::install('<package>')"`
- To update the lockfile after adding packages: `Rscript -e "renv::snapshot()"`
- For Shiny app, also install: `renv::install(c('shiny', 'shinythemes', 'shinycssloaders', 'digest', 'dplyr'))`

### Key Dependencies
- `httr` - HTTP client for Benchling API calls
- `jsonlite` - JSON parsing for API requests/responses
- `base64enc` - Decoding JWT tokens from analysis keys
- `drc` - Dose-response curve fitting (IC50 calculations)
- `plotly` - Interactive plot generation
- `htmlwidgets` - HTML plot export
- `pracma` - Mathematical functions (linspace for curve plotting)
- `rstudioapi` - Getting script paths
- `shiny` - Web application framework (for app.R)
- `shinythemes` - UI themes for Shiny apps
- `shinycssloaders` - Loading spinners for Shiny
- `digest` - MD5 hashing (Shiny app only)
- `dplyr` - Data manipulation (Shiny app only)

## Configuration Requirements

⚠️ **For detailed setup instructions, see `SETUP_GUIDE.md`** - it contains step-by-step guidance for Benchling configuration and credential setup.

### Configuration Steps

1. **Create `.Renviron` file:**
   ```bash
   cp .Renviron.example .Renviron
   ```

2. **Edit `.Renviron` with your app credentials:**
   ```bash
   BENCHLING_CLIENT_ID=your_client_id
   BENCHLING_CLIENT_SECRET=your_client_secret
   ```

3. **Analysis Key:** The script will **prompt you for the analysis key** when you run it. This is recommended since the key changes for each analysis run.

4. **Verify `.Renviron` is gitignored** (already included in `.gitignore`)

### Prerequisites in Benchling:
1. **Benchling App** - Create in Developer Console → Apps (provides client_id and client_secret)
2. **App Permissions** - Grant scopes: analyses:read/write, data-frames:read/write, files:read/write
3. **Benchling Analysis** - Create with input dataset attached
4. **Analysis Key** - Generate from the analysis (format: `ana_XXXXX:eyJhbGc...`)
5. **Input Dataset** - Must have columns: `Cell.Mortality.Concentration`, `Cell.Mortality.Mortality.24h`, `Cell.Line.Name`

## Script Architecture & Workflow

### Script 1: `get_dataframe.R`
**Purpose:** Authenticate with Benchling and retrieve a dataset from an analysis.

**Flow:**
1. Parse `analysis_key` JWT to extract tenant subdomain and analysis ID
2. Generate OAuth2 bearer token using client credentials (expires after 900 seconds)
3. Call `GET /api/v2-beta/analyses/{analysis_id}` to retrieve dataframe ID
4. Call `GET /api/v2-beta/data-frames/{dataframe_id}` to get CSV download URL
5. Load CSV into R dataframe (`df`)

**Output:** Populates `df` variable with dataset, plus `subdomain`, `analysis_id`, `access_token`, `folder_id` for use in next script.

### Script 2: `results_analysis.R`
**Purpose:** Perform IC50 calculation on dataset and upload results to Benchling.

**Prerequisites:** Requires variables from `get_dataframe.R` to be in environment:
- `df` - Input dataframe with columns `Cell.Mortality.Concentration` and `Cell.Mortality.Mortality.24h`
- `subdomain`, `analysis_id`, `access_token`, `folder_id`

**Flow:**
1. **Calculate IC50:** Fit 4-parameter log-logistic model (`LL.4`) to dose-response data using `drc::drm()`
2. **Generate CSV results:** Extract model coefficients (IC50, slope, std, t-value, p-value) into dataframe
3. **Upload CSV to Benchling:**
   - `POST /api/v2-beta/data-frames` - Create dataframe resource
   - `PUT {s3_url}` - Upload CSV to S3 bucket (requires `x-amz-server-side-encryption: AES256` header)
   - `PATCH /api/v2-beta/data-frames/{id}` - Mark upload as `IN_PROGRESS`
4. **Generate HTML plot:** Create interactive plotly visualization with scatter points and fitted curve
5. **Upload plot to Benchling:**
   - `POST /api/v2-beta/files` - Create file resource
   - `PUT {s3_url}` - Upload HTML to S3
   - `PATCH /api/v2-beta/files/{id}` - Mark upload as `SUCCEEDED`
6. **Attach outputs to analysis:** `PATCH /api/v2-beta/analyses/{id}` with `fileIds` and `dataFrameIds`

**Output:** Creates `mortality.csv` and `mortality_24h.html` locally, uploads both to Benchling analysis.

## Running the Scripts

**⚠️ Critical:** The scripts must be run **sequentially in the same R session** because `results_analysis.R` depends on variables created by `get_dataframe.R`.

After configuring `.Renviron`, run the scripts. You'll be **prompted for your analysis key**:

**Option 1: RStudio / Interactive R (Recommended)**
```r
source('get_dataframe.R')     # Will prompt: "Analysis Key: "
                              # Paste: ana_XXXXX:eyJhbGc...
ls()     # Verify: df, subdomain, analysis_id, access_token, folder_id
head(df) # Check data loaded correctly
source('results_analysis.R')
```

**Option 2: Non-Interactive (set key in environment first)**
```bash
# Temporarily set the key for this run
export BENCHLING_ANALYSIS_KEY="ana_XXXXX:eyJhbGc..."
Rscript -e "source('get_dataframe.R'); source('results_analysis.R')"
```

**Timing Note:** Bearer tokens expire after 15 minutes. If you wait too long between scripts, re-run the first script to refresh the token.

### Local Testing (No Benchling Required)

### Using the Shiny App

After configuring `.Renviron`, launch the web interface:

```r
shiny::runApp("app.R")
```

Or in RStudio: Open `app.R` and click "Run App"

The app provides:
1. Text input for analysis key
2. "Get Dataset" button - downloads and displays data
3. "Send Analysis" button - calculates IC50 and uploads results

### Local Testing (No Benchling Required)
To test the IC50 calculation and plotting logic without Benchling credentials:
```bash
Rscript test_ic50_locally.R
```

This script:
- Loads `Mortality IC50.csv` sample data
- Performs IC50 calculation using 4-parameter log-logistic model
- Generates results CSV (`test_mortality_results.csv`)
- Creates interactive HTML plot (`test_mortality_24h.html`)

**Note:** The sample CSV column names differ from what `results_analysis.R` expects. The test script handles this automatically, but if using `results_analysis.R` directly with local data, you'll need to rename columns to match:
- `Concentration` → `Cell.Mortality.Concentration`
- `Mortality 24h` → `Cell.Mortality.Mortality.24h`
- Add `Cell.Line.Name` column

## API Notes

### Authentication
- Bearer tokens expire after 900 seconds (15 minutes)
- Token generation requires `client_id` and `client_secret` via OAuth2 client credentials flow
- All API calls require `Authorization: Bearer {access_token}` header

### File Upload Pattern
1. Create resource via POST (dataframe or file) - returns S3 presigned URL
2. Upload binary data to S3 URL with encryption header
3. Update resource status via PATCH (IN_PROGRESS → SUCCEEDED)

### Expected Data Format
The IC50 calculation expects a dataframe with columns:
- `Cell.Mortality.Concentration` - Drug concentration values
- `Cell.Mortality.Mortality.24h` - Mortality percentage at 24 hours
- `Cell.Line.Name` - Cell line identifier (used in output)

Sample data format is demonstrated in `Mortality IC50.csv`.

## Common Issues & Solutions

**"Variables not found" in results_analysis.R**
- Ensure `get_dataframe.R` was run first in the **same R session**
- Required variables: `df`, `subdomain`, `analysis_id`, `access_token`, `folder_id`

**"HTTP 401 Unauthorized"**
- Verify `client_id` and `client_secret` are correct
- Check app has required permissions (analyses, data-frames, files: read/write)

**"HTTP 404 Not Found"**
- Confirm `analysis_id` is correct (check Benchling URL)
- Ensure analysis exists and you have access

**"Bearer token expired"**
- Tokens last 900 seconds (15 minutes)
- Re-run `get_dataframe.R` to generate fresh token

**"Upload to S3 unsuccessful"**
- Check `x-amz-server-side-encryption: AES256` header is present
- Verify file/dataframe was created successfully before upload

**Missing packages**
- Run `renv::restore()` or `renv::install('<package>')`
- May need to install CMake first: `brew install cmake` (macOS)
