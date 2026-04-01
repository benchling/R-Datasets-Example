# Complete Setup Guide for Benchling R Integration

This guide walks you through setting up and running the Benchling dataset integration scripts from scratch.

## Prerequisites

- R 4.5.3+ installed
- Access to a Benchling tenant with appropriate permissions
- Admin access to create Benchling Apps
- Access to Benchling Analyses feature

## Part 1: Benchling Configuration

### Step 1: Create a Benchling App

A Benchling App provides the OAuth2 credentials needed to authenticate API requests.

1. **Navigate to Apps Settings:**
   - Log into your Benchling tenant: `https://<your-tenant>.benchling.com`
   - Go to **Settings** → **Developer Console** → **Apps**

2. **Create New App:**
   - Click **"Create App"**
   - Fill in the required fields:
     - **App Name:** e.g., "R Analysis Integration"
     - **Description:** e.g., "R scripts for IC50 analysis"
     - **Redirect URLs:** Not needed for this use case (server-to-server)

3. **Configure Permissions:**
   The app needs the following scopes:
   - `analyses:read` - Read analysis metadata
   - `analyses:write` - Update analyses with outputs
   - `data-frames:read` - Read input datasets
   - `data-frames:write` - Create output datasets
   - `files:read` - Read file metadata
   - `files:write` - Create and upload files

4. **Get Credentials:**
   - After creating the app, copy the **Client ID** and **Client Secret**
   - **⚠️ Important:** Store the Client Secret securely - you won't be able to see it again
   - Keep these handy for Step 3

### Step 2: Create a Benchling Analysis

Analyses are where you'll attach input datasets and receive output results.

1. **Navigate to Analyses:**
   - In Benchling, go to your project or notebook
   - Click **"Create"** → **"Analysis"**

2. **Configure Analysis:**
   - **Name:** e.g., "IC50 Dose-Response Calculation"
   - **Description:** Optional, but helpful to explain what this analysis does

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
   - Once the analysis is created, you need to generate an analysis key
   - This is typically available in the Analysis settings or via the Benchling UI
   - The analysis key format looks like: `ana_XXXXXXXX:eyJhbGc...` (JWT token)
   - **Note:** Analysis keys are specific to each analysis run and may need to be regenerated

### Step 3: Alternative - Get Analysis ID Directly

If you can't get an analysis key, you can work with the analysis ID directly:

1. **Find Analysis ID:**
   - Open your analysis in Benchling
   - Look at the URL: `https://<tenant>.benchling.com/analyses/ana_XXXXXXXX`
   - The part after `/analyses/` is your analysis ID (e.g., `ana_XXXXXXXX`)

2. **Get Tenant Subdomain:**
   - Your subdomain is the first part of your Benchling URL
   - For `https://acme-corp.benchling.com`, the subdomain is `acme-corp`

## Part 2: Configure Environment Variables (Recommended Method)

**⭐ This is the recommended approach** - it keeps credentials secure and out of your code.

### Step 1: Create Your `.Renviron` File

1. **Copy the template:**
   ```bash
   cp .Renviron.example .Renviron
   ```

2. **Edit `.Renviron`** with your credentials:
   ```bash
   # Open in your editor
   nano .Renviron
   # or
   code .Renviron
   ```

3. **Fill in your values:**
   ```bash
   # Benchling App Credentials (from Part 1, Step 1)
   BENCHLING_CLIENT_ID=xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx
   BENCHLING_CLIENT_SECRET=xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx

   # Analysis Key - Leave this commented out!
   # The script will prompt you for it when you run it (recommended)
   # since the analysis key changes for each analysis run.
   # BENCHLING_ANALYSIS_KEY=ana_XXXXX:eyJhbGc...
   ```

4. **Verify `.Renviron` is in `.gitignore`:**
   ```bash
   # Check if .Renviron is ignored
   git check-ignore .Renviron
   # Should output: .Renviron
   ```

   If not, add it:
   ```bash
   echo ".Renviron" >> .gitignore
   ```

### Step 2: Verify Configuration

Open R and check your environment variables are loaded:

```r
# Start R in your project directory
R

# Check that variables are set
Sys.getenv("BENCHLING_CLIENT_ID")        # Should show your client ID
Sys.getenv("BENCHLING_CLIENT_SECRET")    # Should show your secret
```

**Note:** You don't need to check `BENCHLING_ANALYSIS_KEY` - the script will prompt you for it when you run it.

If variables are empty, make sure:
- `.Renviron` is in your project root directory
- You restarted R after creating `.Renviron`
- There are no quotes around values in `.Renviron`
- There are no spaces around the `=` sign

### Step 3: Run the Scripts

The script will **prompt you for your analysis key** when you run it:

**Option 1: RStudio (Recommended)**
```r
source('get_dataframe.R')    # Will prompt: "Analysis Key: "
                              # Paste your key: ana_XXXXX:eyJhbGc...
source('results_analysis.R')  # Performs analysis and uploads results
```

**Option 2: Interactive R**
```r
source('get_dataframe.R')
# It will prompt: "Analysis Key: "
# Paste your analysis key and press Enter

# Verify variables exist
ls()  # Should show: df, subdomain, analysis_id, access_token, folder_id
source('results_analysis.R')
```

**Option 3: Non-Interactive (Command Line)**
If running non-interactively, set the key in environment:
```bash
export BENCHLING_ANALYSIS_KEY="ana_XXXXX:eyJhbGc..."
Rscript -e "source('get_dataframe.R'); source('results_analysis.R')"
```

### Benefits of Using `.Renviron`

✅ **Security:** Credentials never appear in code
✅ **Git-safe:** `.Renviron` is gitignored by default
✅ **Team-friendly:** Each developer has their own `.Renviron`
✅ **Standard:** Native R approach, no extra packages
✅ **Clean:** Better error messages and validation

---

## Part 3: Install Dependencies and Run

### Step 1: Install Dependencies

If you haven't already installed the required packages:

```bash
# Restore the renv environment (installs all packages)
Rscript -e "renv::restore()"

# Or install packages individually
Rscript -e "renv::install(c('httr', 'jsonlite', 'base64enc', 'drc', 'plotly', 'htmlwidgets', 'pracma', 'rstudioapi'))"
```

**Note:** On macOS, you may need to install CMake first:
```bash
brew install cmake pandoc
```

### Step 2: Run the Workflow

**⚠️ Important:** Scripts must run **sequentially in the same R session** because `results_analysis.R` depends on variables from `get_dataframe.R`.

**Option A: RStudio**
```r
source('get_dataframe.R')    # Loads data, prints progress
source('results_analysis.R')  # Analyzes and uploads
```

**Option B: Command Line**
```bash
Rscript -e "source('get_dataframe.R'); source('results_analysis.R')"
```

**Option C: Interactive R**
```r
source('get_dataframe.R')
ls()  # Verify: df, subdomain, analysis_id, access_token, folder_id
head(df)  # Check your data
source('results_analysis.R')
```

### Step 3: Verify Success

The scripts will print status codes as they run:

```
[1] "200"  # Dataframe upload successful
[1] "200"  # File upload successful
[1] "200"  # Analysis update successful
[1] "running"  # Initial status
```

### Step 4: Check Benchling

1. Go back to your Analysis in Benchling
2. You should now see two outputs:
   - **Dataset:** `Mortality_IC50` - CSV with IC50 statistics
   - **File:** `mortality_24h.html` - Interactive plot

3. The analysis status should show as "Succeeded"

## Part 4: Troubleshooting

### Common Issues

**Error: "HTTP 401 Unauthorized"**
- Check your `client_id` and `client_secret` are correct
- Verify your app has the necessary permissions
- Regenerate client secret if needed

**Error: "HTTP 403 Forbidden"**
- Your app doesn't have required permissions
- Go back to App settings and add missing scopes
- You may need admin help to grant permissions

**Error: "HTTP 404 Not Found"**
- `analysis_id` is incorrect
- Check the analysis ID in the Benchling URL
- Ensure the analysis exists and you have access

**Error: "Bearer token expired"**
- Tokens expire after 900 seconds (15 minutes)
- Re-run `get_dataframe.R` to generate a new token
- Then immediately run `results_analysis.R`

**Error: "Package not found"**
- Run `renv::restore()` to install all dependencies
- Or install missing packages individually with `renv::install('<package>')`

**Error: "No dataframe found"**
- Ensure you've attached an input dataset to your analysis
- Verify the dataset has data in it (not empty)
- Check you're using the correct analysis ID

**Variables not found in `results_analysis.R`**
- You must run `get_dataframe.R` first in the same R session
- Variables (`df`, `subdomain`, `access_token`, etc.) are passed between scripts via the environment
- Don't start a new R session between running the two scripts

### Checking Token Validity

```r
# Check if access_token exists and view its contents
if (exists("access_token")) {
  cat("Token exists, length:", nchar(access_token), "\n")
} else {
  cat("Token not found - run get_dataframe.R first\n")
}
```

## Part 5: Understanding the Data Flow

```
┌─────────────────────────────────────────────────────────┐
│                    Benchling Analysis                    │
│                                                          │
│  Input Dataset (CSV) ─────────────────────┐             │
│  - Cell.Mortality.Concentration           │             │
│  - Cell.Mortality.Mortality.24h           │             │
│  - Cell.Line.Name                         │             │
└────────────────────────────────────────────┼────────────┘
                                             │
                                             ▼
                                  ┌──────────────────┐
                                  │ get_dataframe.R  │
                                  │                  │
                                  │ 1. Authenticate  │
                                  │ 2. Fetch dataset │
                                  │ 3. Load to df    │
                                  └─────────┬────────┘
                                            │
                                            ▼
                            Variables: df, subdomain,
                            analysis_id, access_token, folder_id
                                            │
                                            ▼
                                 ┌──────────────────────┐
                                 │ results_analysis.R   │
                                 │                      │
                                 │ 1. Calculate IC50    │
                                 │ 2. Generate CSV      │
                                 │ 3. Create plot       │
                                 │ 4. Upload both       │
                                 └──────────┬───────────┘
                                            │
                                            ▼
┌─────────────────────────────────────────────────────────┐
│                    Benchling Analysis                    │
│                                                          │
│  Output Dataset: Mortality_IC50                          │
│  - IC50 value, slope, statistics                        │
│                                                          │
│  Output File: mortality_24h.html                        │
│  - Interactive dose-response plot                       │
└─────────────────────────────────────────────────────────┘
```

## Next Steps

Once you're comfortable with the basic workflow:

1. **Customize the Analysis:**
   - Modify the IC50 calculation parameters in `results_analysis.R`
   - Adjust the plot styling and labels
   - Add additional statistical outputs

2. **Batch Processing:**
   - Loop over multiple analyses
   - Process different cell lines or conditions

3. **Error Handling:**
   - Add try-catch blocks for robust production use
   - Implement retry logic for network failures

4. **Integration with R Shiny:**
   - Build interactive dashboards
   - Allow users to configure parameters via UI

## Additional Resources

- [Benchling API Documentation](https://docs.benchling.com/docs/api-overview)
- [Benchling Apps Guide](https://docs.benchling.com/docs/getting-started-benchling-apps)
- [Benchling Analyses Guide](https://help.benchling.com/hc/en-us/articles/15298157390861)
- [Working with Datasets Using R](https://docs.benchling.com/docs/working-with-datasets-using-r)
