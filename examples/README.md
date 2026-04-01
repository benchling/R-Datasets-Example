# Progressive Examples for IC50 Analysis

These examples guide you from basic IC50 calculation to complete Benchling integration. Start with Example 1 and work your way up!

## 📚 Learning Path

### Example 1: Local IC50 Calculation
**File**: `example_1_local_test.R`  
**Prerequisites**: None (uses local CSV)  
**Learns**: 
- IC50 calculation basics with 4-parameter log-logistic model
- Using utility functions for reproducible analysis
- Creating interactive plots with plotly
- Working with dose-response data

**Why start here?** This example runs completely offline, so you can learn the core IC50 concepts without needing a Benchling account.

---

### Example 2: Fetch Data from Benchling
**File**: `example_2_fetch_data.R`  
**Prerequisites**: Benchling credentials in `.Renviron`  
**Learns**: 
- OAuth2 authentication with client credentials flow
- JWT token parsing to extract tenant information
- Constructing and calling Benchling API endpoints
- Downloading datasets from S3 via presigned URLs
- Bearer token management and expiration

**Why this next?** Before you can analyze Benchling data, you need to understand how to authenticate and retrieve it.

---

### Example 3: Full Analysis Workflow
**File**: `example_3_full_workflow.R`  
**Prerequisites**: Same as Example 2  
**Learns**: 
- Complete pipeline: fetch → calculate → upload
- Creating and uploading dataframes to Benchling
- Uploading files (HTML plots) to Benchling S3
- Attaching outputs to analyses via API
- Error handling in production workflows

**Why this next?** Now you can see the complete end-to-end workflow that combines data fetching, analysis, and result uploading.

---

### Example 4: Shiny Web Interface
**File**: `example_4_shiny_app.R`  
**Prerequisites**: Same as Example 2 + Shiny installed  
**Learns**: 
- Building interactive web apps with Shiny
- Reactive programming concepts
- User input handling
- Integrating API calls with UI components

**Why last?** Web interfaces build on all the previous concepts, adding a user-friendly layer on top.

---

## 🚀 Quick Start

### Step 1: Local Testing (No Setup Required)

```r
source("examples/example_1_local_test.R")
```

This runs immediately - no configuration needed!

### Step 2-4: Benchling Integration

First, set up your credentials:

1. Copy `.Renviron.example` to `.Renviron` in the parent directory
2. Add your `BENCHLING_CLIENT_ID` and `BENCHLING_CLIENT_SECRET`
3. Restart R to load the new environment variables

Then run the examples:

```r
# Example 2: Learn authentication and data fetching
source("examples/example_2_fetch_data.R")

# Example 3: Complete analysis workflow
source("examples/example_3_full_workflow.R")

# Example 4: Web interface
shiny::runApp("examples/example_4_shiny_app.R")
```

---

## 📋 What Each Example Teaches

| Concept | Ex 1 | Ex 2 | Ex 3 | Ex 4 |
|---------|------|------|------|------|
| IC50 Calculation | ✅ | ✅ | ✅ | ✅ |
| Plotly Visualization | ✅ | ❌ | ✅ | ✅ |
| Authentication | ❌ | ✅ | ✅ | ✅ |
| JWT Parsing | ❌ | ✅ | ✅ | ✅ |
| Data Fetching | ❌ | ✅ | ✅ | ✅ |
| Result Upload | ❌ | ❌ | ✅ | ✅ |
| Web UI | ❌ | ❌ | ❌ | ✅ |

---

## 💡 Tips for Learning

1. **Read the code comments** - Each example has extensive annotations explaining what's happening and why
2. **Run examples in order** - Later examples build on concepts from earlier ones
3. **Experiment** - Try modifying parameters and see what happens
4. **Check the outputs** - Each example generates files you can inspect

---

## 🔗 Related Files

- **Main Scripts** (in parent directory):
  - `get_dataframe.R` - Production script for data fetching
  - `results_analysis.R` - Production script for analysis and upload
  - `app.R` - Full-featured Shiny application
  - `test_ic50_locally.R` - Simple local testing script

- **Utilities**:
  - `utils.R` - Shared IC50 calculation and plotting functions

- **Documentation**:
  - `README.md` - Quick start guide
  - `SETUP_GUIDE.md` - Detailed setup instructions
  - `CLAUDE.md` - Project documentation for Claude Code

---

## ❓ Need Help?

- **Authentication issues?** See `../SETUP_GUIDE.md` for detailed credential setup
- **API errors?** Check that your Benchling app has the required permissions
- **Data format questions?** Look at `../Mortality IC50.csv` for the expected structure
- **Questions about the code?** All functions in `utils.R` have detailed documentation
