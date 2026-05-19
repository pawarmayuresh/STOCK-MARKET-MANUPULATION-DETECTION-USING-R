# Quick Start Guide

## 🚀 Get Started in 5 Minutes

### Step 1: Install R Environment (2 minutes)

Open R or RStudio and run:

```r
source("setup_environment.R")
```

This installs all required packages automatically.

### Step 2: Run Batch 1 (1 minute)

```r
source("run_batch1.R")
```

This will:
- ✓ Setup directory structure
- ✓ Load existing stock data
- ✓ Validate data integrity
- ✓ Display data summary

### Step 3: Test System (1 minute)

```r
source("test_system.R")
```

Runs comprehensive tests to ensure everything works.

### Step 4: Explore Your Data (1 minute)

```r
# Load data ingestion module
source("data_ingestion.R")

# Load existing data
data <- load_existing_data("data")

# View available stocks
names(data)

# Examine first stock
head(data[[1]])

# Quick visualization
library(ggplot2)
df <- data[[1]]
ggplot(df, aes(x = Date, y = `Close Price`)) +
  geom_line(color = "blue") +
  theme_minimal() +
  labs(title = "Stock Price Over Time", x = "Date", y = "Close Price")
```

## 📊 What You Have Now

After Batch 1, you have:

1. **Data Infrastructure**: Complete directory structure
2. **Data Loading**: Functions to load CSV and fetch live data
3. **Utilities**: Logging, validation, and helper functions
4. **Configuration**: Centralized settings management

## 🎯 Next Steps

### Batch 2: Feature Engineering
Create technical indicators and features for ML models:
- Price change percentages
- Volume spike detection
- Moving averages (5, 10, 20, 50 day)
- Volatility measures
- Bid-ask spread analysis

### Batch 3: AI Model Development
Build anomaly detection models:
- Isolation Forest (isotree)
- XGBoost classifier
- Ensemble methods

### Batch 4: Real-Time Processing
Implement live data streaming and processing

### Batch 5: Dashboard
Build interactive Shiny dashboard with alerts

## 📁 Project Files

| File | Purpose |
|------|---------|
| `setup_environment.R` | Install R packages |
| `data_ingestion.R` | Load and fetch stock data |
| `utils.R` | Helper functions |
| `config.R` | System configuration |
| `run_batch1.R` | Execute Batch 1 |
| `test_system.R` | System tests |

## 🔧 Common Commands

```r
# Load configuration
source("config.R")
print_config()

# Check system status
source("utils.R")
status <- get_system_status()
print(status)

# Load specific stock data
source("data_ingestion.R")
data <- load_existing_data("data")
axis_bank <- data[["532215"]]  # Axis Bank

# View data summary
summary(axis_bank)
```

## 💡 Tips

1. **Keep data organized**: Use the provided directory structure
2. **Check logs**: Review `logs/` for system messages
3. **Validate data**: Always run validation before analysis
4. **Test changes**: Use `test_system.R` after modifications

## 🆘 Need Help?

- Check `INSTALL.md` for detailed installation instructions
- Review `README.md` for project overview
- Check logs in `logs/` directory for errors
- Ensure R version is 4.0 or higher

## ✅ Verification Checklist

- [ ] R and RStudio installed
- [ ] All packages installed successfully
- [ ] Directory structure created
- [ ] Existing data loaded
- [ ] All tests passing
- [ ] Ready for Batch 2

---

**You're all set! Ready to proceed to Batch 2? 🎉**
