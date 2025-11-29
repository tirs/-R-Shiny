# Quantum Analytics

**Advanced Business Intelligence Dashboard built with R Shiny**

A production-ready R Shiny application showcasing modern web development practices, advanced data visualization, and professional UI/UX design patterns.

---

## Live Demo

**[View Live Application](https://syncro.shinyapps.io/QuantumAnalytics/)**

Experience the full dashboard with interactive charts, real-time filtering, forecasting, and report generation.

---

## Features

### Core Functionality
- **Executive Dashboard** - Real-time KPIs, revenue trends, and performance metrics
- **Deep Analytics** - Multi-dimensional data exploration with interactive filters
- **Forecasting Engine** - Time series forecasting with multiple algorithms
- **Report Generator** - Automated report creation with export capabilities

### Technical Highlights
- **Bootstrap 5 Integration** via `bslib` package
- **Glass Morphism UI** - Modern, translucent design with dark theme
- **Modular Architecture** - Clean separation of concerns with Shiny modules
- **High-Performance Data Processing** using `data.table`
- **Interactive Visualizations** with `plotly`, `ggplot2`, and `ggiraph`
- **Responsive Design** - Mobile-friendly layouts
- **Custom Theming** - SCSS-based styling system

---

## Technology Stack

| Category | Technologies |
|----------|-------------|
| Framework | R Shiny |
| UI Framework | Bootstrap 5 (bslib) |
| Data Processing | data.table |
| Visualization | plotly, ggplot2, ggiraph |
| Styling | SCSS, Custom CSS |
| Tables | DT (DataTables) |
| Icons | bsicons, Font Awesome |

---

## Project Structure

```
QuantumAnalytics/
├── app.R                    # Main application entry point
├── modules/
│   ├── mod_overview.R       # Dashboard overview module
│   ├── mod_analytics.R      # Deep analytics module
│   ├── mod_forecasting.R    # Forecasting module
│   └── mod_reports.R        # Report generation module
├── utils/
│   ├── data_processing.R    # Data manipulation utilities
│   └── plot_themes.R        # Visualization themes
├── www/
│   ├── custom.scss          # SCSS styling
│   ├── styles.css           # Additional CSS
│   └── app.js               # JavaScript enhancements
├── tests/
│   └── testthat/            # Unit tests
├── README.md
└── renv.lock                # Dependency management
```

---

Installation

#Prerequisites
- R >= 4.1.0
- RStudio (recommended)

#Setup

1. Clone the repository
```bash
git clone https://github.com/yourusername/QuantumAnalytics.git
cd QuantumAnalytics
```

2. Install required packages
```r
# Install renv for dependency management
install.packages("renv")

# Restore project dependencies
renv::restore()

# Or install manually:
install.packages(c(
  "shiny",
  "bslib",
  "data.table",
  "plotly",
  "ggplot2",
  "ggiraph",
  "DT",
  "shinycssloaders",
  "lubridate",
  "scales",
  "viridis",
  "htmltools",
  "bsicons",
  "sass"
))
```

3. Run the application
```r
shiny::runApp()
```

---

Key Features Breakdown

#1. Overview Dashboard
- Real-time KPI value boxes with trend indicators
- Revenue trend visualization with period selection
- Category distribution donut chart
- Regional performance analysis
- Channel and segment breakdowns

#2. Analytics Module
- Multi-filter data exploration
- Sales time series analysis
- Product performance matrix (interactive scatter plot)
- Customer segmentation visualization
- Correlation analysis heatmaps
- Exportable data tables

#3. Forecasting Engine
- Multiple forecasting methods:
  - Moving Average
  - Exponential Smoothing
  - Linear Trend
  - Seasonal Decomposition
- Confidence interval visualization
- Scenario analysis with adjustable parameters
- Exportable forecast data

#4. Report Generator
- Pre-built report templates:
  - Executive Summary
  - Sales Performance
  - Product Analysis
  - Customer Insights
  - Regional Performance
- Custom report builder
- Multiple export formats (PDF, Excel, CSV, HTML)
- Report history tracking

---

Design System

#Color Palette
| Color | Hex | Usage |
|-------|-----|-------|
| Primary | `#6366f1` | Buttons, accents |
| Secondary | `#818cf8` | Highlights |
| Accent | `#06b6d4` | Cyan accents |
| Success | `#10b981` | Positive indicators |
| Warning | `#f59e0b` | Caution states |
| Danger | `#ef4444` | Error states |
| Background | `#0a0a0f` | Main background |

#Typography
- Headings: Orbitron (tech/futuristic)
- Body: Space Grotesk (modern, readable)
- Code: JetBrains Mono (monospace)

#Glass Morphism
All containers use the glass morphism effect:
```scss
background: rgba(20, 20, 35, 0.6);
backdrop-filter: blur(20px);
border: 1px solid rgba(255, 255, 255, 0.08);
```

---

Data Processing

The application demonstrates advanced `data.table` operations:

```r
# Efficient aggregation
sales_dt[, .(
  total_revenue = sum(revenue),
  total_profit = sum(profit),
  transactions = .N,
  avg_order_value = mean(revenue)
), by = .(year, month)]

# Rolling calculations
daily_metrics_dt[, `:=`(
  revenue_7d_avg = frollmean(total_revenue, 7, align = "right"),
  revenue_30d_avg = frollmean(total_revenue, 30, align = "right")
)]

# Conditional updates
customers_dt[, customer_tier := fcase(
  lifetime_value >= 200000, "Platinum",
  lifetime_value >= 100000, "Gold",
  lifetime_value >= 50000, "Silver",
  default = "Bronze"
)]
```

---

Visualization Themes

Custom ggplot2 theme for consistent styling:

```r
theme_quantum <- function(base_size = 12) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      plot.background = element_rect(fill = "transparent"),
      panel.background = element_rect(fill = "transparent"),
      panel.grid.major = element_line(color = "rgba(255,255,255,0.05)"),
      axis.text = element_text(color = "rgba(255,255,255,0.7)"),
      plot.title = element_text(color = "#e8e8e8", face = "bold")
    )
}
```

---

Deployment

#ShinyApps.io
```r
library(rsconnect)
rsconnect::deployApp()
```

#Docker
```dockerfile
FROM rocker/shiny:4.3.0

RUN install2.r --error \
    shiny bslib data.table plotly ggplot2 \
    ggiraph DT shinycssloaders lubridate \
    scales viridis htmltools bsicons sass

COPY . /srv/shiny-server/

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]
```

#Shiny Server
Copy the application directory to `/srv/shiny-server/` and configure your shiny-server.conf.

---

Testing

```r
# Run tests
testthat::test_dir("tests/testthat")

# Or with shinytest2 for integration tests
shinytest2::test_app()
```

---

Performance Considerations

- data.table: Used for all data manipulation for optimal performance
- Reactive caching: Expensive computations are cached with `bindCache()`
- Lazy loading: Charts render on-demand with spinners
- Modular code: Smaller, focused modules for better maintainability

---

Contributing

1. Fork the repository
2. Create a feature branch (`git checkout -b feature/amazing-feature`)
3. Commit your changes (`git commit -m 'Add amazing feature'`)
4. Push to the branch (`git push origin feature/amazing-feature`)
5. Open a Pull Request

---

License

MIT License - see [LICENSE](LICENSE) file for details.

---

Author
Trust Museta
Built as a portfolio showcase demonstrating:
- Professional R Shiny development
- Modern UI/UX design patterns
- Advanced data visualization techniques
- Production-ready application architecture

---

Screenshots

*Dashboard showcasing glass morphism design with real-time KPIs and interactive visualizations.*

---

Acknowledgments

- [bslib](https://rstudio.github.io/bslib/) - Bootstrap 5 for R
- [plotly](https://plotly.com/r/) - Interactive visualizations
- [data.table](https://rdatatable.gitlab.io/data.table/) - High-performance data manipulation
- [ggiraph](https://davidgohel.github.io/ggiraph/) - Interactive ggplot2 graphics

