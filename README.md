# SEF Vet Carbon Calculator (Shiny, AU)

A minimal Shiny app for Australian veterinary clinics to estimate operational greenhouse gas emissions and identify hotspots.

## Run locally (RStudio)
1. Open this folder in RStudio.
2. Open `app.R` and click **Run App**.
3. Emission factors are read from `data/factors.csv` (included). Update annually (NGA electricity & fuel; IPCC AR6 GWPs).

## Put this on GitHub (no command line)
1. Go to https://github.com and sign in.
2. Click the **+** at top-right → **New repository**.
3. Name it `vet-carbon-calculator` (Public) and click **Create repository**.
4. On the repo page, click **“uploading an existing file”**.
5. Drag & drop **all files from this folder** (app.R, data/factors.csv, README.md, LICENSE, .gitignore) into the upload area.
6. Scroll down and **Commit changes**.

## Deploy for sharing (free) via shinyapps.io
1. Create an account at https://www.shinyapps.io
2. In RStudio Console:
   ```r
   install.packages("rsconnect")
   rsconnect::setAccountInfo(name="<your_account>", token="<token>", secret="<secret>")
   rsconnect::deployApp("<path to this folder>")
   ```
3. Copy the URL and share it with clinics.

## Files
- `app.R` – the Shiny app (includes a pie chart and PNG download)
- `data/factors.csv` – emission factor table (kg CO₂e per unit)
- `data/factors_template.csv` – example template for future updates
- `.gitignore` – ignores RStudio temp files and rsconnect cache
- `LICENSE` – CC BY 4.0 for code
- `README.md` – these instructions

## Notes
- Use **GWP100** for accounting (Climate Active/GHG Protocol). If you add a GWP20 view later, mark it as educational only.
