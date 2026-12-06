# Closing-the-Banking-Gap-in-Metro-New-York

<a href="https://alexwang-data.github.io/Closing-the-Banking-Gap-in-Metro-New-York/">
  <img src="docs/map_preview.png" alt="Interactive map: Closing the Banking Gap in Metro New York" width="800">
</a>

### [Explore the interactive map →](https://alexwang-data.github.io/Closing-the-Banking-Gap-in-Metro-New-York/)

## 🪙 Why This Map
Physical access to banking services has been declining across the U.S. for over a decade. A [Federal Reserve Bank of Philadelphia study](https://www.philadelphiafed.org/community-development/credit-and-capital/u-s-bank-branch-closures-and-banking-deserts) found that from 2019 to 2023, **New York and New Jersey, two of the three states that metro New York spans, were among the five states that lost the most bank branches.**

The Federal Reserve's Banking Deserts Dashboard measures banking access using distance-based buffers around neighborhood population centers. However, a circle can't show how people actually travel or what they find closer to home. Researchers have also examined the [*spatial void hypothesis*](https://www.engineering.upenn.edu/~tesmith/Federal_Reserve_Paper_Draft.pdf), the idea that alternative financial services locate where mainstream services are scarce. **Contrary to this hypothesis, this study found that mainstream and alternative financial services tend to coexist in metro New York, suggesting that the physical presence of mainstream banking services does not necessarily translate into financial inclusion.** This map shows where access is weakest, and where expanded banking services or financial programs could address the greatest unmet needs.

The study makes four contributions:

1. It measures access by **where people live and how they travel**, from each tract's population center along the real street network, using walking routes where many households have no car and driving routes in car-dependent areas.
2. It **looks beyond banking deserts** to neighborhoods where pawnshops and check cashers outnumber banks and credit unions, areas that account for most underserved residents identified in this study.
3. It **models mainstream and alternative services side by side** using negative binomial regression, comparing how the same neighborhood characteristics relate to each, and **tests the spatial void hypothesis** by adding mainstream presence to the alternative services model.
4. It **ranks underserved tracts with a priority score** and presents them in an interactive web map, giving policymakers, planners, and community lenders a practical starting point for advancing financial inclusion.

## 🐑 How to Clone
This repository stores two large OpenStreetMap files (`Data/*.osm.pbf`) with [Git LFS](https://git-lfs.com).

**Option 1: GitHub Desktop**

Click the green **Code** button, then **Open with GitHub Desktop**.

**Option 2: Terminal**

```
brew install git-lfs     # macOS (Windows: https://github.com/git-lfs/git-lfs/wiki/Installation)
git lfs install
git clone https://github.com/alexwang-data/Closing-the-Banking-Gap-in-Metro-New-York.git
```
Normally, users don't need the `.osm.pbf` files. Script 03 reads the saved results in `Output/walk_df.rds` and `Output/drive_df.rds` and only uses the street networks if you delete those `.rds` files to rebuild the network analysis.

## 🔁 How to Replicate
Clone the repository and follow the instructions in `Code/01.*.R` to set up the API keys in `.Renviron`.

Each script installs and loads its own packages and checks for its input files before running. Because the outputs of every script are included in `Output/`, you can run any script on its own.
