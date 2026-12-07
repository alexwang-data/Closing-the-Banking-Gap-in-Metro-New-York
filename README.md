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

## 🔍 Key Findings

**About 2 million residents are underserved.** Roughly 433,000 people live in 113 banking desert tracts, and another 1.6 million live in 373 tracts where alternative services outnumber mainstream ones. Together, that is about 1 in 10 metro residents, almost all in neighborhoods where many households don't own a car.

**Fewer mainstream services in Black, low-income, and transit-dependent neighborhoods.** Holding other factors equal, every 10 percentage points more Black residents is associated with 14% fewer banks and credit unions, or about 50% fewer when the share rises from 10% to 60%.

**More alternative services in immigrant and Hispanic neighborhoods.** Every 10 points more foreign-born residents is associated with 13% more pawnshops and check cashers. Every 10 points more Hispanic residents is associated with 9% more alternative services and 6% fewer mainstream branches.

**Alternative services tend to coexist with mainstream services, challenging the spatial void hypothesis.** A doubling of bank and credit union count is associated with 88% more pawnshops and check cashers. After controlling for mainstream service availability, alternative services remain more common in Black, Hispanic, immigrant, and transit-dependent neighborhoods.

## 🎯 Priority Score

Each underserved tract receives a priority score:

**Score = (Poverty + AFS Nearby + Population) / 3**

- **Poverty** reflects potential financial vulnerability and the burden of financial service fees.
- **AFS Nearby** shows where residents already pay for costly alternatives.
- **Population** reflects the number of residents who could benefit from improved financial services.

Each factor is a percentile rank from 0 to 1, ranked within each tier (Banking Desert or AFS Majority). Because the factors use different units (percent, number of shops, number of people), percentile ranks put them on equal footing and no extreme value can tip the score, similar to the approach of the CDC Social Vulnerability Index.

Scores are grouped into four classes: **Low** (0–0.25), **Moderate** (0.25–0.50), **High** (0.50–0.75), and **Very High** (0.75–1). The top 10% of each tier is outlined:

- **Banking Desert:** priority candidates for new bank or credit union branches.
- **AFS Majority:** priority candidates for financial inclusion programs that expand access to affordable mainstream financial services.
   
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

Each script installs and loads its own packages and checks for its input files before running. Because the `.rds` of every script are included in `Output/`, you can run any script on its own.

## 📊 Data

FDIC Summary of Deposits; [2023 Bank Branch Locations](https://banks.data.fdic.gov/bankfind-suite/bulkData/bulkDataDownload)<br>
NCUA Call Report; [2023 Credit Union Locations](https://www.ncua.gov/analysis/credit-union-corporate-call-report-data/quarterly-data)<br>
NYC Department of Consumer and Worker Protection (DCWP); [Licensed Pawnshops and Check Cashers in NYC](https://data.cityofnewyork.us/d/w7w3-xahh), Accessed December 2026<br>
NYS Department of Financial Services (DFS); [Licensed Check Cashers in New York State](https://www.dfs.ny.gov/who_we_supervise), Accessed December 2026<br>
NJ Department of Banking and Insurance (DOBI); [Licensed Pawnshops and Check Cashers in New Jersey](https://www-dobi.nj.gov/DOBI_LicSearch/bnkSearch.jsp), Accessed December 2026<br>
OpenStreetMap; [Pawnshops Outside NYC, Walking and Driving Street Networks](https://www.openstreetmap.org), Accessed December 2026<br>
U.S. Census Bureau; [2019–2023 ACS 5-Year Estimates](https://www.census.gov/data/developers/data-sets/acs-5year.html), Tract Demographics<br>
U.S. Census Bureau; [2020 Centers of Population](https://www.census.gov/geographies/reference-files/time-series/geo/centers-population.html), Tract Population Centers Used as Trip Origins

Basemap © [CARTO](https://carto.com/attributions). Map data © [OpenStreetMap](https://www.openstreetmap.org/copyright) contributors, available under the Open Database License.

## 📚 References

### Access and Banking Deserts
- Barca, A., & Hou, H. (2024). [*U.S. bank branch closures and banking deserts*](https://www.philadelphiafed.org/community-development/credit-and-capital/u-s-bank-branch-closures-and-banking-deserts). Federal Reserve Bank of Philadelphia.
- Fed Communities. [*Banking deserts dashboard*](https://fedcommunities.org/data/banking-deserts/). Federal Reserve System.

### Alternative Financial Services
- Graves, S. M. (2003). [Landscapes of predation, landscapes of neglect: A location analysis of payday lenders and banks](https://www.csun.edu/~sg4002/research/pdf/graves_2003_payday.pdf). *The Professional Geographer, 55*(3), 303–317.
- Prager, R. A. (2014). [Determinants of the locations of alternative financial service providers](https://www.federalreserve.gov/pubs/feds/2009/200933/200933pap.pdf). *Review of Industrial Organization, 45*(1), 21–38.
- Smith, T. E., Smith, M. M., & Wackes, J. (2008). [Alternative financial service providers and the spatial void hypothesis](https://www.engineering.upenn.edu/~tesmith/Federal_Reserve_Paper_Draft.pdf). *Regional Science and Urban Economics, 38*(3), 205–227.

### Travel Time and Distance
- Apparicio, P., Abdelmajid, M., Riva, M., & Shearmur, R. (2008). [Comparing alternative approaches to measuring the geographical accessibility of urban health services: Distance types and aggregation-error issues](https://doi.org/10.1186/1476-072X-7-7). *International Journal of Health Geographics, 7*, 7.
- Moreno, C., Allam, Z., Chabaud, D., Gall, C., & Pratlong, F. (2021). [Introducing the "15-minute city": Sustainability, resilience and place identity in future post-pandemic cities](https://doi.org/10.3390/smartcities4010006). *Smart Cities, 4*(1), 93–111.

### Statistical Methods
- Cameron, A. C., & Trivedi, P. K. (2013). [*Regression analysis of count data*](https://www.cambridge.org/core/books/regression-analysis-of-count-data/2AB83B406C5798030F7C91ECC99B1BE4) (2nd ed.). Cambridge University Press.
- Dunn, P. K., & Smyth, G. K. (1996). [Randomized quantile residuals](https://gksmyth.github.io/pubs/residual.pdf). *Journal of Computational and Graphical Statistics, 5*(3), 236–244.
- Flanagan, B. E., Gregory, E. W., Hallisey, E. J., Heitgerd, J. L., & Lewis, B. (2011). [A social vulnerability index for disaster management](https://stacks.cdc.gov/view/cdc/134506). *Journal of Homeland Security and Emergency Management, 8*(1), Article 3.
- Hartig, F. (2024). [*DHARMa: Residual diagnostics for hierarchical (multi-level / mixed) regression models*](https://CRAN.R-project.org/package=DHARMa) (R package version 0.4.7).
- Moran, P. A. P. (1950). [Notes on continuous stochastic phenomena](https://people.stat.ucla.edu/nchristo/statistics_c173_c273/moran_paper.pdf). *Biometrika, 37*(1–2), 17–23.
- Venables, W. N., & Ripley, B. D. (2002). [*Modern applied statistics with S*](https://www.mimuw.edu.pl/~pokar/StatystykaMgr/Books/VenablesRipley_ModernAppliedStatisticsS02.pdf) (4th ed.). Springer.

### Acknowledgments
- Lauermann, J., Viggiani, A., Wu, Y., & Smash, N. (2026). [National Gentrification Intensity Map: Mapping gentrification across US communities, 1970 to 2020](https://doi.org/10.1080/00330124.2026.2625975). *The Professional Geographer*.
