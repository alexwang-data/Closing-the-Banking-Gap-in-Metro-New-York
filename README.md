# Closing-the-Banking-Gap-in-Metro-New-York

<a href="https://alexwang-data.github.io/Closing-the-Banking-Gap-in-Metro-New-York/">
  <img src="docs/map_preview.png" alt="Interactive map: Closing the Banking Gap in Metro New York" width="800">
</a>

### [Explore the interactive map →](https://alexwang-data.github.io/Closing-the-Banking-Gap-in-Metro-New-York/)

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
