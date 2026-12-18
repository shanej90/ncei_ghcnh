# NCEI GHCNH analysis

This is a portfolio project, built by extracting data from the [National ocean and Atmospheric Administration](https://www.noaa.gov/) (NOAA) [National Centers For Environmental Information](<https://www.ncei.noaa.gov/>) (NCEI) [Global Historical Climatology Network hourly](https://www.ncei.noaa.gov/products/global-historical-climatology-network-hourly) (GHCNh) dataset. This provides climate data for stations around the world, enabling climate analysis.

A lot of folders for holding outputs etc are empty, to avoid loading spreadsheets etc up to Github. At the moment the outputs are a per-station spreadsheet for the last 30 (complete) years of data.

Data is processed via R.In particular in relies on the `box` package, which allows for for more modular programming, like you might expect in Python.

This builds upon an earlier project I worked on not long before (unbeknownst to me) the predecessor ISD dataset was discontinued.

## Parameters

The tool's parameters are handled by `config/parameters.yaml`. Here you can set years and stations to get data for. Years work on a relative basis, and if you want fixed years the code will need to be changed. Stations use GHCN codes. You do not need the exact code where the same (or a replacement station) have multiple IDs as the tool has methods for matching 'duplicates' (although possibly imperfect).

## Plans

- Power BI model (.pbip format will be made available), with accompanying report

## Acknowledgements

Although the data itself is not published to this repo, NOAA NCEI GHCNh data is used under a creative commons licence.

I have queries LLMs on occasion when stuck with some things in this repo. Sue me.
