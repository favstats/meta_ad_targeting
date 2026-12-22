
# Meta Ad Targeting Database <img src="https://favstats.github.io/metatargetr/reference/figures/metatargetr_logo.png" width="160px" align="right"/>

This repository is designed to streamline the retrieval and processing
of targeting data from Meta’s advertising platform. The hope is that
this tool is useful for researchers, analysts, and organizations seeking
to understand ad targeting strategies across different countries and
timeframes.

💡 *Support Open-Source Development*

If `metatargetr` has been helpful to you, consider [supporting the
project](https://www.buymeacoffee.com/favstats)! Every contribution
keeps the maintenance work going and helps me develop new features 😊

<div style="text-align: right;">
  <a href="https://www.buymeacoffee.com/favstats" target="_blank">
    <img src="https://img.buymeacoffee.com/button-api/?text=Buy%20me%20a%20coffee&emoji=&slug=favstats&button_colour=FFDD00&font_colour=000000&font_family=Arial&outline_colour=000000&coffee_colour=ffffff" alt="Buy Me a Coffee" style="height: 40px; width: auto;">
  </a>
</div>

------------------------------------------------------------------------

## Dashboards

- [World dashboard](https://favstats.github.io/meta_ad_targeting/world/):
  six stories told while you scroll, about spending, advertisers, targeting,
  the pipeline, all money spent since 2018 and the person behind it. One dot
  is one advertiser in one country, and it flies from scene to scene. The
  text is written from the data, for any period and any country you pick. Add
  `?from=2026-11-01&to=2026-11-30`, `?days=90` or `?country=BR` to the
  address to link to a view.
- [Coverage](https://favstats.github.io/meta_ad_targeting/): which files
  the archive holds.

The world dashboard lives in `dashboard/`. The `World Dashboard` workflow
prepares its data with `scripts/build_world_data.R` and publishes both.
Followers, page age, old names and page types come from the `PageInfo` and
`MetaPageInfos` releases and cover only part of the advertisers; the page says
how many.

## Author

[Fabio Votta](https://favstats.eu/) is a postdoctoral researcher in political
communication at the University of Amsterdam (ASCoR). He studies political
microtargeting and digital campaigns.

[GitHub](https://github.com/favstats) \|
[Bluesky](https://bsky.app/profile/favstats.eu) \|
[Google Scholar](https://scholar.google.com/citations?user=ZAGacR0AAAAJ) \|
[LinkedIn](https://www.linkedin.com/in/dr-fabio-votta-81a862131) \|
[X](https://x.com/favstats) \|
[ORCID](https://orcid.org/0000-0002-3143-5942)

------------------------------------------------------------------------

## Purpose

> Meta’s advertising platform only provides data for limited, predefined
> timeframes: the last 7, 30, and 90 days. Consequently, historical data
> is inaccessible once it surpasses these time windows. This repository
> addresses this limitation by archiving and structuring historical
> data, enabling researchers and analysts to access datasets that would
> otherwise be unavailable.

This repository provides a framework to: - Access and process
*historical* data on political or commercial ad targeting. - Retrieve
targeting data by country, timeframe, and targeting criteria. - Automate
workflows for downloading and storing target audiences for the
predefined periods (7, 30, or 90 days) and preserving this data for
long-term analysis.

It integrates with the
[`metatargetr`](https://github.com/favstats/metatargetr) package to
fetch audience targeting data directly from Meta’s GitHub releases.

## Key Features

- **Automated Data Retrieval:** `get_targeting_db` from
  [`metatargetr`](https://github.com/favstats/metatargetr) package
  enables easy access to targeting datasets stored as `.parquet` files
  on GitHub.

- **Support for Multiple Countries:** Retrieve data across a wide range
  of countries using their ISO codes.

- **Custom Timeframes:** Specify timeframes (e.g., `LAST_30_DAYS`) to
  tailor the analysis to specific periods.

- **Data Cleaning and Integration:** Seamlessly combines data from
  different sources, such as Meta’s reports and the
  [PartyFacts](https://partyfacts.herokuapp.com/) database, into one
  unified dataset.

## Example Use Case

A typical workflow might involve:

1.  Specifying a country (e.g., “DE” for Germany) and timeframe (e.g.,
    last 30 days) as well as from which date it should count (ds =
    “2024-10-25”).

2.  Using the `get_targeting_db` function to fetch the latest targeting
    data:

    ``` r
    latest_data <- get_targeting_db(the_cntry = "DE", tf = 30, ds = "2024-10-25")
    ```

## Year-Sharded Releases (December 2026+)

Starting December 2, 2026, targeting datasets are published under
year-sharded GitHub release tags (`<ISO2>-last_<tf>_days-<year>`, for
example `US-last_7_days-2026`, `US-last_30_days-2026`, and
`US-last_90_days-2026`) to stay under GitHub’s 1,000-asset-per-release
limit.

- Legacy unsharded tags (for example `US-last_7_days`) stop around late
  November 2026 (`2026-11-30.parquet` for `US-last_7_days` and
  `US-last_90_days`, `2026-11-29.parquet` for `US-last_30_days`).
- New daily files live under the `-<year>` tag (for example
  `US-last_7_days-2026` starting at `2026-12-01.parquet`, and
  `US-last_30_days-2026` starting at `2026-11-30.parquet`).
- If you use `metatargetr`, upgrade to `v0.0.13` or later
  (`remotes::install_github("favstats/metatargetr")` or
  `remotes::install_github("favstats/metatargetr@v0.0.13")`).
  `get_targeting_db()` and `get_targeting_metadata()` automatically
  check both year-sharded and legacy tags.
- If you download Parquet files directly via URL, use
  `<ISO2>-last_<tf>_days-<year>/<YYYY-MM-DD>.parquet` for files archived
  on or after December 2, 2026.
- EU-27 countries are excluded from active targeting updates and remain
  at their frozen archive snapshots.

------------------------------------------------------------------------

## Citing `metatargetr`

If you use the `metatargetr` package or data from its database in your
research, publications, or other outputs, please ensure you provide
proper attribution. This helps recognize the effort and resources
required to maintain and provide access to these data.

### Citation Format

> Votta, Fabio, & Mendoza, Philipp. (2024). `metatargetr`: A package for
> parsing and analyzing ad library and targeting data. GitHub. Available
> at: <https://github.com/favstats/metatargetr>

### BibTeX Entry

``` bibtex
@misc{votta2024metatargetr,
  author = {Votta, Fabio and Mendoza, Philipp},
  title = {metatargetr: A package for parsing and analyzing ad library and targeting data},
  year = {2024},
  publisher = {GitHub},
  url = {https://github.com/favstats/metatargetr}
}
```

### Additional Notes

If you use data from the `metatargetr` database, please include the
following acknowledgement in your work:

> Data were retrieved from the `metatargetr` database, maintained by
> Fabio Votta. The database archives targeting data from the Meta Ad
> Library and Google Transparency Report. For more information, visit
> <https://github.com/favstats/metatargetr>.

By including these citations and acknowledgements, you help support the
continued development of `metatargetr` and its associated resources.
Thank you for your collaboration!

------------------------------------------------------------------------
