# New England Indy Pass snow report

Compiles the current snow report for the 31 New England alpine resorts on the Indy Pass into one sortable page. It's a personal, non-commercial project.

- **Site:** https://mello.github.io/indy_report/ (search engines are asked not to index it)
- **Updates:** every morning at 7:30 am Eastern (8:30 during daylight time), from a GitHub Action. To refresh now, go to Actions → "Update snow report" → Run workflow.
- **Data:** each resort's [OnTheSnow](https://www.onthesnow.com) ski report page, as posted by the resort.

## How it works

`scripts/update_snow_report.R` reads `data/resorts.csv`, fetches each OnTheSnow page (politely: one request every 1.5 seconds, with an identifying user agent), and pulls the fields out of the page text with regular expressions. It writes:

- `data/snow_report_latest.csv`: one row per resort, always all 31
- `data/history/snow_report_<date>.csv`: a dated copy. The Action commits it daily, so a season's history builds up in the repo.
- `site/index.html`: `site/template.html` with the data embedded. This is generated and not committed.

The workflow is `.github/workflows/update.yml`. It runs the script, commits the CSV, and deploys `site/index.html` to GitHub Pages.

**Snowfall forecasts** are not part of the daily run. The page fetches them live from the National Weather Service (`api.weather.gov/gridpoints/<nws_grid>`) each time someone opens it, for the resorts shown as cards. It sums the forecast snowfall up to 7am tomorrow and over the next 72 hours, and offers both as sorts. If NWS is unreachable, the rest of the page works as usual. Nothing from the forecasts is saved.

## Running locally

Run from the project root (not from `scripts/`):

```sh
Rscript scripts/update_snow_report.R                       # live run, about 40 seconds
Rscript scripts/update_snow_report.R --from-dir <folder>   # parse saved pages, e.g. vermont_jay-peak.html; no web requests
```

Then open `site/index.html` in a browser.

## When something breaks

Check the console summary (or the Action's log). A "Parse error" or "Fetch error" status, or a jump in missing values, usually means OnTheSnow changed its page wording. The regexes are in `parse_snow_report()`. If more than half the fetches fail, the script stops without writing, so the last good page stays up.

If OnTheSnow returns a server error or doesn't answer, the script waits 15 seconds and tries once more. If that also fails, it keeps the resort's result from the previous run (`carried_over` = TRUE in the CSV), and the card says OnTheSnow didn't answer. Parse errors are never carried over, so a change in OnTheSnow's wording stays visible.

## Files

- `data/resorts.csv`: the resort list, built from indyskipass.com/our-resorts in Dec 2026. Columns: name, state, `source` (`onthesnow` or blank), OnTheSnow path, the resort's own conditions page, a trail map link, coordinates (from the Indy Pass listing; used for the National Weather Service forecast link), and `nws_grid`, the NWS forecast grid cell containing those coordinates. Most trail map links point to the image on the resort's Indy Pass page, so they can break when Indy uploads a new map. Edit this file when the Indy Pass roster changes, then run `Rscript scripts/lookup_nws_grids.R` to fill in `nws_grid` for new resorts.
- `scripts/lookup_nws_grids.R`: one-time helper that looks up each resort's NWS grid cell (`api.weather.gov/points`) and writes the `nws_grid` column.
- `site/template.html`: the page design. The script replaces `__SNOW_DATA__` with the JSON data.
- `site/robots.txt`: asks search engines to stay out.
- `site/favicon.svg`, `site/apple-touch-icon.png`: the mountain icon for browser tabs and phone home screens (drawn for this project).

## Known gaps

- Middlebury Snowbowl, Granite Gorge, McIntyre, Veterans Memorial and Big Rock aren't on OnTheSnow. They appear as "No report" with a link to their own page. OpenSnow carries Middlebury, but its terms forbid scraping, so it isn't used. The others weren't worth custom scrapers.
- Catamount is filed under New York on OnTheSnow but is listed as MA here, matching Indy Pass.
- The numbers are whatever each resort last posted. The "Updated" column shows each report's date, and reports three or more days old are flagged.
- Cross-country centers (about 15 in New England) are excluded.
- GitHub pauses scheduled workflows in public repos after 60 days without activity. The daily commits should count as activity, but if updates stop, re-enable the workflow in the Actions tab.
