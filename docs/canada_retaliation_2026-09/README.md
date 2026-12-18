# Foreign retaliation in the model (September 2026)

How retaliation is represented in GTAP, what was found to be wrong with it,
and the sources behind the shock file introduced with the
tracker_actual_2026-09-09 scenario. Prepared September 9, 2026.

## How retaliation enters the model

Retaliation is a set of GEMPACK shock lines, one per GTAP commodity and
partner region, giving the percentage-point change in the tariff that US
exports face. The lines live in config/scenarios/<scenario>/retaliation/
shocks.txt. When the scenario's `gtap.include_retaliation` flag is true,
Step 0b appends them to the GTAP command file after the US tariff shocks.
GTAP runs once per scenario at the reference date (end-2026), so retaliation
is a single static level, not a path. It affects GDP, exports, and sector
output. It does not enter the import effective tariff rate, tariff revenue,
or the consumer price effect.

Units follow the US side: percentage points written straight into GTAP's
tariff shock variable. Strictly that variable is the percent change in one
plus the rate, so both sides carry a small approximation when the baseline
tariff is not near zero. It is left consistent rather than corrected on one
side only.

## What was wrong

- **Retaliation was off in every published run from June 25 to August 24,
  2026.** The June 25 commit that moved inputs to the tracker bundle deleted
  the per-scenario shock files and set the flag to false in every scenario.
  Runs before June 25 had it on.
- **The file that was on before June 25 was a mid-2025 snapshot** with two
  Canadian lines (25 points on iron and steel and on non-ferrous metals),
  about 45 Chinese lines at 10 to 25 points, and a UK adjustment. By 2026 it
  was stale in both directions.

## Canadian retaliation in force, September 2026

| Measure | In force | Rate | Base |
|---|---|---|---|
| United States Surtax Order (2026), P.C. 2026-0785 | Sep 8, 2026 | 15% (21 items), 25% (172), 50% (142) | C$27.6B, about US$20B |
| Steel and aluminum surtax, P.C. 2026-0786 | Sep 8, 2026 | 25% raised to 50% on most lines | C$15.6B |
| Motor vehicles surtax | Apr 9, 2025 | 25%, CUSMA-content reduction, remission quotas | US vehicle exports ~C$35B |

The 2026 order mirrors the US Section 338 action, matching the US rate on
each good. No CUSMA exemption. No expiry. The broad March 2025 consumer
goods list was repealed September 1, 2025. Canada has not responded to the
September 8 US import bans.

**Steel and aluminum after September 1, 2025.** The WTO-IMF tracker shows
Canada's tariff on US iron and steel and non-ferrous metals dropping to zero
on that date. This is wrong. The September 2025 order repealed the consumer
goods order and removed about C$14 billion of non-metal goods from the
metals order, leaving all steel and aluminum lines at 25 percent with no
CUSMA carve-out. Canada's Budget 2025 forecasts C$3.2 billion of gross
collections from the metals order in fiscal 2025-26. The Gazette text with
the regulatory impact statement and the CBSA notice are saved beside this
file. Canada remits roughly half of gross metals collections as input
relief; the shock file uses statutory rates and does not haircut for this.

## Other partners, September 2026

| Partner | Status |
|---|---|
| China | Flat 10% on all US goods; 15% coal and LNG, 10% crude, farm machinery, large cars; 2018-19 Section 301 lists still at 5 to 25%. Suspended 24 points expire around Nov 10, 2026 |
| EU | Countermeasures adopted and fully suspended; zero collected. Tariff cuts on US goods under the 2025 deal are in force |
| UK | Tariff cuts on US goods under the 2025 deal |
| India | Small residual of withdrawn concessions; India is inside ROW in the model and is not shocked |
| Mexico | None. The December 2025 general tariff increase does not apply to USMCA-origin goods |
| Brazil, Turkey, Japan, Korea, others | None |

## Data sources

- **WTO-IMF Tariff Tracker, tariff actions** (ttd.wto.org/en/reports/tariff-actions).
  Trade-weighted tariff changes by reporter, partner, GTAP sector, and date,
  from a January 1, 2025 baseline with fixed 2024 weights. Free, requires an
  email address. Files for Canada, China, the EU, India, Mexico, and the UK
  are in resources/retaliation/. Current to September 2026 for the events it
  has coded, but the Canadian September 2026 orders are absent and the Canadian
  metals series is wrong as described above.
- **Canadian legal texts.** Orders in Council P.C. 2026-0785 and 2026-0786,
  CBSA Customs Notices 26-23 and 25-11, Canada Gazette SOR/2025-181, Budget
  2025 Annex 1. Extracted 8-digit schedules are in resources/retaliation/canada/.
- **Global Tariff Database, trade-war extension** (Rodríguez-Clare, Teti,
  Ulate, Vásquez, Zárate). HS6 bilateral rates for 199 partners through
  September 1, 2025, with 2017 trade values. Used here only for Canada's
  HS6 imports from the US as weights (resources/retaliation/canada/).
- **PIIE, Chad Bown trade war timeline 2.0.** Public sheet of dated events
  through August 25, 2026 with links to legal instruments. No HS codes.
- Not useful for this purpose: Reed Smith, Tax Foundation, Brookings, and
  Atlantic Council trackers carry no HS codes on the retaliation side. WITS
  and Market Access Map are years behind.

## How the shock file is built

`Rscript build_retaliation_shocks.R <scenario> [--as-of YYYY-MM-DD]`

1. Reads the WTO-IMF files, keeps partner = USA, takes the latest change on
   or before the as-of date for each reporter and sector.
2. Replaces Canada entirely except autos: the two September 2026 schedules
   are mapped from 8-digit items to HS6 to GTAP sectors and weighted by
   Canada's 2017 imports from the US. Where an HS6 is in both orders the
   higher rate applies. The WTO autos figure is kept since that surtax is
   unchanged. Covered trade checks against the announced totals: US$18.8B
   for the new order against about US$20B announced, US$11.8B for metals
   against about US$12B.
3. Drops Mexico. India is not a model partner region.
4. Writes shocks.txt and retaliation_by_sector.csv into the scenario's
   retaliation folder.

Result for tracker_actual_2026-09-09: 91 shock lines. Canada 20 sectors
(iron and steel 46 points, fabricated metals 27, dairy 25, sugar 20, non-
ferrous metals 20, autos 17, apparel 16); China 41 sectors averaging 26
points; EU 26 sectors of cuts averaging 2.5 points; UK 4 sectors of cuts.
The per-sector table is saved beside this file.

## Files

- retaliation_by_sector_2026-09-09.csv: sector values, sources, and the
  share of each sector's Canadian imports from the US covered by an order.
- sor2025-181_gazette.txt: the September 2025 order with its regulatory
  impact statement, which settles the steel and aluminum question.
- cbsa_cn25-11.txt, cbsa_cn26-23.txt: CBSA notices for the metals order and
  the 2026 order.
