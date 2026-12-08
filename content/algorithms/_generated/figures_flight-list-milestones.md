<!-- Written by tools/gen_item_figures.py from assets/accuracy/item_accuracy.csv; do not edit. -->

| What | Kind | Value | Out of | Label | Compared with |
|---|---|---|---|---|---|
| Departures with atot | availability | 51.1 % | 365,500 | partial | OPDI flight list |
| Arrivals with aldt | availability | 65.5 % | 333,200 | partial | OPDI flight list |
| Departures with aobt | availability | 17.6 % | 365,500 | low | OPDI flight list |
| Arrivals with aibt | availability | 19.4 % | 333,200 | low | OPDI flight list |
| Departures with stnd_dep | availability | 13.3 % | 365,500 | low | OPDI flight list |
| Arrivals with c40_arr | availability | 79.1 % | 333,200 | partial | OPDI flight list |
| atot within 60 s of the record | accuracy | 93.2 % | 46,340 | good | EUROCONTROL APDF airport data (Europe) |
| aobt within 60 s of the record | accuracy | 48.6 % | 20,090 | limited | EUROCONTROL APDF airport data (Europe) |
| rwy_dep equal to the recorded runway | accuracy | 99.0 % | 45,680 | good | EUROCONTROL APDF airport data (Europe) |
| rwy_arr equal to the recorded runway | accuracy | 98.6 % | 46,230 | good | EUROCONTROL APDF airport data (Europe) |
| stnd_dep equal to the recorded stand | accuracy | 58.7 % | 16,140 | fair | EUROCONTROL APDF airport data (Europe) |
| stnd_arr equal to the recorded stand | accuracy | 72.6 % | 14,930 | fair | EUROCONTROL APDF airport data (Europe) |

: Three days together (10, 14 and 17 June 2026). "Out of" is the number of flights, records or compared values the share is computed over, to four significant figures. {.striped}

Per airport, at the 100 busiest European airports and the 100 busiest airports worldwide: [rwy_dep](../accuracy/airports.qmd#runway-dep), [rwy_arr](../accuracy/airports.qmd#runway-arr), [stnd_dep](../accuracy/airports.qmd#stand-dep), [stnd_arr](../accuracy/airports.qmd#stand-arr).
