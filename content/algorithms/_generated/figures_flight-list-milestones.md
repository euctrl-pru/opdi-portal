<!-- Written by tools/gen_item_figures.py from assets/accuracy/item_accuracy.csv; do not edit. -->

| What | Kind | Value | Out of | Label | Compared with |
|---|---|---|---|---|---|
| Departures with atot | availability | 52.1 % | 7,849,898 | partial | OPDI flight list |
| Arrivals with aldt | availability | 65.3 % | 7,191,185 | partial | OPDI flight list |
| Departures with aobt | availability | 18.6 % | 7,849,898 | low | OPDI flight list |
| Arrivals with aibt | availability | 20.6 % | 7,191,185 | low | OPDI flight list |
| Departures with stnd_dep | availability | 13.6 % | 7,849,898 | low | OPDI flight list |
| Arrivals with c40_arr | availability | 79.0 % | 7,191,185 | partial | OPDI flight list |
| atot within 60 s of the record | accuracy | 93.1 % | 958,004 | good | EUROCONTROL APDF airport data (Europe) |
| aobt within 60 s of the record | accuracy | 47.9 % | 463,989 | limited | EUROCONTROL APDF airport data (Europe) |
| rwy_dep equal to the recorded runway | accuracy | 99.2 % | 944,590 | good | EUROCONTROL APDF airport data (Europe) |
| rwy_arr equal to the recorded runway | accuracy | 98.7 % | 955,754 | good | EUROCONTROL APDF airport data (Europe) |
| stnd_dep equal to the recorded stand | accuracy | 57.3 % | 375,920 | fair | EUROCONTROL APDF airport data (Europe) |
| stnd_arr equal to the recorded stand | accuracy | 71.1 % | 353,685 | fair | EUROCONTROL APDF airport data (Europe) |

: 61 days together (August and September 2026). "Out of" is the number of flights, records or compared values the share is computed over, to four significant figures. {.striped}

Per airport, at every airport: [rwy_dep](../accuracy/index.qmd#runway-dep), [rwy_arr](../accuracy/index.qmd#runway-arr), [stnd_dep](../accuracy/index.qmd#stand-dep), [stnd_arr](../accuracy/index.qmd#stand-arr).
