<!-- Written by tools/gen_item_figures.py from assets/accuracy/item_accuracy.csv; do not edit. -->

| What | Kind | Value | Out of | Label | Compared with |
|---|---|---|---|---|---|
| Departures with an ATOT | availability | 51.1 % | 365,500 | partial | OPDI flight events |
| Recorded take-offs with an ATOT | availability | 80.8 % | 57,340 | high | EUROCONTROL APDF airport data (Europe) |
| ATOT within 60 s of the record | accuracy | 93.2 % | 46,350 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT: median difference from the record | accuracy | 21 s | 46,350 |  | EUROCONTROL APDF airport data (Europe) |
| ATOT: 90th percentile of the difference | accuracy | 56 s | 46,350 |  | EUROCONTROL APDF airport data (Europe) |
| Arrivals with an ALDT | availability | 65.5 % | 333,200 | partial | OPDI flight events |
| Recorded landings with an ALDT | availability | 81.7 % | 57,550 | high | EUROCONTROL APDF airport data (Europe) |
| ALDT within 60 s of the record | accuracy | 94.5 % | 47,010 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT: median difference from the record | accuracy | 18 s | 47,010 |  | EUROCONTROL APDF airport data (Europe) |
| ALDT: 90th percentile of the difference | accuracy | 50 s | 47,010 |  | EUROCONTROL APDF airport data (Europe) |
| ATOT from the runway pass (method acdm) within 60 s | accuracy | 94.3 % | 27,580 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT from the runway window (method legacy) within 60 s | accuracy | 91.5 % | 18,770 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT from the runway pass (method acdm) within 60 s | accuracy | 97.1 % | 33,760 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT from the runway window (method legacy) within 60 s | accuracy | 87.9 % | 13,260 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT within 60 s of Network Manager, at airports without APDF data | accuracy | 85.5 % | 10,340 | good | Network Manager data (Europe) |
| ALDT within 60 s of Network Manager, at airports without APDF data | accuracy | 83.1 % | 13,120 | good | Network Manager data (Europe) |
| Take-off runway equal to the record | accuracy | 99.0 % | 45,700 | good | EUROCONTROL APDF airport data (Europe) |
| Landing runway equal to the record | accuracy | 98.6 % | 46,260 | good | EUROCONTROL APDF airport data (Europe) |

: Three days together (10, 14 and 17 June 2026). "Out of" is the number of flights, records or compared values the share is computed over, to four significant figures. {.striped}

Per airport, at the 100 busiest European airports and the 100 busiest airports worldwide: [take-off times](../accuracy/airports.qmd#take-off), [landing times](../accuracy/airports.qmd#landing).
