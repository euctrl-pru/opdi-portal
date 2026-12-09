<!-- Written by tools/gen_item_figures.py from assets/accuracy/item_accuracy.csv; do not edit. -->

| What | Kind | Value | Out of | Label | Compared with |
|---|---|---|---|---|---|
| Departures with an ATOT | availability | 52.1 % | 7,849,898 | partial | OPDI flight events |
| Recorded take-offs with an ATOT | availability | 81.3 % | 1,179,240 | high | EUROCONTROL APDF airport data (Europe) |
| ATOT within 60 s of the record | accuracy | 93.1 % | 958,300 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT: median difference from the record | accuracy | 20 s | 958,300 |  | EUROCONTROL APDF airport data (Europe) |
| ATOT: 90th percentile of the difference | accuracy | 55 s | 958,300 |  | EUROCONTROL APDF airport data (Europe) |
| Arrivals with an ALDT | availability | 65.3 % | 7,191,185 | partial | OPDI flight events |
| Recorded landings with an ALDT | availability | 81.9 % | 1,186,082 | high | EUROCONTROL APDF airport data (Europe) |
| ALDT within 60 s of the record | accuracy | 94.4 % | 971,460 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT: median difference from the record | accuracy | 18 s | 971,460 |  | EUROCONTROL APDF airport data (Europe) |
| ALDT: 90th percentile of the difference | accuracy | 50 s | 971,460 |  | EUROCONTROL APDF airport data (Europe) |
| ATOT from the runway pass (method acdm) within 60 s | accuracy | 94.4 % | 665,231 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT from the runway window (method legacy) within 60 s | accuracy | 90.2 % | 293,069 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT from the runway pass (method acdm) within 60 s | accuracy | 96.3 % | 709,004 | good | EUROCONTROL APDF airport data (Europe) |
| ALDT from the runway window (method legacy) within 60 s | accuracy | 89.2 % | 262,456 | good | EUROCONTROL APDF airport data (Europe) |
| ATOT within 60 s of Network Manager, at airports without APDF data | accuracy | 85.4 % | 302,150 | good | Network Manager data (Europe) |
| ALDT within 60 s of Network Manager, at airports without APDF data | accuracy | 69.1 % | 350,707 | good | Network Manager data (Europe) |
| Take-off runway equal to the record | accuracy | 99.2 % | 944,873 | good | EUROCONTROL APDF airport data (Europe) |
| Landing runway equal to the record | accuracy | 98.7 % | 955,962 | good | EUROCONTROL APDF airport data (Europe) |

: 61 days together (August and September 2026). "Out of" is the number of flights, records or compared values the share is computed over, to four significant figures. {.striped}

Per airport, at every airport: [take-off times](../accuracy/index.qmd#take-off), [landing times](../accuracy/index.qmd#landing).
