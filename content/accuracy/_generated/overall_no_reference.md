<!-- Written by tools/gen_accuracy_tables.py from assets/accuracy/; do not edit. -->

| Item | Values, lowest day | Values, median day | Values, highest day | Available among OPDI's flights (61 days) | What a reference would need to be |
|---|---|---|---|---|---|
| [`first_seen` (flight list)](../algorithms/flight-list.qmd#first-last-seen) | 168,982 | 187,953 | 199,327 | 100.0 % high | none needed: they are the times of the first and last report received |
| [`last_seen` (flight list)](../algorithms/flight-list.qmd#first-last-seen) | 168,982 | 187,953 | 199,327 | 100.0 % high | none needed: they are the times of the first and last report received |
| [`first_seen`](../algorithms/flight-list.qmd#first-last-seen) | 168,112 | 187,034 | 198,318 | 99.5 % high | none needed: they are the times of the first and last report received |
| [`last_seen`](../algorithms/flight-list.qmd#first-last-seen) | 168,112 | 187,034 | 198,318 | 99.5 % high | none needed: they are the times of the first and last report received |
| [`go-around`](../algorithms/flight-events.qmd#go-around) | 252 | 542 | 823 | 0.4 % low | records of go-arounds from the airport or air traffic control |
| [`runway-crossing-entry`](../algorithms/flight-events.qmd#runway-crossings) | 87 | 140 | 203 | 0.1 % low | records of runway crossings from the airport or air traffic control |
| [`runway-crossing-vacated`](../algorithms/flight-events.qmd#runway-crossings) | 87 | 140 | 203 | 0.1 % low | records of runway crossings from the airport or air traffic control |
| [`entry-apron`](../algorithms/flight-events.qmd#surface-events) | 58,767 | 67,253 | 75,432 | 26.1 % low | records of the taxi route or of surface movement radar |
| [`exit-apron`](../algorithms/flight-events.qmd#surface-events) | 58,767 | 67,253 | 75,432 | 26.0 % low | records of the taxi route or of surface movement radar |
| [`entry-taxiway`](../algorithms/flight-events.qmd#surface-events) | 563,141 | 630,469 | 782,514 | 38.8 % low | records of the taxi route or of surface movement radar |
| [`exit-taxiway`](../algorithms/flight-events.qmd#surface-events) | 563,141 | 630,469 | 782,514 | 38.8 % low | records of the taxi route or of surface movement radar |
| [`entry-threshold`](../algorithms/flight-events.qmd#surface-events) | 2,780 | 3,559 | 4,505 | 1.9 % low | records of the taxi route or of surface movement radar |
| [`exit-threshold`](../algorithms/flight-events.qmd#surface-events) | 2,780 | 3,559 | 4,505 | 1.9 % low | records of the taxi route or of surface movement radar |
| [`entry-deicing_pad`](../algorithms/flight-events.qmd#surface-events) | 418 | 667 | 835 | 0.2 % low | records of the taxi route or of surface movement radar |
| [`exit-deicing_pad`](../algorithms/flight-events.qmd#surface-events) | 418 | 667 | 835 | 0.2 % low | records of the taxi route or of surface movement radar |
| [`entry-hangar`](../algorithms/flight-events.qmd#surface-events) | 233 | 392 | 692 | 0.1 % low | records of the taxi route or of surface movement radar |
| [`exit-hangar`](../algorithms/flight-events.qmd#surface-events) | 233 | 392 | 692 | 0.1 % low | records of the taxi route or of surface movement radar |
| [`top-of-climb`](../algorithms/flight-events.qmd#tops) | 153,651 | 170,046 | 181,505 | 90.8 % high | a measured vertical profile of the flight |
| [`top-of-descent`](../algorithms/flight-events.qmd#tops) | 153,643 | 170,041 | 181,500 | 90.8 % high | a measured vertical profile of the flight |
| [`level-start`](../algorithms/flight-events.qmd#level-segments) | 464,749 | 565,415 | 608,237 | 79.7 % partial | a measured vertical profile of the flight |
| [`level-end`](../algorithms/flight-events.qmd#level-segments) | 464,749 | 565,415 | 608,237 | 79.7 % partial | a measured vertical profile of the flight |
| [`level-off-climb-start`](../algorithms/flight-events.qmd#level-offs) | 93,985 | 117,977 | 133,375 | 22.2 % low | a measured vertical profile of the flight |
| [`level-off-climb-end`](../algorithms/flight-events.qmd#level-offs) | 93,985 | 117,977 | 133,375 | 22.2 % low | a measured vertical profile of the flight |
| [`level-off-descent-start`](../algorithms/flight-events.qmd#level-offs) | 249,113 | 286,292 | 322,385 | 44.3 % low | a measured vertical profile of the flight |
| [`level-off-descent-end`](../algorithms/flight-events.qmd#level-offs) | 249,113 | 286,292 | 322,385 | 44.3 % low | a measured vertical profile of the flight |
| [`xing-fl50`](../algorithms/flight-events.qmd#flight-level-crossings) | 168,092 | 184,385 | 197,957 | 59.2 % partial | a measured vertical profile of the flight |
| [`xing-fl70`](../algorithms/flight-events.qmd#flight-level-crossings) | 164,720 | 179,129 | 192,917 | 57.5 % partial | a measured vertical profile of the flight |
| [`xing-fl100`](../algorithms/flight-events.qmd#flight-level-crossings) | 159,618 | 173,605 | 185,917 | 55.1 % partial | a measured vertical profile of the flight |
| [`xing-fl245`](../algorithms/flight-events.qmd#flight-level-crossings) | 134,907 | 145,917 | 153,376 | 45.0 % low | a measured vertical profile of the flight |
| [`xing-50nm`, inbound](../algorithms/flight-events.qmd#distance-rings) | 83,305 | 92,803 | 99,191 | 75.6 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-50nm`, outbound](../algorithms/flight-events.qmd#distance-rings) | 88,876 | 98,510 | 105,725 | 73.7 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-60nm`, inbound](../algorithms/flight-events.qmd#distance-rings) | 79,698 | 88,706 | 95,153 | 72.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-60nm`, outbound](../algorithms/flight-events.qmd#distance-rings) | 84,985 | 94,094 | 101,190 | 71.0 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-110nm`, inbound](../algorithms/flight-events.qmd#distance-rings) | 70,297 | 77,481 | 83,622 | 64.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-110nm`, outbound](../algorithms/flight-events.qmd#distance-rings) | 74,016 | 81,077 | 87,798 | 62.3 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-120nm`, inbound](../algorithms/flight-events.qmd#distance-rings) | 69,005 | 76,146 | 81,952 | 63.6 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-120nm`, outbound](../algorithms/flight-events.qmd#distance-rings) | 72,533 | 79,213 | 85,767 | 60.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c50_arr` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 81,150 | 89,100 | 96,153 | 75.5 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c50_dep` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 86,641 | 94,839 | 102,425 | 73.7 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c60_arr` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 78,213 | 85,930 | 92,803 | 72.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c60_dep` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 83,507 | 91,337 | 98,828 | 71.0 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c110_arr` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 69,682 | 76,603 | 82,585 | 64.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c110_dep` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 73,398 | 80,212 | 86,776 | 62.3 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c120_arr` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 68,398 | 75,252 | 80,941 | 63.6 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`c120_dep` (flight list)](../algorithms/flight-events.qmd#distance-rings) | 71,889 | 78,432 | 84,793 | 60.9 % partial | crossing times of this circle; the APDF data give only the 40 and 100 NM circles |
| [`xing-fir`](../algorithms/flight-events.qmd#fir-crossings) | 294,463 | 313,138 | 329,050 | 44.9 % low | records of the times each flight entered each FIR |
| [`holding-start`](../algorithms/flight-events.qmd#holding) | 657 | 1,070 | 1,354 | 0.7 % low | records of holds from air traffic control |
| [`holding-end`](../algorithms/flight-events.qmd#holding) | 657 | 1,070 | 1,354 | 0.7 % low | records of holds from air traffic control |
| [`holding_duration_s`](../algorithms/flight-events.qmd#holding) | 657 | 1,070 | 1,354 | 0.5 % low | records of holds from air traffic control |
| [`holding_distance_nm`](../algorithms/flight-events.qmd#holding) | 657 | 1,070 | 1,354 | 0.5 % low | records of holds from air traffic control |
| [`holding_circuits`](../algorithms/flight-events.qmd#holding) | 657 | 1,070 | 1,354 | 0.5 % low | records of holds from air traffic control |
| [`pms-leg-entry`](../algorithms/flight-events.qmd#point-merge) | 363 | 640 | 885 | 0.5 % low | records of the instructions given to each arrival |
| [`pms-leg-exit`](../algorithms/flight-events.qmd#point-merge) | 363 | 640 | 885 | 0.5 % low | records of the instructions given to each arrival |
| [`pms-merge-point`](../algorithms/flight-events.qmd#point-merge) | 3,156 | 4,184 | 4,875 | 3.5 % low | records of the instructions given to each arrival |
| [`pms_leg_time_s`](../algorithms/flight-events.qmd#point-merge) | 363 | 640 | 885 | 0.3 % low | records of the instructions given to each arrival |
| [`pms_leg_distance_nm`](../algorithms/flight-events.qmd#point-merge) | 363 | 640 | 885 | 0.3 % low | records of the instructions given to each arrival |
| [`pms_direct_to_distance_nm`](../algorithms/flight-events.qmd#point-merge) | 363 | 640 | 885 | 0.3 % low | records of the instructions given to each arrival |
| [`time_passed_s`](../algorithms/flight-measurements.qmd#time-passed) | 6,081,722 | 6,802,268 | 7,459,413 | 100.0 % high | none needed: it is the time between two report times |

: Items with no reference to compare with: how many there are each day. {.striped .hover}
