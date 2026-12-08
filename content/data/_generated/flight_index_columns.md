<!-- Written by tools/gen_data_dictionary.py from src/opdi/output/schema.py in the opdi repository. Do not edit by hand. -->

| Column | Type | Unit | Description |
|---|---|---|---|
| `flight_id` | string |  | Unique identifier of the flight. Usually it is the identifier of its track (the position reports of one aircraft under one call sign). |
| `icao24` | string |  | ICAO 24-bit address of the aircraft's transponder, written as six hexadecimal characters. |
| `flt_id` | string |  | Call sign broadcast by the aircraft, for example DLH123. |
| `adep` | string |  | Departure airport, as its four-letter ICAO code. NULL when no departure airport could be identified, which includes every overflight. |
| `ades` | string |  | Destination airport, as its four-letter ICAO code. NULL when no destination airport could be identified, which includes every overflight. |
| `first_seen` | timestamp | UTC | Time of the first position report of the flight received by the OpenSky Network. |
| `last_seen` | timestamp | UTC | Time of the last position report of the flight received by the OpenSky Network. |
| `dof` | date | UTC | Date of the flight: the day on which its track was first seen. A day's files hold the flights of that date. |
| `file` | string |  | Path of the flight list file that holds the flight, relative to the published folder, for example flight_list/year=2026/dof=2026-06-14/flight_list_20260614.parquet. |
