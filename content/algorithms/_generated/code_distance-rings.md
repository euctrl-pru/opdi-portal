<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`calculate_ring_crossing_events`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L734)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Measures distances to the flight's airports and emits ring crossings. | — |
| [`ring_crossings`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/crossings.py#L597)<br><span class="code-ref-file">[pipeline/crossings.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/crossings.py)</span> | Finds crossings of each circle with the 1 NM dead band. | — |
| [`threshold_crossings`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/crossings.py#L75)<br><span class="code-ref-file">[pipeline/crossings.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/crossings.py)</span> | Interpolates the crossing time and position between reports. | — |
| [`_enrich`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/flight_list_milestones.py#L705)<br><span class="code-ref-file">[pipeline/flight_list_milestones.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/flight_list_milestones.py)</span> | Fills c40_dep to c120_arr from the crossing events. | — |
| [`EventConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py#L10)<br><span class="code-ref-file">[config/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py)</span> | Radii, dead band and jump limits (ring_radii_nm, ring_hysteresis_nm). | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.EventConfig) |

: The code of this algorithm. {.striped .code-refs}
