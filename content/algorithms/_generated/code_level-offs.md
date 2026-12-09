<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`classify_level_offs`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py#L468)<br><span class="code-ref-file">[pipeline/level_segments.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py)</span> | Classifies level segments as climb or descent level-offs. | — |
| [`calculate_level_off_events`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L320)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Emits level-off start and end events with a nearby position. | — |
| [`level_segments_pru`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py#L213)<br><span class="code-ref-file">[pipeline/level_segments.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py)</span> | Finds the geometric level segments the level-offs are read from. | — |
| [`attach_nearest_position`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/vertical_pru.py#L488)<br><span class="code-ref-file">[pipeline/vertical_pru.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/vertical_pru.py)</span> | Gives each event the position of the nearest report within 60 s. | — |
| [`EventConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py#L10)<br><span class="code-ref-file">[config/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py)</span> | Radius, heights and cruise box (level_analysis_radius_nm, level_min_altitude_*). | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.EventConfig) |

: The code of this algorithm. {.striped .code-refs}
