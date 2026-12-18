<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`add_distance_measure`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L1813)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Adds up great-circle steps between positioned reports. | — |
| [`_distance_between_positions`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L1934)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Skips position jumps and bridges gaps with a straight line. | — |
| [`mark_position_jumps`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L1730)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Flags positions that jump away from the track and back. | — |
| [`measures_from_event_time`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L1605)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Interpolates the distance flown at each event's time. | — |
| [`EventConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py#L10)<br><span class="code-ref-file">[config/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py)</span> | Jump speed limit and tolerance (distance_max_implied_speed_kt, position_jump_allowance_nm). | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.EventConfig) |

: The code of this algorithm. {.striped .code-refs}
