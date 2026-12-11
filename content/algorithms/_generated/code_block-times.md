<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`block_events`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py#L420)<br><span class="code-ref-file">[pipeline/ground.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py)</span> | Finds off-block and in-block times in each ground part. | — |
| [`_movement_runs`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py#L97)<br><span class="code-ref-file">[pipeline/ground.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py)</span> | Finds runs of sustained movement on the ground. | — |
| [`_from_stand_stop`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py#L1129)<br><span class="code-ref-file">[pipeline/ground.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py)</span> | Anchors the block time on the stand stop of the part. | — |
| [`_derived_groundspeed_between_positions_kt`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py#L67)<br><span class="code-ref-file">[pipeline/ground.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/ground.py)</span> | Works out ground speed from consecutive positions. | — |
| [`calculate_block_events`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L451)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Prepares the inputs and publishes AOBT and AIBT events. | — |
| [`EventConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py#L10)<br><span class="code-ref-file">[config/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py)</span> | Speed, duration and stand-stop thresholds (ground_*, block_time_*). | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.EventConfig) |

: The code of this algorithm. {.striped .code-refs}
