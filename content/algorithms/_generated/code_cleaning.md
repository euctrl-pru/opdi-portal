<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`clean_tracks`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py#L540)<br><span class="code-ref-file">[cleaning/native.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py)</span> | Runs the six cleaning stages on each track in order. | — |
| [`mask_stale_broadcasts`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py#L217)<br><span class="code-ref-file">[cleaning/native.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py)</span> | Empties values repeated without a new measurement. | — |
| [`mask_derivative_spikes`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py#L447)<br><span class="code-ref-file">[cleaning/native.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py)</span> | Empties values taking part in two over-limit changes. | — |
| [`mask_isolated_points`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py#L471)<br><span class="code-ref-file">[cleaning/native.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py)</span> | Empties values with no neighbour of the same field within 20 s. | — |
| [`add_segment_id`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py#L512)<br><span class="code-ref-file">[cleaning/native.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/cleaning/native.py)</span> | Starts a new segment after a silence of 300 s or more. | — |
| [`CleaningConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/cleaning.py#L8)<br><span class="code-ref-file">[config/cleaning.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/cleaning.py)</span> | Limits and switches of every cleaning stage. | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.CleaningConfig) |

: The code of this algorithm. {.striped .code-refs}
