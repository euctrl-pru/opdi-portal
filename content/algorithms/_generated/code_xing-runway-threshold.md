<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`_threshold_plane`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py#L1710)<br><span class="code-ref-file">[pipeline/runway_ops.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py)</span> | Interpolates the sign change of along-track distance at the threshold. | — |
| [`_last_low_threshold_crossing`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py#L1863)<br><span class="code-ref-file">[pipeline/runway_ops.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py)</span> | Keeps the last crossing per landing at most 300 ft high. | — |
| [`THRESHOLD_PLANE_HYSTERESIS_NM`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py#L122)<br><span class="code-ref-file">[pipeline/runway_ops.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py)</span> | The 0.05 NM dead band either side of the threshold. | — |
| [`ARRIVAL_LEAD_SECONDS`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py#L153)<br><span class="code-ref-file">[pipeline/runway_ops.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py)</span> | Adds the 60 s of reports before the arrival pass. | — |
| [`runway_milestones`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py#L1890)<br><span class="code-ref-file">[pipeline/runway_ops.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/runway_ops.py)</span> | Emits the xing-runway-threshold event of each landing. | — |

: The code of this algorithm. {.striped .code-refs}
