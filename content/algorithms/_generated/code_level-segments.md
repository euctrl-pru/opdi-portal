<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->

The code on the `main` branch of [OPDI](https://github.com/euctrl-pru/OPDI), at commit [`aa198fa`](https://github.com/euctrl-pru/OPDI/tree/aa198faa678295994fe9951028ef61bb52bc1729). A name opens its definition.

| Code, and its file | What it does | Documentation |
|---|---|---|
| [`calculate_horizontal_segment_events`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L913)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Scores phases by fuzzy logic and emits level-start and level-end. | — |
| [`_smooth_phase`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L182)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Takes the most common phase within 30 s either side. | — |
| [`gaussmf`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py#L167)<br><span class="code-ref-file">[pipeline/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/events.py)</span> | Gaussian membership function of the fuzzy phase rules. | — |
| [`level_segments_pru`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py#L213)<br><span class="code-ref-file">[pipeline/level_segments.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/pipeline/level_segments.py)</span> | Geometric level segments of the vertical flight efficiency method. | — |
| [`EventConfig`](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py#L10)<br><span class="code-ref-file">[config/events.py](https://github.com/euctrl-pru/OPDI/blob/aa198faa678295994fe9951028ef61bb52bc1729/src/opdi/config/events.py)</span> | Phase, window and ground settings (phase_*, level_segment_*). | [documentation](https://euctrl-pru.github.io/OPDI/api/config.html#opdi.config.EventConfig) |

: The code of this algorithm. {.striped .code-refs}
