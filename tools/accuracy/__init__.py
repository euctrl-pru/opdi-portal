"""The accuracy calculation of the OPDI website, from the published OPDI files.

See ``tools/README.md`` ("accuracy") and ``python3 -m tools.accuracy --help``.
Modules:

- :mod:`.store`: the local store of published files, filled from the public bucket;
- :mod:`.references`: the EUROCONTROL reference files and the OurAirports copy;
- :mod:`.extract`: one day into small tables (DuckDB);
- :mod:`.scoring`: the tables from the extracts (pandas);
- :mod:`.cli`: the commands ``fetch``, ``extract``, ``tables`` and ``run``.
"""

#: Raised when a change to the code changes what the tables say.
TOOL_VERSION = "1.0.0"
