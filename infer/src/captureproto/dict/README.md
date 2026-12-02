# zstd dictionaries of the protobuf capture format

Each protobuf row of the capture database is one zstd frame, compressed with the dictionary of its
kind of payload (`CaptureFormat.dictionary_of_kind`); the frame names the dictionary by its id.

| id | file | trained on |
|---|---|---|
| 1 | `1-attributes.zdict` | procedure attributes |
| 2 | `2-cfg.zdict` | CFGs |
| 3 | `3-procnames.zdict` | callees and the procedure names of source files |
| 4 | `4-tenv.zdict` | per-file and global type environments |

The integer widths, a few bytes per source file, are compressed without a dictionary (id 0).

The dictionaries are trained by `train.py` from the captures of Infer's own test suites; `train.py
--check` retrains them and fails unless they come out byte for byte the same. Training is
deterministic for a given zstd version: these were trained with zstd 1.5.5.

They are append-only. A dictionary that has shipped is never changed, because the rows compressed
with it name its id: a retrained dictionary gets a new id, in `CaptureFormat.dictionaries` and in
`train.py`, and the old ones stay until the schema major version changes.
