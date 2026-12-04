# Frozen capture rows

`<major>.<minor>.rows` holds the rows the oracle of `CaptureTests` wrote at that schema version
(kind byte, 4-byte big-endian length, row bytes), and `<major>.<minor>.txt` holds what
`protoc --decode_raw` prints for each of them: their wire values, independent of our decoder and
of later renames.

A fixture exists for every **released** minor only. A minor is released once it reaches the main
branch (frontier): from then on, rows written at that minor may exist in a results database
somewhere, and every later reader of the same major must decode them. Freeze the fixture of a
minor when the change that introduces it lands, with

    make capture_fixture

which writes both files for the current `VERSION` major and the derived minor and refuses to
overwrite an existing fixture. A fixture is never edited, renamed or removed afterwards:
`make capture_history` (a required CI step) refuses any such change against the protected base.

`@runtest` decodes every fixture of the current major with the current reader and re-encodes it
byte-identically; the fixture of the current minor must also decode to the oracle's values and be
what the current oracle writes; and protoc's raw decode of every fixture must be its `.txt`.
