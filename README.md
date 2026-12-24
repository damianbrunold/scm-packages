# scm-packages

The packages of the [dabscm](../dabscm) package repository
<https://scm-packages.dabr.ch/>. Users install them with `scm install <name>`.

- `packages/<name>/`: `package.scm` (the description), `lib/` (the libraries),
  `tests/test*.scm`, `README.md`, `LICENSE`.
- `build.scm`: tests on Java, C# and native, builds, publishes.
- `site/`: the repository itself, static files for the web server (not in git).

## Publishing

Once: `scm pkg keygen` for the active key, and again with `--key-file` for the
reserve key. Put both **public** keys into `default-repository-keys` in dabscm's
`scm-lib/libraries/scm-package.sld`. Keep both key files and their passphrases
offline as well, the reserve key only there.

For a release, change the version in `package.scm`, then:

```sh
scm build.scm publish        # tests, builds, signs site/index
./update-site.sh             # uploads site/, then copies it to the backup server
```

It uploads the archives first and then `site/index`, so that the index never names an
archive that is not there yet. A published version never changes; a
mistake needs a new version, and `scm pkg withdraw <name>@<version> --to site` takes
back the bad one.

**Keep `site/` backed up.** The index is only there, and clients refuse an index
with a lower serial number than the one they have seen.

The index expires after 180 days: run `scm build.scm refresh` before that,
then `./update-site.sh`.
