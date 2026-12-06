# NA

## Agent skills

### Issue tracker

Issues and specs for this repo live as GitHub issues, managed with the
`gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

Issues move through five triage labels: needs-triage, needs-info,
ready-for-agent, ready-for-human, wontfix. See
`docs/agents/triage-labels.md`.

### Domain docs

Single-context: `CONTEXT.md` at the repo root plus `docs/adr/` for
decisions. See `docs/agents/domain.md`.

### Version bumps

Every PR that changes behaviour sets the version it delivers and writes
its `NEWS.md` entries under exactly that heading. So on `main`,
`Version:` in `DESCRIPTION` equals the top `NEWS.md` heading, and that
heading has entries. Nothing runs ahead: no `.9000` development version,
no empty heading opened for the next PR.

If the top version is already tagged, bump it. Commit the PR’s work
first (`use_version()` aborts under `Rscript` while tracked files have
uncommitted changes), then run it with the component spelled out (it
prompts when called with no argument, which fails under `Rscript`):

``` r

usethis::use_version("minor")  # or "patch"
```

That sets `Version:` in `DESCRIPTION` and puts the matching heading on
top of `NEWS.md`. Write the PR’s entries under that heading.

If the top version is not tagged yet, its release is still open: add the
entries under its heading and leave the version alone. If the PR needs a
bigger bump than that version carries, run `use_version()`, then move
the open heading’s entries under the new heading and delete the old one.

Pick the component from what the PR does. The package is pre-1.0, so
`"minor"` covers a breaking change or a new exported function, and
`"patch"` covers a bug fix or a docs change users notice. A PR users do
not notice (refactor, tests, CI) touches neither file. Never edit
`Version:` by hand — `use_version()` keeps the `DESCRIPTION` and
`NEWS.md` sides in step.

Releases go through a release PR for the top version (the `release-pr`
skill). After it merges, `main` gets exactly one tag, `vX.Y.Z`.
