# Performance Engine Releases

This document describes the release process for the GenevaERS Performance Engine (PE) component.

The Performance Engine is the z/OS assembler program that executes GenevaERS views. For the
cross-component release picture — including which PE version pairs with which Workbench and RCA
release — see the [Community Release.md](https://github.com/genevaers/Community/blob/master/Release.md).

## Versioning

- **Format:** `PM_<V>.<MAJ>.<MIN>.B<####>` — e.g. `PM_5.01.009.B0207`
- **V / MAJ / MIN** are set in [`DevOps/SH/RunBuild.sh`](https://github.com/genevaers/DevOps/blob/main/SH/RunBuild.sh)
  via three environment variables: `BUILD_VERSION`, `BUILD_MAJOR`, `BUILD_MINOR`
- **B####** is the build number, auto-incremented on each z/OS build run by
  [`DevOps/SH/IncrementBuildNum.sh`](https://github.com/genevaers/DevOps/blob/main/SH/IncrementBuildNum.sh)
- Tags follow the same `PM_<V>.<MAJ>.<MIN>.B<####>` format

The PE release cadence is **independent** of Workbench and RCA. A new PE build is not required
for every GenevaERS RC. When a PE build is included in a GenevaERS release, its version is
recorded in the [Community version table](https://github.com/genevaers/Community/blob/master/Release.md#version-table).

## Relationship to DevOps

All PE build mechanics live in the
[DevOps repository](https://github.com/genevaers/DevOps/blob/main/README.md).
The DevOps README is the operational reference for setting up and running the PE build on z/OS.
This document focuses on the *release* aspects: what constitutes a release and how it is tagged.

## Release checklist

### 1. Build

Follow the [DevOps build instructions](https://github.com/genevaers/DevOps/blob/main/README.md)
to produce a PE build. The build number increments automatically.

Verify the target HLQ matches the expected version:

```
PM5.01.009.B0208.GVBLOAD
```

### 2. Decide if the build is a release

Not every build is tagged as a release. A build is tagged when it is:

- Functionally complete for the GenevaERS RC it is paired with, **or**
- A standalone fix that is being distributed to users

### 3. Tag the release

```bash
# on z/OS USS, after a successful build:
git tag -a PM_5.01.009.B0208 -m "PM_5.01.009.B0208"
git push origin PM_5.01.009.B0208
```

The DevOps scripts can generate the tagging JCL automatically — see
`DevOps/SH/CreateBuildNum.sh` for how `GERS_TARGET_HLQ` is set.

### 4. Update the Community version table

Update the version table in
[Community/Release.md](https://github.com/genevaers/Community/blob/master/Release.md)
to record which GenevaERS release this PE version is part of.

## Version number changes

To change the V/MAJ/MIN portion of the PE version (a planned version increment, not just a
new build), update `BUILD_VERSION`, `BUILD_MAJOR`, and `BUILD_MINOR` in
[`DevOps/SH/RunBuild.sh`](https://github.com/genevaers/DevOps/blob/main/SH/RunBuild.sh)
and commit that change to DevOps.
