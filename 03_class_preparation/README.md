# Class Preparation

This module prepares packages for a course offering from an already finalized
baseline. It does not rerun the population or refit the incumbent.

## Configure and run a test class

Edit `03_class_preparation/config.R`. The supplied settings create a **test**
class named `workflow_test`, with two groups. For a real class, change
`class_type` to `"live"`, assign a meaningful `class_id` (e.g. `"2027_spring"`),
and set the roster and seeds. For example, fifteen groups:

```r
group_seeds = setNames(42001:42015, sprintf("group_%02d", 1:15))
```

Use a different seed vector for a later offering if you want different draws.
The common Years 1–3 baseline and Year 5 market remain unchanged. Each group
gets a separately sampled 70% of eligible Year 4 accounts (rounded to a whole
account); all vehicles, drivers and claims for its selected policies are kept.
Claim development on earlier policies is retained even if those accounts were
not selected for Year 4.

For a new test or live class, set `mode = "new"`, `version = ""`,
`reuse_from_version = ""`, and `groups_to_build = "all"`.
Confirm the explicit population and baseline versions. From the project root:

```powershell
Rscript.exe .\03_class_preparation\R\00_initialize.R
if ($LASTEXITCODE -eq 0) {
    Rscript.exe .\03_class_preparation\R\01_build_student_packages.R
}
if ($LASTEXITCODE -eq 0) {
    Rscript.exe .\03_class_preparation\R\02_validate_class.R
}
```

The last script verifies all configured groups and marks this release FINALIZED.
If you want to inspect or regenerate drafts, run only the first two commands
for now. A test release is marked test in the frozen run settings and class summary; it is not a live class.

## Generate all groups or a single group

| Goal | Settings and commands |
|---|---|
| Build all groups in a new version | `groups_to_build = "all"`; run initialize and build. |
| Build/rebuild just group 02 in an active draft | Set `groups_to_build = "group_02"`; run **only** 01_build_student_packages.R. Other groups are untouched. |
| Build several named groups | Use `groups_to_build = c("group_01", "group_03")`; run only 01. |
| Rebuild all groups in the same draft | Set `groups_to_build = "all"`; run only 01. Each managed group folder is replaced after its new version is built. |
| Continue work tomorrow | The original active version remains active; run 01 directly. To switch back to a different unfinished version, use mode resume and its version, then initialize. |
| Wipe an unfinished run entirely | Set mode restart and the existing version; initialize, then build. |
| Finalize a draft | Run 02 after every configured group has been built. |
| Rebuild a finalized class/group | Create a new version (see below). Finalized versions are never overwritten. |

Changing the operational group selection is allowed at any time in an active
draft. Class identity, source versions, sampling rate and seeds are frozen
at initialization. Each generation records the group and seed in
`run_manifest.csv`. Rerunning a group's build with the same settings
reproduces exactly its sampling membership and data values. Do not keep
student submissions or other manual work in a draft package folder.

## Release a revised version of an existing class

For example, regenerate group 02 after a finalized class has been created:

1. Keep the same class ID, class type, upstream versions and sample rate.
2. Set `mode = "new"`, `version = ""`, and `reuse_from_version` to the
   previously finalized class's version (e.g. `"20261229_v1"`).
3. Set `groups_to_build = "group_02"`. Keep other groups' seeds unchanged.
   Optionally change group 02's seed if a new sample is desired.
4. Run initialize, build, and validate.

The builder copies other unchanged groups from the prior release; only the
requested group is rebuilt. If another group's seed changed or it is new,
build it explicitly before finalization. The prior release remains intact.
A different course offering should start a new class ID without reuse.

## Outputs

    output/YYYYMMDD_vN/
        run_config.R
        run_manifest.csv
        validation.csv
        class_summary.csv
        FINALIZED
        groups/
            group_01/
                data/
                    history.sqlite
                    evaluation.sqlite
                old_work/
                    indications/
                        R/
                        sql/
                        workbooks/
                    model/
                        R/
                        sql/
                        incumbent/

The group directory is the only directory to distribute. Students copy
`old_work/` to `new_work/` themselves. Do not distribute the enclosing run
folder, the source baseline, private truth or the full history pool.
No student README, instructor-only CSVs or generated modeling RDS data are copied.

Validation checks the original baseline can be reconstructed exactly from the
updated history pool; every group has its expected sampled account IDs and
every historical table matches the selected source rows; all group copies of
the frozen model, scripts, workbooks and evaluation database match their
finalized source files. The feature-only Year 5 schema must not contain claims
or actual coverage shortening. Review validation.csv for a failed check and
class_summary.csv for the realized sizes and aggregate historical loss.
Keep finalized output versions in a private backup, not in the public Git repo.
