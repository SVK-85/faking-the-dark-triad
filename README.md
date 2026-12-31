# Faking Good and Faking Bad in Dark Triad Traits

*A Psychometric Network Analysis*

[**Download LauncheR.R**][download] · [View source](LauncheR.R) ·
[OSF registration][registration]

This secondary analysis examines whether associations among the 12 Dirty
Dozen items differ when respondents are instructed to answer honestly,
fake good, or fake bad. We compare these three conditions
in self-reports and informant reports using data from 834 participants in
[Walker and MacCann (2024)][article].

## Run the analysis

You need **R 4.6.2 or later**, an internet connection, and a writable folder.
On a new R installation, see **First-time setup and R packages** below.

1. Save [LauncheR.R][download] using **Save Link As**. This is the only file
   you need to download manually.
2. Open the file in a fresh R session in Positron and click **Source**.
3. Choose a destination folder. When the run finishes, you can open the
   results folder directly from the console prompt.

**LauncheR.R Version 2.0** retrieves all 13 scripts from one GitHub commit
and downloads the original CSV from OSF. It checks the file size and SHA-256
checksum before importing the data. R runs the analyses and saves the results
on your computer.

<details>
<summary>First-time setup and R packages</summary>

Use an R installation with HTTPS (libcurl) and PNG support. The full run
requires **psychonetrics 0.17.8** and **ggplot2 3.4.0 or later**.

On first use, LauncheR.R checks the required R packages and their versions.
If any are missing, choose **Install in a separate personal R library**
when prompted to install them from CRAN. Building from source may require
a compiler and `make`.

If the OSF download fails, select an unmodified local copy of
`2022_DT_Faking_Data.csv` when prompted. The launcher checks the same
file size and checksum for both sources.

</details>

## Find and interpret the results

Each new run creates a numbered project such as `Dark_Triad_001/` in the
folder you selected. Open `Results_Dark_Triad/` inside that project.

| What to inspect | Where to look |
| --- | --- |
| Network plots (Figures 1–4) | `Step08_Network_Visualization/` |
| Expected influence (Figures 5–7) | `Step09_Expected_Influence_M3/` |
| Bootstrap stability (Figures 8–10) | `Step10_Bootstrap_Stability/` |
| Joint and local contrasts | `Step11_Wald_Tests/` |
| Validation report | `Step12_Final_Validation/08_Final_Validation_Report.md` |
| Run status and session details | `Launcher/run_*/` |

**13/13 steps complete** means every script finished. If the run status is
`COMPLETED_INCOMPLETE`, open the validation report and check
`02_Validation_Checks.csv` in the same folder. A required check marked
`NOT_TESTED` leaves validation incomplete even when no check failed.

<details>
<summary>Reference run in Positron on macOS</summary>

With R 4.6.2 and psychonetrics 0.17.8, the full run took 20 min 20 s
and produced 140 verified files, including nine validation reports.
Of 2,000 bootstrap attempts, 1,986 yielded valid fits and 14 failed.

Internal consistency passed. Step 12 recorded 130 passes, one warning,
no failures, and 32 untested checks. Of those, 20 were required, so the
overall status was `COMPLETED_INCOMPLETE`.

</details>

<details>
<summary>Computational workflow · Steps 00–12</summary>

| Script | Analysis or task |
| --- | --- |
| [00](00_Step.R) | Record the R environment and package versions |
| [01](01_Step.R) | Verify the source data and six group sizes |
| [02](02_Step.R) | Build the variable registry and codebook |
| [03](03_Step.R) | Summarize item responses and estimate reliability |
| [04](04_Step.R) | Compute correlation and covariance matrices |
| [05](05_Step.R) | Fit four multigroup Gaussian graphical models |
| [06](06_Step.R) | Compare models using robust tests and Holm correction |
| [07](07_Step.R) | Compute one-step expected influence across models |
| [08](08_Step.R) | Plot the 12 networks across the four models |
| [09](09_Step.R) | Estimate expected influence and robust covariance in M3 |
| [10](10_Step.R) | Assess stability with 2,000 case-dropping bootstrap trials |
| [11](11_Step.R) | Test edge and expected influence contrasts in M3 |
| [12](12_Step.R) | Check outputs and document validation results |

The models differ in which groups share edge weights. **M1** fits one
network across all groups, **M2** fits one per reporting perspective,
**M3** fits one per instruction, and **M6** fits one per combination.

</details>

<details>
<summary>Run from a terminal or resume a project</summary>

Run these commands from the directory containing `LauncheR.R` after
installing the required packages. The first checks the environment and
GitHub sources. The second starts a new project in the current directory.

```sh
Rscript --vanilla LauncheR.R --check
Rscript --vanilla LauncheR.R --output=.
```

To resume, point `--output` to the existing numbered project. The launcher
rechecks the original GitHub commit, reruns the scripts from Step 00, and
reuses compatible Step 10 checkpoints. Internet access is still required.

```sh
Rscript --vanilla LauncheR.R --resume --output=./Dark_Triad_001
```

The project root contains `LauncheR_Source_Manifest.csv`. Keep this file
to identify the exact GitHub revision and the checksum of each script.

- `--ref=SHA` selects a full 40-character commit ID instead of the current
  `main` revision for a new run.
- `--dataset=PATH` supplies the original CSV locally.
- `--strict` returns a nonzero exit code after saving the reports if
  Step 12 cannot establish complete validation.
- `--demo` previews the console without downloading data or running analyses.

</details>

## Study records

- [OSF registration][registration] · `10.17605/OSF.IO/F5TDK`
- Walker, S. A., & MacCann, C. (2024). [Faking good and bad on self-reports
  versus informant-reports of Dark Triad personality][article].
  *International Journal of Selection and Assessment, 32*, 329–342.
  The article's **Data Availability Statement** links to OSF project
  `eb49g` (CSV file ID `8t4zh`).
- [Thesis and supervision credits](00_Step.R) · University of Florence

[download]:
  https://raw.githubusercontent.com/SVK-85/faking-the-dark-triad/main/LauncheR.R
[registration]: https://doi.org/10.17605/OSF.IO/F5TDK
[article]: https://doi.org/10.1111/ijsa.12465
