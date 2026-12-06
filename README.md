# PRAETOR-EMC

### Scientific software and computational reproducibility materials

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24905894.svg)](https://doi.org/10.5281/zenodo.24905894)
[![Software version](https://img.shields.io/badge/Decision%20Studio-v1.4.2-24577A)](https://github.com/skiratsoudis/PRAETOR-EMC/releases/tag/v1.4.2)
![Publication plots](https://img.shields.io/badge/Publication%20plots-v1.0.6-24577A)
![Language](https://img.shields.io/badge/Language-R-276DC3)
[![License](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

**Associated research manuscript:** *Robust Multicriteria Deployment Planning with Mixed Organic and Contracted Logistics Capacity*

**Repository:** [github.com/skiratsoudis/PRAETOR-EMC](https://github.com/skiratsoudis/PRAETOR-EMC)  
**Zenodo archival identifier:** [10.5281/zenodo.24905894](https://doi.org/10.5281/zenodo.24905894)

---

## 1. Research overview

PRAETOR-EMC is a computational research framework for investigating multicriteria logistics planning under bounded deterministic uncertainty. The accompanying research examines the interaction between transportation decisions, resource availability, external procurement, readiness and provider concentration through a unified mathematical programming architecture.

This repository provides the scientific software, original synthetic input data, archived numerical outputs and standalone figure-generation materials associated with the manuscript. Its purpose is to support methodological examination, transparent reporting and computational reproducibility.

The case study is entirely synthetic and notional. The materials do not document an actual operation and do not constitute an official operational planning product.

## 2. Methodological context

The research combines mixed-integer linear programming (MILP), payoff-based multicriteria analysis, Shannon entropy and doctrine-defined preferences. The associated manuscript distinguishes criterion discrimination from decision-authority preference and investigates their integration within an augmented Tchebycheff achievement formulation.

The numerical investigation addresses five performance dimensions:

| Criterion | Interpretation |
| :--- | :--- |
| Economic cost | Monetary expenditure associated with the modeled logistics activities. |
| Force readiness | Composite temporal performance criterion. |
| Operational exposure | Model-defined exposure index. |
| Contractor dependence | Model-defined measure of provider concentration. |
| Strategic-lift burden | Aggregate transportation-resource commitment over time. |

These criteria are heterogeneous and are not directly aggregated in their original units. The mathematical formulation, assumptions, scaling conventions and limitations are documented in the manuscript and its first supplementary resource. The numerical study is not presented as an empirical validation of operational effectiveness.

## 3. Repository structure

All computational and research-data files are maintained in the root directory for straightforward access and archival preservation.

| File | Purpose |
| :--- | :--- |
| [`PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R`](PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R) | Original R implementation of Decision Studio v1.4.2. |
| [`PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx`](PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx) | Original synthetic case-study input workbook. |
| [`PRAETOR_EMC_v1.4.2_Results_20261206_091433.xlsx`](PRAETOR_EMC_v1.4.2_Results_20261206_091433.xlsx) | Primary archived numerical output and reference for the manuscript's reported results and timings. |
| [`PRAETOR_EMC_v1.4.2_Results_20261206_202724.xlsx`](PRAETOR_EMC_v1.4.2_Results_20261206_202724.xlsx) | Subsequent computational execution, archived separately. |
| [`PRAETOR_EMC_Embedded_Standalone_Plots_v1.0.6.R`](PRAETOR_EMC_Embedded_Standalone_Plots_v1.0.6.R) | Self-contained publication-figure script with embedded numerical data and publication-image copies. |
| [`README.md`](README.md) | Scientific documentation and repository guide. |
| [`CITATION.cff`](CITATION.cff) | Machine-readable software citation metadata. |
| [`SHA256SUMS.txt`](SHA256SUMS.txt) | SHA-256 integrity fingerprints for the five computational and data files. |
| [`LICENSE`](LICENSE) | Repository licensing terms. |
| [`.gitignore`](.gitignore) | Git exclusion rules. |

## 4. Numerical evidence and provenance

### 4.1 Archived input

The supplied Excel input is the original synthetic workbook associated with the archived computational executions. Its MD5 fingerprint is:

```text
b14f458bd0c5e52f8a960be123e97cb7
```

Both archived output workbooks record this input identity in their `Provenance` worksheets.

### 4.2 Primary and subsequent outputs

| Record | Export date | Export time (EET) | Role |
| :--- | :--- | :--- | :--- |
| Primary execution | 6 December 2026 | 09:14:33 | Reference numerical record for the manuscript, supplementary results and reported computational timings. |
| Subsequent execution | 6 December 2026 | 20:27:24 | Additional archived execution retained for comparative examination. |

The two records are retained independently and in their original form. Computational timings are execution-specific and should not be combined across records. The primary workbook is the reference source when interpreting the numerical tables accompanying the manuscript.

The output workbooks include numerical results, multicriteria calibration information, computational diagnostics and predefined sensitivity experiments. The sensitivity experiments reported in the study employ the application’s FULL recalibration mode. Numerical acceptance statuses and verification diagnostics are those recorded by the computational implementation; they are not independent exact-arithmetic certificates.

## 5. Software environment

The computational implementation is written in R and uses the HiGHS solver. The source declares the following R package dependencies:

| Component | Packages |
| :--- | :--- |
| Application interface | `shiny`, `shinythemes`, `DT` |
| Spreadsheet input/output | `readxl`, `openxlsx`, `openxlsx2`, `writexl` |
| Data processing and visualization | `dplyr`, `tidyr`, `ggplot2`, `scales` |
| Sparse matrices and optimization | `Matrix`, `highs` |
| Standalone publication graphics | `ggplot2`, `patchwork`, `scales` |
| Embedded publication-image copies | `base64enc`, `png` (for the relevant image-copy functions) |

R versions, package versions, solver builds, operating systems and graphics devices can affect execution times, numerical behavior and rendering. An exact historical environment lockfile is not included. When documenting a subsequent execution, record the R session and package environment (for example, using `sessionInfo()`).

## 6. Publication figures

The standalone figure script contains the embedded graphical data associated with the manuscript and its numerical supplement. It does not depend on an external Excel workbook for plotting.

| Manuscript | Online Resource 2 |
| :--- | :--- |
| Figure 1 — Selected network | Figure B1 — Economic-cost decomposition |
| Figure 2 — Schedule | Figure B2 — Contractor sourcing entropy |
| Figure 3 — Cargo and capacity profile | Figure B3 — Normalized criterion regret |
| Figure 4 — Payoff and weight synthesis | Figure B4 — Scenario weight distributions |
| Figure 5 — Full-recalibration sensitivity | Figure B5 — Cost–readiness trade space |

The script distinguishes device-adaptive graphics from embedded publication-image copies. Adaptive plots may differ in typography, aspect ratio and layout across graphics devices; the embedded copies preserve the supplied publication-image content. The figure script is versioned independently of the computational application.

## 7. Relationship to the journal materials

The repository is the computational companion to the research manuscript. Two supplementary resources are maintained separately as part of the journal submission:

| Document | Contents |
| :--- | :--- |
| Manuscript | Condensed formulation, computational study, principal results and scientific discussion. |
| Online Resource 1 | Complete mathematical formulation and nomenclature, including Tables A1–A3. |
| Online Resource 2 | Supplementary numerical results and computational diagnostics, including Tables B1–B26 and Figures B1–B5. |

The manuscript and supplementary documents are not duplicated in this repository. The original workbooks remain the primary machine-readable numerical records.

## 8. File integrity and version control

The [`SHA256SUMS.txt`](SHA256SUMS.txt) manifest records the SHA-256 fingerprints of the computational application, original input, two numerical outputs and standalone figure script. These fingerprints identify the archived file contents independently of their display names.

On systems with GNU Coreutils, file integrity can be checked from the repository root using:

```bash
sha256sum -c SHA256SUMS.txt
```

On Windows PowerShell, an individual fingerprint can be obtained using:

```powershell
Get-FileHash -Algorithm SHA256 -LiteralPath 'PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx'
```

Compare the result with the corresponding entry in the manifest. A matching fingerprint establishes byte-level identity with the file represented by the manifest; it does not independently establish mathematical or scientific correctness.

## 9. Archival preservation and citation

The repository is connected to Zenodo for archival preservation of software releases. The following DOI is associated with the repository:

**[https://doi.org/10.5281/zenodo.24905894](https://doi.org/10.5281/zenodo.24905894)**

For research that depends on a particular software or data snapshot, cite the DOI of the specific archived release as displayed on the Zenodo record. Use the record's citation metadata to identify the appropriate creators, version, publication year and archival identifier. The repository-level DOI and a version-specific DOI need not be identical.

Software citation metadata is also provided in [`CITATION.cff`](CITATION.cff) and is accessible through GitHub's **Cite this repository** functionality. The associated research article should be cited separately when its bibliographic record becomes available. The Zenodo software DOI is not the DOI of the journal article.

## 10. Scientific scope and limitations

- The data and numerical experiments are synthetic and notional.
- The archived numerical evidence pertains to the investigated deterministic planning instances and the declared computational settings.
- Recorded solver statuses and feasibility diagnostics are interpreted within the corresponding numerical tolerances.
- The experiments do not establish universal implementation correctness, exact-arithmetic optimality, empirical effectiveness or general scalability.
- Identical runtimes, graphical rendering or decision vectors across different computational environments are not guaranteed.

## 11. Research contact and licensing

**Dr Sideris Kiratsoudis**  
Department of Physics, Faculty of Sciences  
Democritus University of Thrace (DUTH), Greece  
ORCID: [0009-0006-0584-2751](https://orcid.org/0009-0006-0584-2751)  
Research correspondence: [skyratso@physics.duth.gr](mailto:skyratso@physics.duth.gr)

The repository is distributed under the terms specified in [`LICENSE`](LICENSE). Third-party software packages retain their respective licenses. The views and conclusions associated with the research are those of the authors and do not constitute an official institutional or governmental position.

---

**Keywords:** multicriteria decision analysis · mixed-integer linear programming · Shannon entropy · multiobjective optimization · synthetic case study · computational reproducibility · R · HiGHS
