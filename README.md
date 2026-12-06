# PRAETOR-EMC

**Computational research and reproducibility materials**  
Decision Studio **v1.4.2** · Standalone publication plots **v1.0.6**

## Overview

This repository accompanies the research manuscript *Robust Multicriteria Deployment Planning with Mixed Organic and Contracted Logistics Capacity*. It contains the R implementation, synthetic research input, archived numerical outputs, and standalone publication-figure script associated with the study.

The case study is synthetic and notional. The repository is intended for scientific examination and computational reproducibility; it does not document an actual operation or constitute an official operational planning product.

## Repository contents

| File | Description |
| --- | --- |
| [`PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R`](PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R) | R implementation of Decision Studio v1.4.2. |
| [`PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx`](PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx) | Original synthetic case-study input workbook. |
| [`PRAETOR_EMC_v1.4.2_Results_20261206_091433.xlsx`](PRAETOR_EMC_v1.4.2_Results_20261206_091433.xlsx) | Primary archived numerical output, corresponding to the manuscript and supplementary results. |
| [`PRAETOR_EMC_v1.4.2_Results_20261206_202724.xlsx`](PRAETOR_EMC_v1.4.2_Results_20261206_202724.xlsx) | Subsequent execution, retained separately for comparison. |
| [`PRAETOR_EMC_Embedded_Standalone_Plots_v1.0.6.R`](PRAETOR_EMC_Embedded_Standalone_Plots_v1.0.6.R) | Self-contained R publication-figure script, with embedded plotting data and publication-image copies. |
| [`CITATION.cff`](CITATION.cff) | Software citation metadata. |
| [`SHA256SUMS.txt`](SHA256SUMS.txt) | SHA-256 fingerprints of the five computational and data files. |

## Numerical provenance

Both archived workbooks record application version 1.4.2 and the following input-workbook MD5 fingerprint:

```text
b14f458bd0c5e52f8a960be123e97cb7
```

The primary output was exported on 6 December 2026 at 09:14:33 EET; the subsequent output was exported at 20:27:24 EET on the same date. The workbooks are preserved in their original form. The primary output is the reference for the published numerical tables and computational timings. The `Provenance` worksheets retain the input identity and execution metadata.

The manuscript is accompanied by two separate journal supplements:

- **Online Resource 1:** Complete mathematical formulation and nomenclature (Tables A1–A3).
- **Online Resource 2:** Supplementary numerical results and computational diagnostics (Tables B1–B26 and Figures B1–B5).

These supplements form part of the journal submission rather than this repository.

## Software requirements

The implementation is written in R. Its declared package dependencies are `shiny`, `shinythemes`, `DT`, `readxl`, `openxlsx`, `openxlsx2`, `writexl`, `ggplot2`, `dplyr`, `tidyr`, `scales`, `Matrix`, and `highs`. The standalone plotting script additionally requires `patchwork`; its publication-copy functions use `base64enc` and `png`.

R and package versions may affect numerical tolerances, solver behavior, runtime and rendering. Record the software environment using `sessionInfo()` when documenting a subsequent execution. The archived workbooks provide the reference numerical evidence, rather than a guarantee of identical solver timings across systems.

## Publication figures

The standalone script contains five manuscript figures (Figures 1–5) and five supplementary figures (Figures B1–B5). Its embedded data do not require a separate workbook for plotting. The script supports both device-adaptive plots and embedded publication-image copies. Exact image-copy functions and dynamic plotting are distinct; visual rendering of dynamic plots can vary across graphics devices.

## Citation

Please cite the software using the citation metadata in `CITATION.cff` and cite the associated article when its bibliographic record becomes available. The article title is provided above for identification; no publication status or DOI is asserted here.

## Scope and limitations

The materials document a synthetic computational study. Solver termination and numerical verification diagnostics should be interpreted within the stated numerical tolerances. The archived experiments do not establish universal implementation correctness, exact-arithmetic optimality, empirical effectiveness or general scalability.

## License

See the repository's `LICENSE` file for the applicable licensing terms. Third-party R packages remain subject to their own licenses.
