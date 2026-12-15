# TaDa-seq Reagent Toolbox

Companion reagent catalogue for *"Targeted DamID-seq for versatile cell-type specific chromatin-profiling"*.

**Browse the interactive resource:** [https://jvdalab.github.io/TaDaSeq-Reagents/](https://jvdalab.github.io/TaDaSeq-Reagents/)

- [**Plasmids (Supplementary Table 1)**](https://jvdalab.github.io/TaDaSeq-Reagents/plasmids.html) — Search and filter constructs by application, species, delivery method, expression control, or laboratory, with direct sequence-map downloads.
- [**Transgenic lines (Supplementary Table 2)**](https://jvdalab.github.io/TaDaSeq-Reagents/transgenics.html) — Search and filter transgenic *D. melanogaster*, *M. musculus*, and *C. elegans* lines, with cross-links to Table S1 and donor-map downloads.

This repository is meant as a community resource, for everyone to contribute to. If you developed and plan to deposit broadly useful tools related to Targeted DamID-seq, please do reach out by email or leave a comment, and we can add them here. 

## Overview

Targeted DNA adenine methylation identification sequencing (TaDa-seq) enables cell-type-specific, genome-wide profiling of chromatin features in unfixed living cells from low cell numbers, without cell sorting or antibodies. Targeted DamID (TaDa) was developed by Tony Southall in Andrea Brand's lab at the Gurdon Institute, Cambridge, to profile protein–DNA interactions in specific cell types of Drosophila without isolating the cells (Southall et al., 2013). It builds on DamID (van Steensel and Henikoff, 2000) by expressing the Dam fusion as a second open reading frame, translated only rarely through ribosome reinitiation. This keeps Dam levels low enough under GAL4 control to avoid toxicity and saturating methylation. This repository hosts the interactive supplementary tables alongside the source spreadsheets and annotated construct sequence maps (`.dna`, `.gb`, and `.xdna`).

_- Southall, T.D., Gold, K.S., Egger, B., Davidson, C.M., Caygill, E.E., Marshall, O.J. and Brand, A.H. (2013). Cell-type-specific profiling of gene expression and chromatin binding without cell isolation: assaying RNA PolII occupancy in neural stem cells. Developmental Cell 26, 101–112.  https://pubmed.ncbi.nlm.nih.gov/23792147/_
  
_- van Steensel, B. and Henikoff, S. (2000). Identification of in vivo DNA targets of chromatin proteins using tethered Dam methyltransferase. Nature Biotechnology 18, 424–428. https://pubmed.ncbi.nlm.nih.gov/10748524/_



<p align="center">
  <img width="800" alt="Figure 1_v5_lower_res" src="https://github.com/user-attachments/assets/dfb61826-376c-4624-b38d-7d3ca5cf2eef" />
</p>

## Files

- [`supplementary-data/`](supplementary-data/): Source spreadsheets (`plasmids.xlsx`, `transgenics.xlsx`)
- [`sequence_maps/`](sequence_maps/): Individual annotated plasmid sequence maps (`.dna`, `.gb`, `.xdna`)
- [`site/`](site/): Quarto website sources built and deployed automatically to GitHub Pages via GitHub Actions

## Citation and contact

**Accompanying manuscript**:

> Johnson, J.C.\*, Storer, F.E.T.\*, Dubal, D.\*, Dhawanjewar, A.\*, Ray, A.\*, Newland, J.W.\*, Bailey, D.M.D., Petridi, S., Hynes-Allen, A., Coenen, S.N., Sun, D., Wit, N., Wee, C., Matus, D.Q., Sato, Y., Rawlins, E.L., Staels, W., Barkoulas, M., Kitazawa, T., Spéder, P., Kaji, K., Landgraf, M., Marshall, O.J.§, Southall, T.D.§, and van den Ameele, J.§ *Targeted DamID-seq for versatile cell-type specific chromatin-profiling*.

*Contributed equally (`*`); Corresponding authors (`§`):* [Jelle van den Ameele](mailto:jv361@cam.ac.uk), [Tony D. Southall](mailto:t.southall@imperial.ac.uk), [Owen J. Marshall](mailto:owen.marshall@utas.edu.au).

To report a discrepancy, update a repository accession, or contribute additional TaDa-seq reagents, please [open an issue](https://github.com/JvdAlab/TaDaSeq-Reagents/issues).
