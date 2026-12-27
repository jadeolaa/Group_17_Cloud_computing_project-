# Cloud Group 17：Reproducing published research 'Leveraging transcription factors to speed cellobiose fermentation by Saccharomyces cerevisiae'
Coursework for Applied Bioinformatics and Cloud Computing 7BBG1002
# Project Overview

# Repository Structure

# Software & Environment Versions

Quality Control: FastQC 0.12.1, MultiQC 1.28

# Workflow Summary
## 1. Download the original RNA-seq data

## 2. Quality Control (QC.Rmd)
Assesses the quality of six raw single-end RNA-seq FASTQ files (SRR1166442–SRR1166447) using **FastQC (v0.12.1)** on KCL CREATE HPC. Checks per-base sequence quality, GC content, sequence length distribution, sequence duplication levels, overrepresented sequences and adapter content.

Generates individual HTML reports and ZIP archives for each sample. Combines the FastQC results using **MultiQC (v1.28)** into a single interactive report (`multiqc_report.html`) to compare sequencing quality across all six samples. The original FASTQ files were retained for downstream alignment without adapter trimming or quality filtering.

## 3. Trimming ?

## 4. Alignment
