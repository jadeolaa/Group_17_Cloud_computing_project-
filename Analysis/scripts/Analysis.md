Analysis
================
2026-12-26

``` r
# Load packages 
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.5     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.3.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(ggplot2)
library(dplyr)
library(svglite)

# Load data 
counts_raw <- read.delim("counts.txt", comment.char = "#")
fc_summary <- read.delim("counts.txt.summary")

# Inspect data
str(counts_raw)
```

    ## 'data.frame':    6477 obs. of  12 variables:
    ##  $ Geneid                : chr  "YAL068C" "YAL067W-A" "YAL067C" "YAL065C" ...
    ##  $ Chr                   : chr  "NC_001133.9" "NC_001133.9" "NC_001133.9" "NC_001133.9" ...
    ##  $ Start                 : chr  "1807" "2480" "7235" "11565" ...
    ##  $ End                   : chr  "2169" "2707" "9016" "11951" ...
    ##  $ Strand                : chr  "-" "+" "-" "-" ...
    ##  $ Length                : int  363 228 1782 387 381 381 285 291 3969 1374 ...
    ##  $ results.SRR1166442.bam: int  141 4 3484 60 58 149 11 70 433 7038 ...
    ##  $ results.SRR1166443.bam: int  196 3 3742 69 90 173 10 88 481 7593 ...
    ##  $ results.SRR1166444.bam: int  154 6 2237 42 61 107 7 85 340 5905 ...
    ##  $ results.SRR1166445.bam: int  207 5 1154 47 64 161 11 116 589 19197 ...
    ##  $ results.SRR1166446.bam: int  124 9 1118 52 50 113 14 120 508 16087 ...
    ##  $ results.SRR1166447.bam: int  134 6 885 38 49 130 5 81 512 14380 ...

``` r
length(counts_raw)
```

    ## [1] 12

``` r
dim(counts_raw)
```

    ## [1] 6477   12

``` r
summary(counts_raw)
```

    ##        Geneid            Chr             Start             End      
    ##  Length   :6477   Length   :6477   Length   :6477   Length   :6477  
    ##  N.unique :6477   N.unique :  46   N.unique :6437   N.unique :6440  
    ##  N.blank  :   0   N.blank  :   0   N.blank  :   0   N.blank  :   0  
    ##  Min.nchar:   5   Min.nchar:  11   Min.nchar:   2   Min.nchar:   3  
    ##  Max.nchar:   9   Max.nchar:  95   Max.nchar:  47   Max.nchar:  47  
    ##                                                                     
    ##        Strand         Length      results.SRR1166442.bam results.SRR1166443.bam
    ##  Length   :6477   Min.   :   51   Min.   :     0         Min.   :     0        
    ##  N.unique :  10   1st Qu.:  591   1st Qu.:   995         1st Qu.:  1122        
    ##  N.blank  :   0   Median : 1125   Median :  2107         Median :  2360        
    ##  Min.nchar:   1   Mean   : 1381   Mean   :  4926         Mean   :  5550        
    ##  Max.nchar:  15   3rd Qu.: 1815   3rd Qu.:  3803         3rd Qu.:  4335        
    ##                   Max.   :14733   Max.   :496997         Max.   :560348        
    ##  results.SRR1166444.bam results.SRR1166445.bam results.SRR1166446.bam
    ##  Min.   :     0         Min.   :     0         Min.   :     0        
    ##  1st Qu.:   872         1st Qu.:  1091         1st Qu.:   947        
    ##  Median :  1850         Median :  2351         Median :  2020        
    ##  Mean   :  4342         Mean   :  5334         Mean   :  4551        
    ##  3rd Qu.:  3365         3rd Qu.:  4486         3rd Qu.:  3788        
    ##  Max.   :491808         Max.   :473612         Max.   :390524        
    ##  results.SRR1166447.bam
    ##  Min.   :     0        
    ##  1st Qu.:   849        
    ##  Median :  1835        
    ##  Mean   :  4177        
    ##  3rd Qu.:  3502        
    ##  Max.   :355273

``` r
head(counts_raw, 10)
```

    ##       Geneid         Chr Start   End Strand Length results.SRR1166442.bam
    ## 1    YAL068C NC_001133.9  1807  2169      -    363                    141
    ## 2  YAL067W-A NC_001133.9  2480  2707      +    228                      4
    ## 3    YAL067C NC_001133.9  7235  9016      -   1782                   3484
    ## 4    YAL065C NC_001133.9 11565 11951      -    387                     60
    ## 5  YAL064W-B NC_001133.9 12046 12426      +    381                     58
    ## 6  YAL064C-A NC_001133.9 13363 13743      -    381                    149
    ## 7    YAL064W NC_001133.9 21566 21850      +    285                     11
    ## 8  YAL063C-A NC_001133.9 22395 22685      -    291                     70
    ## 9    YAL063C NC_001133.9 24000 27968      -   3969                    433
    ## 10   YAL062W NC_001133.9 31567 32940      +   1374                   7038
    ##    results.SRR1166443.bam results.SRR1166444.bam results.SRR1166445.bam
    ## 1                     196                    154                    207
    ## 2                       3                      6                      5
    ## 3                    3742                   2237                   1154
    ## 4                      69                     42                     47
    ## 5                      90                     61                     64
    ## 6                     173                    107                    161
    ## 7                      10                      7                     11
    ## 8                      88                     85                    116
    ## 9                     481                    340                    589
    ## 10                   7593                   5905                  19197
    ##    results.SRR1166446.bam results.SRR1166447.bam
    ## 1                     124                    134
    ## 2                       9                      6
    ## 3                    1118                    885
    ## 4                      52                     38
    ## 5                      50                     49
    ## 6                     113                    130
    ## 7                      14                      5
    ## 8                     120                     81
    ## 9                     508                    512
    ## 10                  16087                  14380

``` r
str(fc_summary)
```

    ## 'data.frame':    14 obs. of  7 variables:
    ##  $ Status                : chr  "Assigned" "Unassigned_Unmapped" "Unassigned_Read_Type" "Unassigned_Singleton" ...
    ##  $ results.SRR1166442.bam: int  31906934 2920552 0 0 0 0 0 0 8281123 0 ...
    ##  $ results.SRR1166443.bam: int  35947499 2506032 0 0 0 0 0 0 9321988 0 ...
    ##  $ results.SRR1166444.bam: int  28121545 1573862 0 0 0 0 0 0 7425677 0 ...
    ##  $ results.SRR1166445.bam: int  34551055 4152874 0 0 0 0 0 0 8718098 0 ...
    ##  $ results.SRR1166446.bam: int  29479230 2701231 0 0 0 0 0 0 7840826 0 ...
    ##  $ results.SRR1166447.bam: int  27056340 2114947 0 0 0 0 0 0 6974900 0 ...

``` r
length(fc_summary)
```

    ## [1] 7

``` r
dim(fc_summary)
```

    ## [1] 14  7

``` r
summary(fc_summary)
```

    ##        Status   results.SRR1166442.bam results.SRR1166443.bam
    ##  Length   :14   Min.   :       0       Min.   :       0      
    ##  N.unique :14   1st Qu.:       0       1st Qu.:       0      
    ##  N.blank  : 0   Median :       0       Median :       0      
    ##  Min.nchar: 8   Mean   : 3278160       Mean   : 3634416      
    ##  Max.nchar:29   3rd Qu.: 2003050       3rd Qu.: 1927820      
    ##                 Max.   :31906934       Max.   :35947499      
    ##  results.SRR1166444.bam results.SRR1166445.bam results.SRR1166446.bam
    ##  Min.   :       0       Min.   :       0       Min.   :       0      
    ##  1st Qu.:       0       1st Qu.:       0       1st Qu.:       0      
    ##  Median :       0       Median :       0       Median :       0      
    ##  Mean   : 2823519       Mean   : 3624006       Mean   : 3063992      
    ##  3rd Qu.: 1217287       3rd Qu.: 2381141       3rd Qu.: 2067630      
    ##  Max.   :28121545       Max.   :34551055       Max.   :29479230      
    ##  results.SRR1166447.bam
    ##  Min.   :       0      
    ##  1st Qu.:       0      
    ##  Median :       0      
    ##  Mean   : 2765562      
    ##  3rd Qu.: 1624844      
    ##  Max.   :27056340

``` r
head(fc_summary, 10)
```

    ##                       Status results.SRR1166442.bam results.SRR1166443.bam
    ## 1                   Assigned               31906934               35947499
    ## 2        Unassigned_Unmapped                2920552                2506032
    ## 3       Unassigned_Read_Type                      0                      0
    ## 4       Unassigned_Singleton                      0                      0
    ## 5  Unassigned_MappingQuality                      0                      0
    ## 6         Unassigned_Chimera                      0                      0
    ## 7  Unassigned_FragmentLength                      0                      0
    ## 8       Unassigned_Duplicate                      0                      0
    ## 9    Unassigned_MultiMapping                8281123                9321988
    ## 10      Unassigned_Secondary                      0                      0
    ##    results.SRR1166444.bam results.SRR1166445.bam results.SRR1166446.bam
    ## 1                28121545               34551055               29479230
    ## 2                 1573862                4152874                2701231
    ## 3                       0                      0                      0
    ## 4                       0                      0                      0
    ## 5                       0                      0                      0
    ## 6                       0                      0                      0
    ## 7                       0                      0                      0
    ## 8                       0                      0                      0
    ## 9                 7425677                8718098                7840826
    ## 10                      0                      0                      0
    ##    results.SRR1166447.bam
    ## 1                27056340
    ## 2                 2114947
    ## 3                       0
    ## 4                       0
    ## 5                       0
    ## 6                       0
    ## 7                       0
    ## 8                       0
    ## 9                 6974900
    ## 10                      0

``` r
# Gene lengths in bp 
gene_length <- counts_raw$Length
names(gene_length) <- counts_raw$Geneid
head(gene_length)
```

    ##   YAL068C YAL067W-A   YAL067C   YAL065C YAL064W-B YAL064C-A 
    ##       363       228      1782       387       381       381

# Count matrix table

``` r
# create the clean count matrix table 
counts  <- counts_raw[, 7:12]
rownames(counts) <- counts_raw$Geneid
colnames(counts) <- str_extract(colnames(counts), "SRR[0-9]+")

dim(counts)
```

    ## [1] 6477    6

``` r
head(counts)
```

    ##           SRR1166442 SRR1166443 SRR1166444 SRR1166445 SRR1166446 SRR1166447
    ## YAL068C          141        196        154        207        124        134
    ## YAL067W-A          4          3          6          5          9          6
    ## YAL067C         3484       3742       2237       1154       1118        885
    ## YAL065C           60         69         42         47         52         38
    ## YAL064W-B         58         90         61         64         50         49
    ## YAL064C-A        149        173        107        161        113        130

``` r
# Sample table: link each SRR to its sugar condition 
# ENA: SRR -> SRX
# Read ENA files 
ena_report <- bind_rows(lapply(list.files(pattern = "filereport"), read.delim))
dim(ena_report)
```

    ## [1] 6 9

``` r
ena_report <- select(ena_report, run = run_accession, srx = experiment_accession)

# Read GEO metadata
geo <- read.delim("GSE54825_series_matrix.txt", header = FALSE, skip = 27, nrows = 38)
title <- unlist(geo[geo$V1 == "!Sample_title", -1])
carbon <- unlist(geo[grepl("carbon source", geo$V2), -1])
rel <- geo[geo$V1 == "!Sample_relation", -1]

srx <- apply(rel, 2, function(x) {
    x <- str_extract(x, "SRX[0-9]+")
    x <- x[!is.na(x)]
    x[1]
  })

# Create GEO data frame
geo_tbl <- data.frame(
  srx = srx,
  title = title,
  condition = tolower(str_remove(carbon, "carbon source: "))
)

length(srx)
```

    ## [1] 6

``` r
length(title)
```

    ## [1] 6

``` r
length(carbon)
```

    ## [1] 6

``` r
# join ENA and GEO data
samples <- left_join(ena_report, geo_tbl, by = "srx")

# set glucose as reference 
samples$condition <- factor(samples$condition,
                           levels = c("glucose", "cellobiose"))

# check all count matrix samples are present 
all(colnames(counts) %in% samples$run)
```

    ## [1] TRUE

``` r
# Reorder metadata to match
samples <- samples[match(colnames(counts), samples$run), ]

# Confirm sample order
all(colnames(counts) == samples$run)
```

    ## [1] TRUE

## RPKM (Normalisation)

RPKM = count/ gene legnth(kb) / total reads in sample (millions)

``` r
total_millions <- colSums(counts) /1e6 # reads per sample in millions
length_kb <- gene_length /1000
rpkm <- sweep(counts / length_kb, 2, total_millions, "/" )
head(rpkm)
```

    ##           SRR1166442 SRR1166443 SRR1166444 SRR1166445 SRR1166446 SRR1166447
    ## YAL068C   12.1738351 15.0203747 15.0860283 16.5045013  11.587745 13.6436046
    ## YAL067W-A  0.5498447  0.3660309  0.9357875  0.6347078   1.339034  0.9726293
    ## YAL067C   61.2752896 58.4154065 44.6394780 18.7429004  21.282271 18.3555129
    ## YAL065C    4.8590930  4.9598603  3.8592165  3.5150020   4.558020  3.6291388
    ## YAL064W-B  4.7710937  6.5712631  5.6933211  4.8617619   4.451731  4.7533748
    ## YAL064C-A 12.2567751 12.6314279  9.9866453 12.2303698  10.060912 12.6109943

``` r
#identify cellobiose samples
cellobiose_runs <- samples$run[
  samples$condition == "cellobiose"
]

# calculate mean RPKM across cellobiose samples 
top_cellobiose <- sort(
  rowMeans(rpkm[, cellobiose_runs, drop = FALSE]),
  decreasing = TRUE
)

# Display top 10 genes
head(top_cellobiose, 10)
```

    ##   YLR110C YPR036W-A   YKL060C   YOR202W   YOL154W   YGR192C   YKL152C   YFR053C 
    ## 18308.537 11992.726 10614.929  9957.577  9837.241  9678.587  9584.288  9164.583 
    ## YDR524C-B   YDR155C 
    ##  8729.738  8683.052

``` r
gene_length[c("YPR036W-A", "YDR524C-B", "YLR110C", "YGR192C")]
```

    ## YPR036W-A YDR524C-B   YLR110C   YGR192C 
    ##       204       201       402       999

``` r
# rank of the papers top 3 cellobiose genes
paper_top <- c(
   CCW12 = "YLR110C",
  TDH3 = "YGR192C",
  FBA1 = "YKL060C"
)

top3_check <- data.frame(
  gene = names(paper_top),
  systematic_name = unname(paper_top),
   rank = match(paper_top, names(top_cellobiose)),
  mean_rpkm = round(top_cellobiose[paper_top], 2),
  row.names = NULL
)

print(top3_check)
```

    ##    gene systematic_name rank mean_rpkm
    ## 1 CCW12         YLR110C    1  18308.54
    ## 2  TDH3         YGR192C    6   9678.59
    ## 3  FBA1         YKL060C    3  10614.93

## Filter low count genes

``` r
# keep genes with at least 10 reads in at least 3 samples 
keep <- rowSums(counts >= 10) >= 3

# create filtered count matrix 
counts_filt <-  counts[keep,]

# count genes removed and retained 
removed <- sum(!keep)
retained <- sum(keep)

# Display results 
cat("Genes removed:", removed, "\n")
```

    ## Genes removed: 447

``` r
cat("Genes retained:", retained, "\n")
```

    ## Genes retained: 6030

``` r
dim(counts_filt)
```

    ## [1] 6030    6

## Quality Control plots

calculate counts per million reads; log2(CPM + 1) for plotting

``` r
cpm <- sweep(counts_filt, 2, colSums(counts_filt)/ 1e6, "/")

# Log2 transformation 
logcpm <- log2(cpm + 1)

# colour samples by condition 
cols <- ifelse(
  samples$condition == "glucose",
  "steelblue",
  "red"
)

# increase margion for sample labels
par(mar = c(8, 5, 3, 1))

boxplot(
  logcpm,
  col = cols,
  las = 2,
  ylab = "log2(CPM + 1)",
  main = "Expression distribution per sample"
)

legend(
  "bottomright",
  legend = c("glucose", "cellobiose"),
  fill = c("steelblue", "red"),
  bg = "white"
)
```

![](Analysis_files/figure-gfm/unnamed-chunk-6-1.svg)<!-- -->

## Hierarchial clustering

``` r
# Calculate distance between samples
sample_dist <- dist(t(logcpm), method = "euclidean")

# Perform hierarchical clustering
hc <- hclust(sample_dist, method = "complete")

# Plot dendrogram
par(mar = c(2, 4, 3, 1))

plot(
  hc,
  labels = samples$title,
  main = "Hierarchical clustering of samples",
  xlab = "",
  sub = "",
  ylab = "Euclidean distance"
)

# Add legend
legend(
  "topright",
  legend = c("glucose (...B)", "cellobiose (...D)"),
  text.col = c("steelblue", "darkorange"),
  bty = "n"
)
```

![](Analysis_files/figure-gfm/unnamed-chunk-7-1.svg)<!-- -->

## PCA

``` r
# Perform PCA 
pca <- prcomp(t(logcpm))
# calculate percentage of variance explained
var_pc <- round(
  100 * pca$sdev^2 / sum(pca$sdev^2),
  1
)

# create PCA data frame 
pca_df <-  data.frame(
  pca$x[, 1:2],
  samples
)

# plot PCA
ggplot(
  pca_df,
  aes(x = PC1, y = PC2, colour = condition, label = title)
) +
  geom_point(size = 3) +
  geom_text(vjust = -1, show.legend = FALSE) +
  scale_colour_manual(
    values = c(glucose = "steelblue", cellobiose = "darkorange")
  ) +
  labs(
    x = paste0("PC1 (", var_pc[1], "%)"),
    y = paste0("PC2 (", var_pc[2], "%)"),
    title = "PCA of samples"
  ) +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  theme_bw()
```

![](Analysis_files/figure-gfm/unnamed-chunk-8-1.svg)<!-- -->

## DESEQ2

``` r
library(DESeq2)
```

    ## Loading required package: S4Vectors

    ## Loading required package: stats4

    ## Loading required package: BiocGenerics

    ## Loading required package: generics

    ## 
    ## Attaching package: 'generics'

    ## The following object is masked from 'package:lubridate':
    ## 
    ##     as.difftime

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     explain

    ## The following objects are masked from 'package:base':
    ## 
    ##     as.difftime, as.factor, as.ordered, intersect, is.element, setdiff,
    ##     setequal, union

    ## 
    ## Attaching package: 'BiocGenerics'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     combine

    ## The following objects are masked from 'package:stats':
    ## 
    ##     IQR, mad, sd, var, xtabs

    ## The following object is masked from 'package:utils':
    ## 
    ##     data

    ## The following objects are masked from 'package:base':
    ## 
    ##     anyDuplicated, aperm, append, as.data.frame, basename, cbind,
    ##     colnames, dirname, do.call, duplicated, eval, evalq, Filter, Find,
    ##     get, grep, grepl, is.unsorted, lapply, Map, mapply, match, mget,
    ##     order, paste, pmax, pmax.int, pmin, pmin.int, Position, rank,
    ##     rbind, Reduce, rownames, sapply, saveRDS, scale, sequence, table,
    ##     tapply, transform, unique, unsplit, which.max, which.min

    ## 
    ## Attaching package: 'S4Vectors'

    ## The following objects are masked from 'package:lubridate':
    ## 
    ##     second, second<-

    ## The following objects are masked from 'package:dplyr':
    ## 
    ##     first, rename

    ## The following object is masked from 'package:tidyr':
    ## 
    ##     expand

    ## The following object is masked from 'package:utils':
    ## 
    ##     findMatches

    ## The following objects are masked from 'package:base':
    ## 
    ##     expand.grid, I, unname

    ## Loading required package: IRanges

    ## 
    ## Attaching package: 'IRanges'

    ## The following object is masked from 'package:lubridate':
    ## 
    ##     %within%

    ## The following objects are masked from 'package:dplyr':
    ## 
    ##     collapse, desc, slice

    ## The following object is masked from 'package:purrr':
    ## 
    ##     reduce

    ## Loading required package: GenomicRanges

    ## Loading required package: Seqinfo

    ## Loading required package: SummarizedExperiment

    ## Loading required package: MatrixGenerics

    ## Loading required package: matrixStats

    ## 
    ## Attaching package: 'matrixStats'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     count

    ## 
    ## Attaching package: 'MatrixGenerics'

    ## The following objects are masked from 'package:matrixStats':
    ## 
    ##     colAlls, colAnyNAs, colAnys, colAvgsPerRowSet, colCollapse,
    ##     colCounts, colCummaxs, colCummins, colCumprods, colCumsums,
    ##     colDiffs, colIQRDiffs, colIQRs, colLogSumExps, colMadDiffs,
    ##     colMads, colMaxs, colMeans2, colMedians, colMins, colOrderStats,
    ##     colProds, colQuantiles, colRanges, colRanks, colSdDiffs, colSds,
    ##     colSums2, colTabulates, colVarDiffs, colVars, colWeightedMads,
    ##     colWeightedMeans, colWeightedMedians, colWeightedSds,
    ##     colWeightedVars, rowAlls, rowAnyNAs, rowAnys, rowAvgsPerColSet,
    ##     rowCollapse, rowCounts, rowCummaxs, rowCummins, rowCumprods,
    ##     rowCumsums, rowDiffs, rowIQRDiffs, rowIQRs, rowLogSumExps,
    ##     rowMadDiffs, rowMads, rowMaxs, rowMeans2, rowMedians, rowMins,
    ##     rowOrderStats, rowProds, rowQuantiles, rowRanges, rowRanks,
    ##     rowSdDiffs, rowSds, rowSums2, rowTabulates, rowVarDiffs, rowVars,
    ##     rowWeightedMads, rowWeightedMeans, rowWeightedMedians,
    ##     rowWeightedSds, rowWeightedVars

    ## Loading required package: Biobase

    ## Welcome to Bioconductor
    ## 
    ##     Vignettes contain introductory material; view with
    ##     'browseVignettes()'. To cite Bioconductor, see
    ##     'citation("Biobase")', and for packages 'citation("pkgname")'.

    ## 
    ## Attaching package: 'Biobase'

    ## The following object is masked from 'package:MatrixGenerics':
    ## 
    ##     rowMedians

    ## The following objects are masked from 'package:matrixStats':
    ## 
    ##     anyMissing, rowMedians

``` r
# Build the DESeq2 object
dds <- DESeqDataSetFromMatrix(
  countData = counts_filt,
  colData = samples,
  design = ~ condition
)

# Normalisation, dispersion estimation and testing
dds <- DESeq(dds)
```

    ## estimating size factors

    ## estimating dispersions

    ## gene-wise dispersion estimates

    ## mean-dispersion relationship

    ## -- note: fitType='parametric', but the dispersion trend was not well captured by the
    ##    function: y = a/x + b, and a local regression fit was automatically substituted.
    ##    specify fitType='local' or 'mean' to avoid this message next time.

    ## final dispersion estimates

    ## fitting model and testing

``` r
# Results: cellobiose vs glucose
res <- results(
  dds,
  contrast = c("condition", "cellobiose", "glucose"),
  alpha = 0.001, pAdjustMethod = "BH")
summary(res)
```

    ## 
    ## out of 6030 with nonzero total read count
    ## adjusted p-value < 0.001
    ## LFC > 0 (up)       : 1902, 32%
    ## LFC < 0 (down)     : 1840, 31%
    ## outliers [1]       : 0, 0%
    ## low counts [2]     : 0, 0%
    ## (mean count < 7)
    ## [1] see 'cooksCutoff' argument of ?results
    ## [2] see 'independentFiltering' argument of ?results

``` r
# Results table, sorted by adjusted p-value
res_df <- as.data.frame(res)
res_df$gene <- rownames(res_df)
res_df <- res_df[order(res_df$padj), ]

# Significant genes 
sig <- subset(res_df, !is.na(padj) & padj <= 0.001 & abs(log2FoldChange) >= 1)

sum(!is.na(res_df$padj))        # genes tested
```

    ## [1] 6030

``` r
nrow(sig)                       # total significant (paper - 519)
```

    ## [1] 592

``` r
sum(sig$log2FoldChange > 0)     # upregulated
```

    ## [1] 301

``` r
sum(sig$log2FoldChange < 0)     # downregulated
```

    ## [1] 291

``` r
head(sig, 10)                   
```

    ##          baseMean log2FoldChange      lfcSE      stat pvalue padj    gene
    ## YAL012W 17950.336      -2.809563 0.06586921 -42.65366      0    0 YAL012W
    ## YBL075C  7663.699       2.515382 0.04532617  55.49515      0    0 YBL075C
    ## YBL030C  7419.069       2.400183 0.06216077  38.61250      0    0 YBL030C
    ## YBR039W 15475.550       2.046779 0.04900348  41.76803      0    0 YBR039W
    ## YBR050C  2464.747       4.231302 0.06610227  64.01145      0    0 YBR050C
    ## YBR092C 17901.340      -3.256782 0.07281528 -44.72662      0    0 YBR092C
    ## YBR213W  2012.727      -3.311556 0.07054442 -46.94284      0    0 YBR213W
    ## YDL204W  4087.151       3.062686 0.05059825  60.52948      0    0 YDL204W
    ## YDL170W  7181.945      -1.701238 0.04382749 -38.81669      0    0 YDL170W
    ## YDL059C  2307.433      -3.188742 0.07199257 -44.29265      0    0 YDL059C

``` r
# Save results 
dir.create("DESeq2_results", showWarnings = FALSE)
write.csv(res_df, "DESeq2_results/all_DESeq2_results.csv", row.names = FALSE)
write.csv(subset(sig, log2FoldChange > 0), "DESeq2_results/upregulated_genes.csv", row.names = FALSE)
write.csv(subset(sig, log2FoldChange < 0), "DESeq2_results/downregulated_genes.csv", row.names = FALSE)
```

# volcano plot

``` r
# Load packages
library(ggrepel)

# Cut offs as in the paper
padj_cutoff <- 0.001
log2FC_cutoff <- 1

# Handle adjusted p values of zero and missing values
res_df$padj_plot <- ifelse(is.na(res_df$padj), NA, pmax(res_df$padj, 1e-300))

# Label genes as upregulated, downregulated or not significant
res_df$status <- "not significant"
valid <- !is.na(res_df$padj) & !is.na(res_df$log2FoldChange)

res_df$status[
  valid & res_df$padj <= padj_cutoff & res_df$log2FoldChange >= log2FC_cutoff
] <- "upregulated"

res_df$status[
  valid & res_df$padj <= padj_cutoff & res_df$log2FoldChange <= -log2FC_cutoff
] <- "downregulated"

# Key genes from the paper
key_genes <- data.frame(
  gene = c("YFR053C", "YCL040W"),
  label = c("HXK1", "GLK1")
)

key_df <- merge(res_df, key_genes, by = "gene")
print(key_df[, c("gene", "label", "log2FoldChange", "padj")])
```

    ##      gene label log2FoldChange          padj
    ## 1 YCL040W  GLK1       1.516456 5.151071e-135
    ## 2 YFR053C  HXK1       4.751282  0.000000e+00

``` r
# Count upregulated and downregulated genes
n_up <- sum(res_df$status == "upregulated")
n_down <- sum(res_df$status == "downregulated")
cat("Upregulated genes:", n_up, "\n")
```

    ## Upregulated genes: 301

``` r
cat("Downregulated genes:", n_down, "\n")
```

    ## Downregulated genes: 291

``` r
volcano_plot <- ggplot(
  res_df,
  aes(x = log2FoldChange, y = -log10(padj_plot), colour = status)
) +

  # Plot all genes
  geom_point(size = 1, alpha = 0.6) +

  # Set colours
  scale_colour_manual(
    values = c(
      "upregulated" = "darkorange",
      "downregulated" = "steelblue",
      "not significant" = "grey70"
    ),
    breaks = c("upregulated", "downregulated", "not significant")
  ) +

  geom_vline(
    xintercept = c(-log2FC_cutoff, log2FC_cutoff),
    linetype = "dashed",
    colour = "black"
  ) +

  # Adjusted p value cut off
  geom_hline(
    yintercept = -log10(padj_cutoff),
    linetype = "dashed",
    colour = "black"
  ) +

  # Highlight HXK1 and GLK1
  geom_point(
    data = key_df,
    aes(x = log2FoldChange, y = -log10(padj_plot)),
    inherit.aes = FALSE,
    colour = "black",
    size = 2.5
  ) +

  # Label key genes without overlapping
  geom_text_repel(
    data = key_df,
    aes(x = log2FoldChange, y = -log10(padj_plot), label = label),
    inherit.aes = FALSE,
    colour = "black",
    fontface = "bold",
    size = 4,
    box.padding = 0.5,
    point.padding = 0.3,
    max.overlaps = Inf
  ) +

  # Axis labels and title
  labs(
    x = "log2 fold change (cellobiose vs glucose)",
    y = "-log10 adjusted p-value",
    colour = NULL,
    title = "Differential expression: cellobiose vs glucose",
    subtitle = paste0(n_up, " upregulated, ", n_down, " downregulated (padj <= 0.001, |FC| >= 2)")
  ) +

  # Plot theme
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 12)
  )

print(volcano_plot)
```

![](Analysis_files/figure-gfm/unnamed-chunk-10-1.svg)<!-- -->

``` r
ggsave(
  "Volcano_plot_cellobiose_vs_glucose.svg",
  plot = volcano_plot,
  width = 8,
  height = 6
)
```
