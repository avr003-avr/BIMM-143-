# Class 11
Alexis Rodriguez TSN:200047717

\##Background

-HIV_PR_MONOMR -HIV_PR_DIMER -My find-a-gene protein sequence

Here we analyze the resulting models and make some diagnostic plots that
inform on model reliability

\##1.HIV_PR MONOMER

``` r
pdb_files <-list.files(path="HIV_monomer_94b5b_0",full.name=T,pattern="*.pdb")
```

``` r
library(bio3d)
pdbs <- pdbaln(pdb_files, fit=TRUE, exefile ="msa")
```

    Reading PDB files:
    HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_001_alphafold2_ptm_model_4_seed_000.pdb
    HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_002_alphafold2_ptm_model_5_seed_000.pdb
    HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_003_alphafold2_ptm_model_3_seed_000.pdb
    HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_004_alphafold2_ptm_model_1_seed_000.pdb
    HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_005_alphafold2_ptm_model_2_seed_000.pdb
    .....

    Extracting sequences

    pdb/seq: 1   name: HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_001_alphafold2_ptm_model_4_seed_000.pdb 
    pdb/seq: 2   name: HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_002_alphafold2_ptm_model_5_seed_000.pdb 
    pdb/seq: 3   name: HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_003_alphafold2_ptm_model_3_seed_000.pdb 
    pdb/seq: 4   name: HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_004_alphafold2_ptm_model_1_seed_000.pdb 
    pdb/seq: 5   name: HIV_monomer_94b5b_0/HIV_monomer_94b5b_0_unrelaxed_rank_005_alphafold2_ptm_model_2_seed_000.pdb 

\##RMSD Calculate the RMSD of all the models to each other (i.e pairwise
RMSD)

``` r
rd <-rmsd( pdbs,fit=T)
```

    Warning in rmsd(pdbs, fit = T): No indices provided, using the 99 non NA positions

``` r
range(rd)
```

    [1] 0.000 1.231

and make a heatmap diaplay

``` r
library(pheatmap)

colnames(rd) <- paste0("m",1:5)
rownames(rd) <- paste0("m",1:5)
pheatmap(rd)
```

![](class11_files/figure-commonmark/unnamed-chunk-5-1.png)

\##RMSF Calculate RMSF- how far apart each amaino acid id across all 5
Alphafold models

``` r
rf<-rmsf(pdbs$xyz)
plot.bio3d(rf)
```

![](class11_files/figure-commonmark/unnamed-chunk-6-1.png)

\##Residue Conservation

Read the AF MSA

``` r
aln_file<- list.files(path = "HIV_monomer_94b5b_0",pattern = "a3m$",full.names = TRUE)
aln <-read.fasta(aln_file[1], to.upper=TRUE)
```

    [1] " ** Duplicated sequence id's: 101 **"

``` r
sim <- conserv(aln)
```

``` r
plot(sim,typ="h")
```

![](class11_files/figure-commonmark/unnamed-chunk-9-1.png)

``` r
con<-consensus(aln,cutoff = 0.9)
con$seq
```

      [1] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [19] "-" "-" "-" "-" "-" "-" "D" "T" "G" "A" "-" "-" "-" "-" "-" "-" "-" "-"
     [37] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [55] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [73] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [91] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [109] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [127] "-" "-" "-" "-" "-" "-"

For final visualization of these functionally important sites we can map
this conservation score to the Occupancy column of a PDB file for
viewing in molecular viewer programs such as Mol\*, PyMol, VDM, chimera
ect.

``` r
m1.pdb <- read.pdb(pdb_files[1])
occ <- vec2resno(sim[1:99], m1.pdb$atom$resno)
write.pdb(m1.pdb, o=occ, file="m1_conserv.pdb")
```

\##AF scores(pLDD and PAE score plots)

The pLDD scores are stored in the PDB models “B-factor”COL in a separate
JSON file in the results in the directory. we can use either :

``` r
pdb <- read.pdb("1hsg")
```

      Note: Accessing on-line PDB file

``` r
plotb3(pdbs$b[1,], typ="l", lwd=2, sse=pdb)
```

    Warning in plotb3(pdbs$b[1, ], typ = "l", lwd = 2, sse = pdb): Length of input
    'sse' does not equal the length of input 'x'; Ignoring 'sse'

``` r
points(pdbs$b[2,], typ="l", col="red")
points(pdbs$b[3,], typ="l", col="blue")
points(pdbs$b[4,], typ="l", col="darkgreen")
points(pdbs$b[5,], typ="l", col="orange")
abline(v=100, col="gray")
```

![](class11_files/figure-commonmark/unnamed-chunk-12-1.png)

``` r
plot(m1.pdb$atom$b[m1.pdb$calpha],typ="h")
```

![](class11_files/figure-commonmark/unnamed-chunk-13-1.png)

\##2.HIV_PR dimer

``` r
results_dir <- "HIV_Dimer_23119" 
```

``` r
pdb_files_Dimer<- list.files(path=results_dir,
                        pattern="*.pdb",
                        full.names = TRUE)

basename(pdb_files_Dimer)
```

    [1] "HIV_Dimer_23119_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb"
    [2] "HIV_Dimer_23119_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb"
    [3] "HIV_Dimer_23119_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb"
    [4] "HIV_Dimer_23119_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb"
    [5] "HIV_Dimer_23119_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb"

\##RMSD

``` r
pdbs_Dimer <- pdbaln(pdb_files_Dimer, fit=TRUE, exefile="msa")
```

    Reading PDB files:
    HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb
    HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb
    HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb
    HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb
    HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb
    .....

    Extracting sequences

    pdb/seq: 1   name: HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb 
    pdb/seq: 2   name: HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb 
    pdb/seq: 3   name: HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb 
    pdb/seq: 4   name: HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb 
    pdb/seq: 5   name: HIV_Dimer_23119/HIV_Dimer_23119_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb 

``` r
rdDimer <-rmsd(pdbs_Dimer, fit=T)
```

    Warning in rmsd(pdbs_Dimer, fit = T): No indices provided, using the 198 non NA positions

``` r
range(rdDimer)
```

    [1]  0.000 14.396

``` r
library(pheatmap)

colnames(rdDimer) <- paste0("m",1:5)
rownames(rdDimer) <- paste0("m",1:5)
pheatmap(rdDimer)
```

![](class11_files/figure-commonmark/unnamed-chunk-18-1.png)

\##RMSF

``` r
rfD<-rmsf(pdbs_Dimer$xyz)
plot.bio3d(rfD)
```

![](class11_files/figure-commonmark/unnamed-chunk-19-1.png)

## Residue Conservation

``` r
aln_file<- list.files(path = "HIV_Dimer_23119",pattern = "a3m$",full.names = TRUE)
aln <-read.fasta(aln_file[1], to.upper=TRUE)
```

    [1] " ** Duplicated sequence id's: 101 **"
    [2] " ** Duplicated sequence id's: 101 **"

``` r
dim(aln$ali)
```

    [1] 5397  132

``` r
sim<-conserv(aln)
```

``` r
pdb <- read.pdb2("1hsg")
```

      Note: Accessing on-line PDB file
      HEADER    HYDROLASE (ACID PROTEINASE)             31-MAR-95   1HSG               

``` r
plotb3(sim[1:99], sse=trim.pdb(pdb, chain="A"),
       ylab="Conservation Score")
```

![](class11_files/figure-commonmark/unnamed-chunk-24-1.png)

``` r
con <- consensus(aln, cutoff = 0.9)
con$seq
```

      [1] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [19] "-" "-" "-" "-" "-" "-" "D" "T" "G" "A" "-" "-" "-" "-" "-" "-" "-" "-"
     [37] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [55] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [73] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [91] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [109] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [127] "-" "-" "-" "-" "-" "-"

``` r
m1.pdb <- read.pdb(pdb_files[1])

occ <- vec2resno((sim[1:99] + sim[1:99]) / 2,
                 m1.pdb$atom$resno)


write.pdb(m1.pdb, o=occ, file="m1_conserv.pdb")

head(sim, 132)
```

      [1]  2.612893e-01  2.233921e-01  2.135337e-01  4.476172e-01  5.641606e-01
      [6]  4.829977e-01  5.110068e-01  6.829731e-01  7.844594e-01  2.096806e-01
     [11]  5.713313e-01  4.186027e-01  4.414996e-01  4.727452e-01  5.736551e-01
     [16]  4.099417e-01  7.203543e-01  6.011525e-01  2.685733e-01  9.989757e-02
     [21]  5.993075e-01  5.156244e-01  7.461010e-01  6.799551e-01  8.254163e-01
     [26]  8.210974e-01  8.285221e-01  8.370147e-01  7.813538e-01  5.065518e-01
     [31]  6.867012e-01  6.422563e-01  3.826306e-01  3.993347e-01  3.400129e-01
     [36]  3.308184e-01  2.310323e-01  5.243286e-01  5.761868e-01  5.295825e-01
     [41]  3.243912e-01  6.083522e-01  3.484323e-01  5.792177e-01  5.139664e-01
     [46]  2.818074e-01  4.708851e-01  4.237248e-01  5.975407e-01  4.862008e-01
     [51]  5.388935e-01  6.310724e-01  3.635120e-01  3.230858e-01  3.757427e-01
     [56]  5.196217e-01  4.006959e-01  4.100068e-01  5.111591e-01  3.760743e-01
     [61]  3.211946e-01  3.528159e-01  2.065414e-01  4.377746e-01  5.032086e-01
     [66]  4.801344e-01  3.684613e-01  5.078564e-01  2.797379e-01  4.767428e-01
     [71]  2.378277e-01  2.544895e-01  3.365157e-01  3.926623e-01  5.103895e-01
     [76]  4.869608e-01  4.303047e-01  5.363540e-01  4.895202e-01  5.788883e-01
     [81]  6.353329e-01  2.134638e-01  5.024920e-01  4.688478e-01  4.782835e-01
     [86]  5.111194e-01  5.317726e-01  4.685736e-01  2.707568e-01  3.962921e-01
     [91]  4.681833e-01  3.887935e-01  2.926075e-01  5.304051e-01  4.212003e-01
     [96]  5.152079e-01  5.626101e-01  5.294416e-01  4.603765e-01 -1.323320e-04
    [101] -4.886305e-05  1.196612e-04  5.809311e-05  6.299659e-05  1.348387e-04
    [106]  2.777262e-05  1.638886e-04  7.491876e-05  3.777186e-07  3.632966e-06
    [111]  8.790541e-07 -1.696300e-06  4.051890e-07 -6.180849e-08 -1.854255e-07
    [116]  8.309808e-07  1.510874e-07  7.554371e-08  6.867610e-09 -6.867610e-09
    [121]  0.000000e+00  0.000000e+00  0.000000e+00  0.000000e+00  0.000000e+00
    [126]  0.000000e+00  0.000000e+00  0.000000e+00  0.000000e+00  0.000000e+00
    [131]  0.000000e+00  0.000000e+00

``` r
length(c(sim[1:99], sim[1:99]))
```

    [1] 198

``` r
length(unique(m1.pdb$atom$resno))
```

    [1] 99

``` r
length(m1.pdb$atom$resno)
```

    [1] 757

``` r
ls()
```

     [1] "aln"             "aln_file"        "con"             "m1.pdb"         
     [5] "occ"             "pdb"             "pdb_files"       "pdb_files_Dimer"
     [9] "pdbs"            "pdbs_Dimer"      "rd"              "rdDimer"        
    [13] "results_dir"     "rf"              "rfD"             "sim"            

``` r
m1.pdb <- read.pdb(pdb_files[1])

resno <- m1.pdb$atom$resno

cat("Length of sim:", length(sim), "\n")
```

    Length of sim: 132 

``` r
cat("Number of consecutive residues:", length(rle(resno)$values), "\n")
```

    Number of consecutive residues: 99 

``` r
cat("Number of atoms:", length(resno), "\n")
```

    Number of atoms: 757 

``` r
length(rle(resno)$values)
```

    [1] 99

\##AF scores(pLDD and PAE score plots)

``` r
pdb<-read.pdb("1hsg")
```

      Note: Accessing on-line PDB file

    Warning in get.pdb(file, path = tempdir(), verbose = FALSE):
    /var/folders/4x/_nbtn0z915v7v7chb4sct5mw0000gn/T//RtmpjAqMAh/1hsg.pdb exists.
    Skipping download

``` r
pdbs_plot_dimer<-plotb3(pdbs_Dimer$b[1,], typ="l", lwd=2, sse=pdb)
points(pdbs_Dimer$b[2,], typ="l", col="red")
points(pdbs_Dimer$b[3,], typ="l", col="blue")
points(pdbs_Dimer$b[4,], typ="l", col="darkgreen")
points(pdbs_Dimer$b[5,], typ="l", col="orange")
abline(v=100, col="gray")
```

![](class11_files/figure-commonmark/unnamed-chunk-31-1.png)

``` r
sim <- conserv(aln)
```

``` r
plotb3(sim[1:99], sse=trim.pdb(pdb, chain="A"),
       ylab="Conservation Score")
```

![](class11_files/figure-commonmark/unnamed-chunk-33-1.png)

\##3.Find Gene Project

``` r
pdb_files <-list.files(path="HIV_monomer_94b5b_0",full.name=T,pattern="*.pdb")
```

\`\`\`

\##RMSD

\##RMSF

\##Residue Conservation

\##AF scores(pLDD and PAE score plots)
