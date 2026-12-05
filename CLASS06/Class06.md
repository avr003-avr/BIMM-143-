# Class06
Alexis Rodriguez (TSS:200047717)

- [A generated DNA Function](#a-generated-dna-function)
- [A new generated protein function](#a-new-generated-protein-function)
- [BLASTp search against nr — are your peptides “unique in
  nature”?](#blastp-search-against-nr--are-your-peptides-unique-in-nature)

\##Background

All functions in R have at least 3 things:

-a *name* (We pick that and use it to call the function)

- input *arguments* (One or more comma separate inputs that go inside
  the brackets when we call the function)

- the *body* (the line of R code that do the work of the function)

``` r
add<-function(x,y=0) { x+y }
```

Let’s test our new function

``` r
add(x=1,y=100)
```

    [1] 101

how about:

``` r
add(10)
```

    [1] 10

``` r
add<-function(x,y,z){x+y+z}
```

> **Q1b**For you second version, adapt your first function so it can
> take a single input vector or two inputs as before. For example,
> add(4, 7) and add( c(4,7,10) ).

``` r
add<-function(x,y=0) {sum(x+y)}
```

``` r
add(c(4,7,10))
```

    [1] 21

> **Q1a**Your first version of the function should add two input numbers
> together. For example, add(4, 7) should return 11.

``` r
add(4,7)
```

    [1] 11

> **Q1c.**Finally, on your own (outside of class) create a third version
> of your function that can add any number of inputs that the user
> provides. For example, add(1, 2, 3, -4) should return 2. Hint: explore
> the … (dots) argument or the base R function sum().

For HW

``` r
add_all<-function(...){sum(c(...)) }

add_all(1, 2, 3, 5)
```

    [1] 11

## A generated DNA Function

> **Q2a**.Your first version should return a multi-element vector of
> single character nucleotides. For example generate_dna(6) might return
> “A”, “T”, “T”, “G”, “A”, “C”.

Useful base R functions that you may (or may not) find useful for this
lab include: `sample()` , `paste()`, `paste0()`, `if()`, `for()`,
`sapply()`, `nchar()`, and `cat()`

The sample() function looks useful. There are two **required arguments**
(i.e inputs I must give that don’t have a default value)

``` r
sample(x=1:10,size=4)
```

    [1] 2 9 1 4

We can use this with “A”, “C”, “G” and “T” as input x to make random
nucleotide sequences:

``` r
sample(x=c("A","C","G","T"),size = 2)
```

    [1] "G" "T"

``` r
sample(x=c("A","C","G","T"),size = 15,replace=TRUE)
```

     [1] "G" "C" "T" "A" "C" "C" "C" "C" "C" "G" "A" "G" "C" "G" "G"

COOL! We have a working snipet of code that does something useful!This
can serve as the “body” of our first `generate_dna()` function.

``` r
generate_dna<-(function(len){sample(x=c("A","C","G","T"),size = len                  ,replace=TRUE)})
```

> **Q2a** Your first version should return a multi-element vector of
> single character nucleotides. For example generate_dna(6) might return
> “A”, “T”, “T”, “G”, “A”, “C”

``` r
generate_dna(6)
```

    [1] "A" "T" "G" "T" "T" "G"

> **Q2b.**Your second version should optionally be able to return either
> a multi-element vector of single character nucleotides (as before) or
> a single character string (not a vector of single letters but a singe
> vector of multiple letters). For example “AAGGCTG”.

The functions `paste()`,`paste0()`, and `if()` might be useful here…

``` r
paste(c("A","C","A"),collapse = "")
```

    [1] "ACA"

``` r
flag<-FALSE
if(flag)
{cat("Look at me! We are here")}else {
  cat("NOooooo!")
}
```

    NOooooo!

Let’s combine these two things into our new improved function:

``` r
generate_dna <- function(len,collapse=FALSE) {
  #multi-element nucleotide vector 
  s <- sample(x=c("A","C","G","T"),size=len , replace=TRUE ) 
  
if(collapse) {

  #make a single element vector
  s <-paste(s,collapse = "")
  cat("You picked TRUE!!!")
  
  
}
  return(s)
}
```

``` r
generate_dna(6,collapse=F)
```

    [1] "T" "A" "A" "T" "C" "A"

``` r
generate_dna(6,collapse = T)
```

    You picked TRUE!!!

    [1] "AGCAAA"

> **Q2C.**Finally, create a final version of your function that prints
> out a FASTA format sequence with an id line indicating the sequence
> length.

``` r
len<-9
paste(">length",len, sep="")
```

    [1] ">length9"

``` r
generate_dna <- function(len,fasta=FALSE) {
  #multi-element nucleotide vector 
  s <- sample(x=c("A","C","G","T"),size=len , replace=TRUE ) 
  
if(fasta) {
  id <- paste(">length",len, sep="")

  #make a single element vector
  s <- paste(s, collapse = "")
  
  ##Add a FASTA > id line 
  id <- paste(">length",len, sep="")
  s <- paste(id, s, sep="\n")
  cat(s)
}
  return(s)
}
```

``` r
x <- generate_dna(10,fasta=T)
```

    >length10
    GGGCTGGGGA

## A new generated protein function

> **Q3.**Write a function generate_protein() that returns a random
> peptide/protein sequence of a length specified by the user. For
> example generate_protein(6) might return “WQRTAG”

``` r
aa<-c("A", "R", "N", "D", "C", "E", "Q", "G", "H", "I", "L", "K", "M", "F", "P", "S",
"T", "W", "Y", "V")
```

``` r
aa<-c("A", "R", "N", "D", "C", "E", "Q", "G", "H", "I", "L", "K", "M", "F", "P", "S",
"T", "W", "Y", "V")
generate_protein <- function(len,fasta=FALSE)
  {
  #multi-element amino acid vector
  s <-sample(x=aa, size=len,replace=TRUE)
  if(fasta){
  #Make a single element vector 
    s<-paste(s, collapse = "")
  #add fasta id line 
  id <- paste(">length", len, sep="")
  s <- paste(id,s,"\n",sep="\n") 
  cat(s)
}
  return(s)
}
```

``` r
x <-generate_protein(6, fasta= T)
```

    >length6
    YWSADA

\##Generate random protein sequence of length 6 to 13 \>**Q4.**Adapt and
use your `generate_protein()` function to generate a series of random
protein sequences ranging from 6 to 13 amino acids in length (one
sequence per length). Take advantage of the base R function `for()` or
`sapply()` so that you do not have to call `generate_protein()` eight
times by hand. Be sure to format your results in FASTA format ready to
paste or upload as a query to NCBI BLASTp.

``` r
x<- generate_protein(6,fasta=T)
```

    >length6
    MLQVFN

``` r
x<- generate_protein(7,fasta=T)
```

    >length7
    LEMHSAS

``` r
x<- generate_protein(8,fasta=T)
```

    >length8
    MWICPKEK

``` r
x<- generate_protein(9,fasta=T)
```

    >length9
    SWAQHNEGD

``` r
x<- generate_protein(10,fasta=T)
```

    >length10
    MDIWQPYRQG

``` r
x<- generate_protein(11,fasta=T)
```

    >length11
    NCEEEMAQVNY

``` r
x<- generate_protein(12,fasta=T)
```

    >length12
    NNQANKITFGFF

``` r
x<- generate_protein(13,fasta=T)
```

    >length13
    SCPKKYRQDNMGW

We can do this with a `for()` loop:

``` r
for(i in 1:10){ cat(i,"\n")
  }
```

    1 
    2 
    3 
    4 
    5 
    6 
    7 
    8 
    9 
    10 

``` r
for(len in 6:13) {cat("length=",len,"\n")}
```

    length= 6 
    length= 7 
    length= 8 
    length= 9 
    length= 10 
    length= 11 
    length= 12 
    length= 13 

``` r
sapply(3:13, generate_protein, fasta=T)
```

    >length3
    QCM

    >length4
    ACLM

    >length5
    WWIQA

    >length6
    QAEFRH

    >length7
    TEGQWCA

    >length8
    FCAIRLNL

    >length9
    IEVWYNYIH

    >length10
    GVEITSVGFC

    >length11
    VYFCWKARAPI

    >length12
    GPVRNKWPHQDR

    >length13
    DFGFNDHMTYKYD

     [1] ">length3\nQCM\n\n"            ">length4\nACLM\n\n"          
     [3] ">length5\nWWIQA\n\n"          ">length6\nQAEFRH\n\n"        
     [5] ">length7\nTEGQWCA\n\n"        ">length8\nFCAIRLNL\n\n"      
     [7] ">length9\nIEVWYNYIH\n\n"      ">length10\nGVEITSVGFC\n\n"   
     [9] ">length11\nVYFCWKARAPI\n\n"   ">length12\nGPVRNKWPHQDR\n\n" 
    [11] ">length13\nDFGFNDHMTYKYD\n\n"

## BLASTp search against nr — are your peptides “unique in nature”?

> **Q5.**Take your FASTA-formatted peptides from Q4 and run them as a
> single BLASTp search against the Non-redundant protein sequences (nr)
> database at https://blast.ncbi.nlm.nih.gov/. For this question do not
> restrict the organism (leave the Organism field blank so that the full
> nr database is searched).

| Length | %COV | %ID   | Unique (Y/N) |
|--------|------|-------|--------------|
| 6      | 100  | 100   | N            |
| 7      | 100  | 100   | N            |
| 8      | 100  | 100   | N            |
| 9      | 89   | 100   | Y            |
| 10     | 80   | 100   | Y            |
| 11     | 82   | 100   | Y            |
| 12     | 92   | 72    | Y            |
| 13     | 92   | 71.43 | Y            |
|        |      |       |              |
|        |      |       |              |

> **Q5a.**a. At which sequence length do your randomly generated
> peptides start to look “unique in nature” (i.e. no 100% coverage +
> 100% identity hit)?

At sequence length 9 my pepetide sequnece begins to be unique in nature.
(cov%=89 and ID%=100)

> **Q5b.**Speculate why very short random peptides are almost always
> found in nr, while longer ones typically are not. Your answer should
> refer both to the size of the sequence space (20𝐿 for a peptide of
> length 𝐿) and to the size of the known protein universe

Short random peptides are almost always found in nr databases due to
retaining a small sequence space that is able to make less/know
combinations. While larger peptide sequences have a higher combination
probability, some that have not been discovered/ written yet.

> **Q6.**In 3–6 sentences total and using your Q5 data and the reasoning
> from Q5b, what do you think this minimum length is and why might it be
> a bad design choice for the immune system to present very short
> peptides?

I believe the minimum length for the immune system would consists of
8-11 letters. This is because having only 3 letters could lead improper
identification as such codons could be present in both virus and body’s
healthy organs, suggesting immune cell will be unable to distinguish
between the two. Leading your immune system to attack your own healthy
tissue. So by looking at longer sequences will ensure that the attack is
intentional.
