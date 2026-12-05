# class07
Alexis Rodriguez (TSN:200047717)

\##Background Today we will be explore some core machine learning
methods that are very popular in bioinformatics. These include
**clustering** and dimensionallity **reduction**

\##K-Means Clustering The main function of “base R” for k-means
clustering is called `kmeans()`

Before we go to deep, let’s make up “simple”data that we can cluster and
know if we are getting good results or not.

-the n argument tells you how many things you want:

``` r
rnorm(10)
```

     [1]  1.4219267  1.5057063  1.5023053  2.2382963  2.0992112  0.3373409
     [7] -0.4528172 -0.6347270 -0.1544263 -0.6089969

If you plot a histogram of these generated values from `rnorm()`, should
get a normal distribution centered at 0.

``` r
hist(rnorm(1000))
```

![](class07_files/figure-commonmark/unnamed-chunk-2-1.png)

Give me 30 points centered at -3 and a second set with a mean of +3

``` r
tmp<- c(rnorm(30,mean=-3),rnorm(30,mean=3))
#puts both distributions in one vector 

x <-cbind(x=tmp, y=rev(tmp))#combine everything in the vector into column
```

``` r
plot(x)
```

![](class07_files/figure-commonmark/unnamed-chunk-4-1.png)

Now try`kmeans()`on this input data `x`

``` r
k<-kmeans(x,centers=2)
k
```

    K-means clustering with 2 clusters of sizes 30, 30

    Cluster means:
              x         y
    1 -2.881764  3.271616
    2  3.271616 -2.881764

    Clustering vector:
     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

    Within cluster sum of squares by cluster:
    [1] 49.4784 49.4784
     (between_SS / total_SS =  92.0 %)

    Available components:

    [1] "cluster"      "centers"      "totss"        "withinss"     "tot.withinss"
    [6] "betweenss"    "size"         "iter"         "ifault"      

To get the results we can use k\$size ect. to acess each component
result:

> Q.How many points are in each cluster?

``` r
k$size
```

    [1] 30 30

> Q.What “component” of your results object details cluster membership?

``` r
k$cluster
```

     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

> Q.What “component” of your results object details cluster centers?

``` r
k$centers
```

              x         y
    1 -2.881764  3.271616
    2  3.271616 -2.881764

> Q.Make a ressult figure of our data with colored by cluster along with
> cluster centers?

``` r
plot(x,col=c(k$cluster))#color by cluster by making the membership into a vector 
points(k$centers,col="blue", pch=15)
```

![](class07_files/figure-commonmark/unnamed-chunk-9-1.png)

``` r
plot(x,col=k$cluster)
points(k$centers,col="blue",pch=15)
```

![](class07_files/figure-commonmark/unnamed-chunk-10-1.png)

> Q. Run kmean again and cluster into 4 clusters producing a result
> figure with points colored by cluster and showing the cluster centers?

``` r
k4<-kmeans(x,centers=4)
plot(x,col=c(k4$cluster))
points(k4$centers,col="blue",pch=15)
```

![](class07_files/figure-commonmark/unnamed-chunk-11-1.png)

The above plot of 4 clusters shows that you need to tell k-means the
number of clusters (ie. set `center=2`)

one approach is to try different values for centers and pick the best
one:

``` r
ans<-NULL

for(i in 1:10){
  #cat(i,"\n") 
  km<-kmeans(x,centers=i)
  ans<-c(ans,km$tot.withinss)
}
```

``` r
plot(ans, typ = "o",
     xlab = "Number of clusters",
     ylab = "Total Sum of Squares Distance")
```

![](class07_files/figure-commonmark/unnamed-chunk-13-1.png)

\##Hierarchical Clustering

The main function in “base” R for is called `hclust()`

This function does not take your “raw” data for clustering. You must
first build a “distance matrix” from your data and pass this as input
for `hclust()`

``` r
d<-dist(x)
hc<-hclust(d)
hc
```

    Call:
    hclust(d = d)

    Cluster method   : complete 
    Distance         : euclidean 
    Number of objects: 60 

``` r
plot(hc)
abline(h=8,col="red")
```

![](class07_files/figure-commonmark/unnamed-chunk-15-1.png)

once we have out `hclust`object (our “tree” or “cluster dendrogram) can
the tree to reveal the clustering pattern:

``` r
cutree(hc,h=8)
```

     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

You can use either `h=` or `k=` arguments to `cutree()`

``` r
cutree(hc,k=4)
```

     [1] 1 1 1 1 1 1 1 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 3 3 3 3 3 3 3 3
    [39] 3 3 3 3 3 3 3 3 3 3 3 3 3 3 4 3 3 3 3 3 3 3

> Q.Make a plot with input `x` with your clusters from `hclust` (i.e
> colored by cluster membership from cutting the tree)?

``` r
grps<-cutree(hc,h=8)
plot(x,col=grps)
```

![](class07_files/figure-commonmark/unnamed-chunk-18-1.png)

\##Principal Component Analysis

PCA is a dimensionality reduction method that is popular for reveling
patterns in complex dataset.

\##Analysis of UK food data

Let’s look at some data on eating habits of folks from the UK to see if
there are patterns and trends that have some regions being distinct from
others.

## Data import

The data is made available in CSV format so we can use `read.cvs()`:

``` r
x<-read.csv("https://tinyurl.com/UK-foods",row.names = 1)
```

> Q1. How many rows and columns are in your new data frame named x? What
> R functions could you use to answer this questions?

``` r
nrow(x)
```

    [1] 17

``` r
ncol(x)
```

    [1] 4

> Q2. Which approach to solving the ‘row-names problem’ mentioned above
> do you prefer and why? Is one approach more robust than another under
> certain circumstances?

``` r
url <- "https://tinyurl.com/UK-foods"
x <- read.csv(url, row.names=1)
head(x)
```

                   England Wales Scotland N.Ireland
    Cheese             105   103      103        66
    Carcass_meat       245   227      242       267
    Other_meat         685   803      750       586
    Fish               147   160      122        93
    Fats_and_oils      193   235      184       209
    Sugars             156   175      147       139

``` r
dim(x)
```

    [1] 17  4

``` r
x <- read.csv(url, row.names=1)
head(x)
```

                   England Wales Scotland N.Ireland
    Cheese             105   103      103        66
    Carcass_meat       245   227      242       267
    Other_meat         685   803      750       586
    Fish               147   160      122        93
    Fats_and_oils      193   235      184       209
    Sugars             156   175      147       139

The following code above makes the transition and manipulation of the
table easier through a short code.

some plots:

``` r
barplot(as.matrix(x), beside=T, col=rainbow(nrow(x)))
```

![](class07_files/figure-commonmark/unnamed-chunk-24-1.png)

> Q3: Changing what optional argument in the above barplot() function
> results in the following plot?

``` r
barplot(as.matrix(x), beside=F, col=rainbow(nrow(x)))
```

![](class07_files/figure-commonmark/unnamed-chunk-25-1.png)

> Q4: Changing what optional argument in the above ggplot() code results
> in a stacked barplot figure?

``` r
library(tidyr)             # Run each new session
library(ggplot2)
```

``` r
x_long <- x |> 
          tibble::rownames_to_column("Food") |> 
          pivot_longer(cols = -Food, 
                       names_to = "Country", 
                       values_to ="Consumption")

dim(x_long)
```

    [1] 68  3

``` r
head(x_long)
```

    # A tibble: 6 × 3
      Food            Country   Consumption
      <chr>           <chr>           <int>
    1 "Cheese"        England           105
    2 "Cheese"        Wales             103
    3 "Cheese"        Scotland          103
    4 "Cheese"        N.Ireland          66
    5 "Carcass_meat " England           245
    6 "Carcass_meat " Wales             227

``` r
library(ggplot2)
ggplot(x_long) +
  aes(x = Country, y = Consumption, fill = Food) +
  geom_col(position = "dodge") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-29-1.png)

``` r
ggplot(x_long) +
  aes(x = Country, y = Consumption, fill = Food) +
  geom_col(position = "stack") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-30-1.png)

\###Pairs plots and heatmaps

One plot that can be useful for relatively small dataset is a `pairs()`
plot:

> Q5: We can use the pairs() function to generate all pairwise plots for
> our countries. Can you make sense of the following code and resulting
> figure? What does it mean if a given point lies on the diagonal for a
> given plot?

``` r
pairs(x, col=rainbow(nrow(x)), pch=16)
```

![](class07_files/figure-commonmark/unnamed-chunk-31-1.png)

``` r
pheatmap<- 
library(pheatmap)

pheatmap( as.matrix(x) )
```

![](class07_files/figure-commonmark/unnamed-chunk-32-1.png)

> Q6. Based on the pairs and heatmap figures, which countries cluster
> together and what does this suggest about their food consumption
> patterns? Can you easily tell what the main differences between N.
> Ireland and the other countries of the UK in terms of this data-set?

Yes, the following chart does show how the other countries differ from
Ireland. There seems to be a few categories that differ - those that are
ranging within 800-1400.

> **Key_point**Even relatively small datasets can prove challenging to
> interpret

Given that it is quite difficult to make sense of even this relatively
small data set. Hopefully, we can clearly see that a powerful analytical
method is absolutely necessary if we wish to observe trends and patterns
in larger datasets.

\##PCA to the rescue! the main function in “base” R for PCA is called
`prcomp()` This function will require the transpose if our database

``` r
pca<-prcomp(t(x)) 
```

We can see how well or PCA results are doing in terms of the *variance
capture* form the original data in each PC.

``` r
summary(pca)
```

    Importance of components:
                                PC1      PC2      PC3       PC4
    Standard deviation     324.1502 212.7478 73.87622 2.921e-14
    Proportion of Variance   0.6744   0.2905  0.03503 0.000e+00
    Cumulative Proportion    0.6744   0.9650  1.00000 1.000e+00

I can see what is in the `pca` result object by:

``` r
attributes(pca)
```

    $names
    [1] "sdev"     "rotation" "center"   "scale"    "x"       

    $class
    [1] "prcomp"

Of these `pca$x` is our main result. We can use it to make a result
figure often called a PCA plot (or score-plot).

``` r
pca$x
```

                     PC1         PC2        PC3           PC4
    England   -144.99315   -2.532999 105.768945 -9.152022e-15
    Wales     -240.52915 -224.646925 -56.475555  5.560040e-13
    Scotland   -91.86934  286.081786 -44.415495 -6.638419e-13
    N.Ireland  477.39164  -58.901862  -4.877895  1.329771e-13

> Q7. Complete the code below to generate a plot of PC1 vs PC2. The
> second line adds text labels over the data points.

``` r
# Create a data frame for plotting
df <- as.data.frame(pca$x)
df$Country <- rownames(df)

# Plot PC1 vs PC2 with ggplot
ggplot(pca$x) +
  aes(x = PC1, y = PC2, label = rownames(pca$x)) +
  geom_point(size = 3) +
  geom_text(vjust = -0.5) +
  xlim(-270, 500) +
  xlab("PC1") +
  ylab("PC2") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-37-1.png)

> Q8. Customize your plot so that the colors of the country names match
> the colors in our UK and Ireland map and table at start of this
> document.

``` r
library(ggplot2)
ggplot(pca$x)+aes(PC1,PC2)+geom_point(col=c("orange","red","blue","darkgreen"))+geom_text(aes(label = rownames(pca$x)),vjust = -0.5)
```

![](class07_files/figure-commonmark/unnamed-chunk-38-1.png)

``` r
v <- round( pca$sdev^2/sum(pca$sdev^2) * 100 )
v
```

    [1] 67 29  4  0

``` r
z <- summary(pca)
z$importance
```

                                 PC1       PC2      PC3          PC4
    Standard deviation     324.15019 212.74780 73.87622 2.921348e-14
    Proportion of Variance   0.67444   0.29052  0.03503 0.000000e+00
    Cumulative Proportion    0.67444   0.96497  1.00000 1.000000e+00

``` r
variance_df <- data.frame(
  PC = factor(paste0("PC", 1:length(v)), levels = paste0("PC", 1:length(v))),
  Variance = v
)

ggplot(variance_df) +
  aes(x = PC, y = Variance) +
  geom_col(fill = "steelblue") +
  xlab("Principal Component") +
  ylab("Percent Variation") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 0))
```

![](class07_files/figure-commonmark/unnamed-chunk-41-1.png)

A “loading” plot can show us how the original dimensions/variables
contributes to our new PC axis. This is detailed in the \`p component of
our result object:

``` r
ggplot(pca$rotation)+
aes(PC1,row.names(pca$rotation))+
  geom_col()
```

![](class07_files/figure-commonmark/unnamed-chunk-42-1.png)

> Q9: Generate a similar ‘loadings plot’ for PC2. What two food groups
> feature prominantely and what does PC2 maninly tell us about?

``` r
ggplot(pca$rotation)+
aes(PC2,row.names(pca$rotation))+
  geom_col()
```

![](class07_files/figure-commonmark/unnamed-chunk-43-1.png)

The two main groups consist of “Fresh potatoes” and “Soft drink”. This
shows us that these are the main outliers with in the Irish country when
compared to other countries.

``` r
url2 <- "https://tinyurl.com/expression-CSV"
rna.data <- read.csv(url2, row.names=1)
head(rna.data)
```

           wt1 wt2  wt3  wt4 wt5 ko1 ko2 ko3 ko4 ko5
    gene1  439 458  408  429 420  90  88  86  90  93
    gene2  219 200  204  210 187 427 423 434 433 426
    gene3 1006 989 1030 1017 973 252 237 238 226 210
    gene4  783 792  829  856 760 849 856 835 885 894
    gene5  181 249  204  244 225 277 305 272 270 279
    gene6  460 502  491  491 493 612 594 577 618 638

> Q10: How many genes and samples are in this data set? How many PCs do
> you think it will take to have a useful overview of this data set (see
> below)?

``` r
pca <- prcomp(t(rna.data), scale=TRUE)


df <- as.data.frame(pca$x)
df$Sample <- rownames(df)


ggplot(df) +
  aes(x = PC1, y = PC2, label = Sample) +
  geom_point(size = 3) +
  geom_text(vjust = -0.5, size = 3) +
  xlab("PC1") +
  ylab("PC2") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-45-1.png)

``` r
summary(pca)
```

    Importance of components:
                              PC1    PC2     PC3     PC4     PC5     PC6     PC7
    Standard deviation     9.6237 1.5198 1.05787 1.05203 0.88062 0.82545 0.80111
    Proportion of Variance 0.9262 0.0231 0.01119 0.01107 0.00775 0.00681 0.00642
    Cumulative Proportion  0.9262 0.9493 0.96045 0.97152 0.97928 0.98609 0.99251
                               PC8     PC9    PC10
    Standard deviation     0.62065 0.60342 3.3e-15
    Proportion of Variance 0.00385 0.00364 0.0e+00
    Cumulative Proportion  0.99636 1.00000 1.0e+00

``` r
pca.var <- pca$sdev^2
pca.var.per <- round(pca.var/sum(pca.var)*100, 1)


scree_df <- data.frame(
  PC = factor(paste0("PC", 1:10), levels = paste0("PC", 1:10)),
  Variance = pca.var[1:10]
)

ggplot(scree_df) +
  aes(x = PC, y = Variance) +
  geom_col(fill = "steelblue") +
  ggtitle("Quick scree plot") +
  xlab("Principal Component") +
  ylab("Variance") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-47-1.png)

``` r
pca.var.per
```

     [1] 92.6  2.3  1.1  1.1  0.8  0.7  0.6  0.4  0.4  0.0

``` r
scree_pct_df <- data.frame(
  PC = factor(paste0("PC", 1:10), levels = paste0("PC", 1:10)),
  PercentVariation = pca.var.per[1:10]
)

ggplot(scree_pct_df) +
  aes(x = PC, y = PercentVariation) +
  geom_col(fill = "steelblue") +
  ggtitle("Scree Plot") +
  xlab("Principal Component") +
  ylab("Percent Variation") +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-49-1.png)

``` r
colvec <- colnames(rna.data)
colvec[grep("wt", colvec)] <- "red"
colvec[grep("ko", colvec)] <- "blue"

df$condition <- substr(df$Sample, 1, 2)
df$color <- colvec

ggplot(df) +
  aes(x = PC1, y = PC2, color = color, label = Sample) +
  geom_point(size = 3) +
  geom_text(vjust = -0.5, hjust = 0.5, show.legend = FALSE) +
  scale_color_identity() +
  xlab(paste0("PC1 (", pca.var.per[1], "%)")) +
  ylab(paste0("PC2 (", pca.var.per[2], "%)")) +
  theme_bw()
```

![](class07_files/figure-commonmark/unnamed-chunk-50-1.png)
