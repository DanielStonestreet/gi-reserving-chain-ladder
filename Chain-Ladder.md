Chain Ladder Reserving: Taylor & Ashe Triangle
================
Daniel Stonestreet
2026-12-04

Reserving means using models to estimate how much an insurer will still
have to pay on accidents that have already occurred.

The chain ladder method is a standard way of estimating the reserve.

In this project I use the Taylor & Ashe Triangle (1983). This is a 10 x
10 cumulative triangle of claims data. It is the standard benchmark
dataset for testing reserving methods.

This project builds the chain ladder from first principles and
reconciles it with the ChainLadder package. Then it takes a more
detailed look at comparing averaging methods.

## Data

``` r
library(ChainLadder)

tri <- GenIns     #The Taylor & Ashe triangle
tri
```

          dev
    origin      1       2       3       4       5       6       7       8       9      10
        1  357848 1124788 1735330 2218270 2745596 3319994 3466336 3606286 3833515 3901463
        2  352118 1236139 2170033 3353322 3799067 4120063 4647867 4914039 5339085      NA
        3  290507 1292306 2218525 3235179 3985995 4132918 4628910 4909315      NA      NA
        4  310608 1418858 2195047 3757447 4029929 4381982 4588268      NA      NA      NA
        5  443160 1136350 2128333 2897821 3402672 3873311      NA      NA      NA      NA
        6  396132 1333217 2180715 2985752 3691712      NA      NA      NA      NA      NA
        7  440832 1288463 2419861 3483130      NA      NA      NA      NA      NA      NA
        8  359480 1421128 2864498      NA      NA      NA      NA      NA      NA      NA
        9  376686 1363294      NA      NA      NA      NA      NA      NA      NA      NA
        10 344014      NA      NA      NA      NA      NA      NA      NA      NA      NA

## Age-to-age factors

``` r
rows <- !is.na(tri[,2])
num <- sum(tri[rows, 2])
den <- sum(tri[rows, 1])
f1 <- num/den
rows <- !is.na(tri[,3])
num <- sum(tri[rows, 3])
den <- sum(tri[rows, 2])
f2 <- num/den

# We can simplify this process with a loop

f <- numeric(9)  # 9 empty slots to store the factors
for(i in 1:9) {
  rows <- !is.na(tri[,i+1])
  num <- sum(tri[rows, i+1])
  den <- sum(tri[rows, i])
  f[i] <- num/den
}
f
```

    [1] 3.490607 1.747333 1.457413 1.173852 1.103824 1.086269 1.053874 1.076555 1.017725

The factors fall towards 1 across development years. This reflects most
of the cost coming earlier on, closer to when the accident occurs. This
is consistent with long-tailed business.

Factor 8 (1.076555) is higher than factor 7 (1.053874). The pattern
isn’t perfectly smooth. These later factors are based on fewer accident
years so are less reliable.

## Cumulative development factors (CDFs)

``` r
# f stores all the factors from 1 to 9. Multiplying these factors gets the CDF.

# For accident year 10 CDF we multiply all the factors
prod(f)
```

    [1] 14.44658

``` r
# For accident year 9 CDF we exclude factor 1
prod(f[2:9])
```

    [1] 4.138701

``` r
# We can simplify this process with a loop
cdf <- rep(1, 10)   # Makes cdf a vector full of 1s rather than 0s to avoid the NA issue with year 1
for (i in 2:10) {
  cdf[i] <- prod(f[(11-i):9])
}
cdf
```

     [1]  1.000000  1.017725  1.095637  1.154664  1.254276  1.384499  1.625196  2.368582  4.138701 14.446577

## Ultimates and Reserves

``` r
# First need to define a vector of the paid to date amounts for each accident year.
paid <- numeric(10)
for (i in 1:10) {
  paid[i] <- tri[i,(11-i)]
}
paid
```

     [1] 3901463 5339085 4909315 4588268 3873311 3691712 3483130 2864498 1363294  344014

``` r
# Ultimate = paid to date x CDF
ult <- paid*cdf
ult
```

     [1] 3901463 5433719 5378826 5297906 4858200 5111171 5660771 6784799 5642266 4969825

``` r
# Reserve = Ultimate - Paid to date
res <- ult - paid
res
```

     [1]       0.00   94633.81  469511.29  709637.82  984888.64 1419459.46 2177640.62 3920301.01 4278972.26 4625810.69

``` r
# Total reserve
sum(res)
```

    [1] 18680856

## Comparing these results with those in the ChainLadder package

Using the Mack model (1993)

``` r
mack <- MackChainLadder(tri)
mack
```

    MackChainLadder(Triangle = tri)

          Latest Dev.To.Date  Ultimate      IBNR  Mack.S.E CV(IBNR)
    1  3,901,463      1.0000 3,901,463         0         0      NaN
    2  5,339,085      0.9826 5,433,719    94,634    71,835    0.759
    3  4,909,315      0.9127 5,378,826   469,511   119,474    0.254
    4  4,588,268      0.8661 5,297,906   709,638   131,573    0.185
    5  3,873,311      0.7973 4,858,200   984,889   260,530    0.265
    6  3,691,712      0.7223 5,111,171 1,419,459   410,407    0.289
    7  3,483,130      0.6153 5,660,771 2,177,641   557,796    0.256
    8  2,864,498      0.4222 6,784,799 3,920,301   874,882    0.223
    9  1,363,294      0.2416 5,642,266 4,278,972   970,960    0.227
    10   344,014      0.0692 4,969,825 4,625,811 1,362,981    0.295

                     Totals
    Latest:   34,358,090.00
    Dev:               0.65
    Ultimate: 53,038,945.61
    IBNR:     18,680,855.61
    Mack.S.E   2,441,364.13
    CV(IBNR):          0.13

This shows the total IBNR (Incurred But Not Reported) figure as
18,680,855.61, which matches the value I found for the total reserve.

To find the exact difference I will run

``` r
sum(res) - sum(mack$FullTriangle[,10]-paid)   # My total reserve - Mack total IBNR 
```

    [1] -1.117587e-08

This result of -1.12 x 10<sup>-8</sup> is just floating-point rounding
so my calculation from first principles using the Taylor & Ashe triangle
data reconciles.

## Simple-average vs volume-weighted

The factors I have calculated are volume weighted meaning bigger
accident years have more influence.

I will now calculate the simple-average factors which come from finding
the ratio of each accident year and averaging them.

``` r
f_sa <- numeric(9)
for (i in 1:9) {
  rows <- !is.na(tri[,i+1])
  ratios <- tri[rows,(i+1)]/tri[rows,i]
  f_sa[i] <- mean(ratios)
}
f_sa
```

    [1] 3.566143 1.745557 1.451961 1.180984 1.111247 1.084818 1.052739 1.074753 1.017725

Comparing these side by side with the volume-weighted factors we get

| development | volume_weighted | simple_average | difference |
|:------------|----------------:|---------------:|-----------:|
| 1-2         |          3.4906 |         3.5661 |     0.0755 |
| 2-3         |          1.7473 |         1.7456 |    -0.0018 |
| 3-4         |          1.4574 |         1.4520 |    -0.0055 |
| 4-5         |          1.1739 |         1.1810 |     0.0071 |
| 5-6         |          1.1038 |         1.1112 |     0.0074 |
| 6-7         |          1.0863 |         1.0848 |    -0.0015 |
| 7-8         |          1.0539 |         1.0527 |    -0.0011 |
| 8-9         |          1.0766 |         1.0748 |    -0.0018 |
| 9-10        |          1.0177 |         1.0177 |     0.0000 |

The first factor is the one with the largest difference between the two
types of factors. This is because factor 1 corresponds to the earliest,
most volatile stage of development when individual years’ ratios swing
significantly. Therefore the type of average you take will matter more.

Factor 9 is identical using both averages as only accident year 1 has
data for development year 10. With one value, the simple-average and
volume-weighted average are calculated the same way.

I will now find the ultimate and reserve using the simple-average
factors.

``` r
cdf_sa <- rep(1, 10)   # Makes cdf_sa a vector full of 1s rather than 0s to avoid the NA issue with year 1
for (i in 2:10) {
  cdf_sa[i] <- prod(f_sa[(11-i):9])
}
# Ultimate = paid to date x CDF
ult_sa <- paid*cdf_sa
# Reserve = Ultimate - Paid to date
res_sa <- ult_sa - paid
# Total reserve
sum(res_sa)
```

    [1] 18883073

The simple-average total reserve is 18,883,073.

``` r
sum(res_sa) - sum(res)                 # raw difference
```

    [1] 202217.7

``` r
(sum(res_sa) - sum(res)) / sum(res)    # as a proportion
```

    [1] 0.01082486

The simple average gives a higher reserve but the difference is
relatively small compared to the total at a proportion of ~ 1%, about
202,000.

The table below shows the reserves from the different averages

| accident_year | volume_weighted | simple_average | difference |
|--------------:|----------------:|---------------:|-----------:|
|             1 |               0 |              0 |          0 |
|             2 |          94,634 |         94,634 |          0 |
|             3 |         469,511 |        460,506 |     -9,006 |
|             4 |         709,638 |        695,072 |    -14,566 |
|             5 |         984,889 |        965,057 |    -19,831 |
|             6 |       1,419,459 |      1,432,828 |     13,369 |
|             7 |       2,177,641 |      2,226,931 |     49,290 |
|             8 |       3,920,301 |      3,953,776 |     33,475 |
|             9 |       4,278,972 |      4,301,047 |     22,075 |
|            10 |       4,625,811 |      4,753,222 |    127,411 |

Accident year 10 (the latest accident year) contributes most of the
difference. This is because accident year 10 is the only one that uses
factor 1 and as shown earlier, factor 1 is the factor with the largest
difference between simple-average and volume-weighted average. Because
year 10’s CDF is about 14, any change in factor 1 will be magnified
significantly in its ultimate.

Some accident years (3-5) show slightly lower reserves using simple
average which partially offsets the overall increase.

## Conclusion

Comparing the two types of averages for the factors, volume-weighted is
the standard approach but it means accident years with a higher volume
have more influence. Simple average stops one huge year from dominating
but it means every year counts just as much so this would include small
years with higher noise.

However, the result was only different by about 1% so for this triangle
the reserve is not very sensitive to the method of averaging.
Furthermore, the Mack model gives a standard error of about 2.44 million
on the total reserve. The 202,000 difference from different averaging
methods is less than a tenth of that, so the choice of method is small
compared with the uncertainty in the estimate.

I would use the volume-weighted factors as they are the standard
approach and give more weight to years with more data.
