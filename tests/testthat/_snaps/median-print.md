# `median_print()` shows the two extreme arrangements of `NA`s

    Code
      median_print(c(0, 1, 1, 1, NA))
    Output
                         +-----+
      NAs lowest:  NA  0 |  1  |  1  1
      NAs highest:  0  1 |  1  |  1 NA
                         +-----+
      Median: 1
      Missing values: 1 (1 tolerable)
    Code
      median_print(c(7, 7, 8, 9, NA, NA))
    Output
                         +--------+
      NAs lowest:  NA NA |  7  7  |  8  9
      NAs highest:  7  7 |  8  9  | NA NA
                         +--------+
      Median: unknown, between 7 and 8.5
      Missing values: 2 (0 tolerable)
    Code
      median_print(c(1, 1, 1, 1, NA, NA, NA, NA))
    Output
                            +--------+
      NAs lowest:  NA NA NA | NA  1  |  1  1  1
      NAs highest:  1  1  1 |  1 NA  | NA NA NA
                            +--------+
      Median: unknown and unbounded
      Missing values: 4 (3 tolerable)
    Code
      median_print(c(iris$Sepal.Length, NA, NA, NA))
    Output
                                           +-----+
      NAs lowest:  ... 5.7 5.7 5.7 5.7 5.7 | 5.8 | 5.8 5.8 5.8 5.8 5.8 ...
      NAs highest: ... 5.7 5.7 5.8 5.8 5.8 | 5.8 | 5.8 5.8 5.8 5.9 5.9 ...
                                           +-----+
      Median: 5.8
      Missing values: 3 (3 tolerable)
    Code
      median_print(c("apple", "kiwi", "kiwi", NA), even = "low")
    Output
                         +-------------+
      NAs lowest:     NA | apple  kiwi |  kiwi
      NAs highest: apple |  kiwi  kiwi |    NA
                         +-------------+
      Median: unknown, between apple and kiwi
      Missing values: 1 (0 tolerable)
    Code
      median_print(c(NA, NA))
    Output
                    +-------+
      NAs lowest:   | NA NA |
      NAs highest:  | NA NA |
                    +-------+
      Median: unknown and unbounded
      Missing values: 2 (0 tolerable)
    Code
      median_print(numeric(0))
    Output
      Empty vector: there is no median.

