# Flexible file import based on extension

Flexible file import based on extension

## Usage

``` r
read_input(file, consider.na = c("NA", "\"\"", ""), sheet = 1, ...)
```

## Arguments

- file:

  file name

- consider.na:

  character vector of strings to consider as NAs

- sheet:

  sheet number

- ...:

  magic dots to allow overflow. Ignored for now.

## Value

tibble

## Examples

``` r
read_input("https://raw.githubusercontent.com/agdamsbo/cognitive.index.lookup/main/data/sample.csv")
#>    V1 V2  V3  V4  V5  V6  V7  V8
#> 1  id ab age imm vis ver att del
#> 2   1  1  74  38  35  30  29  35
#> 3   1  2  69  36  36  21  27  37
#> 4   2  1  63  32  31  26  34  38
#> 5   2  2  64  37  34  26  36  46
#> 6   3  1  69  39  33  31  47  29
#> 7   3  2  70  40  36  31  46  25
#> 8   4  1  79  44  37  20  37  36
#> 9   4  2  81  35  36  31  37  40
#> 10  5  1  77  35  26  17  20  36
#> 11  5  2  80  29  34  18  23  36
#> 12  6  1  67  47  38  29  52  40
#> 13  6  2  70  49  35  30  52  50
#> 14  7  1  69  37  36  21  28  38
#> 15  7  2  74  27  32  16  28  27
#> 16  8  1  67  26  31  24  42  38
#> 17  8  2  63  25  33  21  42  38
#> 18  9  1  73  34  31  27  40  34
#> 19  9  2  70  35  31  32  36  42
#> 20 10  1  59  43  35  29  46  38
#> 21 10  2  63  49  37  36  39  39
#> 22 11  1  62  45  37  30  54  40
#> 23 11  2  66  41  39  41  42  37
#> 24 12  1  80  47  34  32  49  42
#> 25 12  2  76  45  28  27  41  46
#> 26 13  1  69  17  30  17  23  27
#> 27 13  2  71   8  29  16  10  15
#> 28 14  1  71  42  37  26  33  41
#> 29 14  2  75  33  37  27  34  40
```
