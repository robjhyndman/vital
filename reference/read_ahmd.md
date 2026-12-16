# Read Australian or Canadian regional mortality data and construct a `vital` object

`read_ahmd()` reads data for Australian states and territories from the
Australian Human Mortality Database (AHMD, <https://aushd.org>).
`read_chmd()` reads data for Canadian provinces and territories from the
Canadian Human Mortality Database (CHMD,
<https://www.prdh.umontreal.ca/BDLC/chmd/>). Both databases use the same
methodology and file format as the Human Mortality Database (HMD), and
neither requires a login. The results are like those from
[`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md),
except that the key variable is `Region` rather than `Country`.

## Usage

``` r
read_ahmd(region, variables = c("Deaths", "Exposures", "Population", "Mx"))

read_chmd(region, variables = c("Deaths", "Exposures", "Population", "Mx"))
```

## Arguments

- region:

  Vector of region names or codes, or `"all"` to read every region.

  For `read_ahmd()`, the regions are Australian Capital Territory
  (`"ACT"`), New South Wales (`"NSW"`), Northern Territory (`"NT"`),
  Queensland (`"QLD"`), South Australia (`"SA"`), Tasmania (`"TAS"`),
  Victoria (`"VIC"`) and Western Australia (`"WA"`).

  For `read_chmd()`, the regions are Canada (`"CAN"`), Newfoundland
  (`"NFL"`), Prince Edward Island (`"PEI"`), Nova Scotia (`"NSC"`), New
  Brunswick (`"NBR"`), Quebec (`"QUE"`), Ontario (`"ONT"`), Manitoba
  (`"MAN"`), Saskatchewan (`"SAS"`), Alberta (`"ALB"`), British Columbia
  (`"BCO"`), Northwest Territories (`"NWT"`) and Yukon (`"YUK"`). Note
  that `"all"` includes Canada as well as its provinces and territories.

- variables:

  Vector of variables to download: any of `"Deaths"`, `"Exposures"`,
  `"Population"`, `"Mx"` and `"Births"`. It is better to read births
  separately, as they are not age-specific and will otherwise be
  repeated for each age.

## Value

A `vital` object combining the downloaded data. The key variable
`Region` contains the names or codes as given in `region`, or the region
names when `region = "all"`.

## See also

[`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
for national data, and
[`read_hmd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hmd_files.md)
for reading files that have already been downloaded.

## Author

Rob J Hyndman

## Examples

``` r
if (FALSE) { # \dontrun{
victoria <- read_ahmd("Victoria")
australian_births <- read_ahmd("all", variables = "Births")
canada <- read_chmd(c("Ontario", "Quebec"))
} # }
```
