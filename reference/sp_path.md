# Create a path within synced SharePoint and OneDrive directories

Each of these functions constructs a path within synced OneDrive or
SharePoint directories.

- `od_path()` constructs a path to the user's OneDrive directory.

- `sp_path()` constructs a path to the user's SharePoint directory.

- `sp_data_path()` is used to construct paths to datasets library
  folders within the user's SharePoint directory. For example,
  `sp_data_path("ACS", "2023")` is equivalent to
  `sp_path("Datasets - ACS", "2023")`

## Usage

``` r
sp_path(...)

sp_data_path(...)

od_path(...)
```

## Arguments

- ...:

  Additional paths appended to the directory by
  [`fs::path()`](https://fs.r-lib.org/reference/path.html).

## Value

A character vector of paths.

## Examples

``` r
if (FALSE) {
od_path("my_folder", "my_file.csv")
sp_path()
sp_data_path("CPS-BASIC", "2023", paste0(tolower(month.abb), "23pub.dta"))
}
```
