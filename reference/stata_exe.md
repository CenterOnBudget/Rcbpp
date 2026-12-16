# Install the path to your Stata executable in your `.Renviron` file

**\[deprecated\]**

This function is deprecated as we no longer want to programmatically
modify the user's `.Renviron`. Instead, users may seamlessly edit
`.Renviron` with `usethis::edit_r_environ()`.

## Usage

``` r
stata_exe(path, install = FALSE, overwrite = FALSE)
```

## Arguments

- path:

  Path to your Stata executable

- install:

  Install the path in your `.Renviron` file for use in future sessions

- overwrite:

  Overwrite an existing STATA_EXE that you already have in your
  `.Renviron` file
