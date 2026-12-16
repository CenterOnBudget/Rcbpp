# Run a Stata .do file in batch mode

`do_stata()` calls Stata to run a specified `.do` file in [batch
mode](https://www.stata.com/support/faqs/windows/batch-mode/).

## Usage

``` r
do_stata(file, wd = NULL, stata_exe = NULL)
```

## Arguments

- file:

  Path to a Stata `.do` file.

- wd:

  Working directory in which to run the `.do` file. Defaults to the
  current working directory.

- stata_exe:

  Path to your Stata executable. If `NULL`, the default, the STATA_EXE
  environment variable is used.

## Value

Path to the Stata `.do` file, invisibly.

## Details

### Specifying the Stata executable

`do_stata()` needs to know the location of your Stata executable. To
avoid supplying the path to every time, add a STATA_EXE environment
variable to your `.Renviron` file. For example,
`STATA_EXE='C:/Program Files/Stata18/StataMP-64.exe'`. (Tip: open your
`.Renviron` with `usethis::edit_r_environ()`.)

### Log file and Stata errors

Running a `.do` file in batch mode will create a `.log` file in the same
working directory in which the `.do` file ran. This is a feature of
Stata batch mode and cannot be disabled.

`do_stata()` will **not** throw an error if the `.do` file code errors
out in Stata. Stata output and any error messages can be found in the
`.log` file.

## Examples

``` r
if (FALSE) {
# Specify the Stata executable
do_stata("script.do", stata_exe = "C:/Program Files/Stata18/StataMP-64.exe")

# After storing the Stata executable in `.Renviron`
do_stata("script.do")
}
```
