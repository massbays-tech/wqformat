# Rename parameters

\`update_param()\` converts parameters in target column to new format.

## Usage

``` r
update_param(.data, col_name, in_format, out_format, case_sensitive = FALSE)
```

## Arguments

- .data:

  Dataframe

- col_name:

  String. Column name.

- in_format, out_format:

  String. Desired input and output formats. Not case sensitive. Accepted
  formats: WQX, MassWateR, wqdashboard, RI_DEM, RI_WW, MA_BRC, ME_DEP,
  ME_FOCB.

- case_sensitive:

  Boolean. If \`TRUE\`, \`old_varname\` is case sensitive. Default
  \`FALSE\`.

## Value

Dataframe with updated parameters in target column

## See also

\[update_var\], \[update_unit\]
