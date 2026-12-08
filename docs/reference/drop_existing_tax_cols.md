# Single rule for new \`tax_table\` columns that already exist

Every function that adds columns to a \`tax_table\` goes through this
check: it stops when a new column already exists, unless \`overwrite =
TRUE\`, in which case the existing columns are dropped so that the new
ones replace them.

## Usage

``` r
drop_existing_tax_cols(
  physeq,
  new_cols,
  overwrite = FALSE,
  protected = NULL,
  call = parent.frame()
)
```

## Arguments

- physeq:

  A phyloseq object.

- new_cols:

  (character) Names of the columns about to be added.

- overwrite:

  (logical) Replace the existing columns instead of stopping.

- protected:

  (character) Columns that are never replaced (the \`taxonomic_rank\`
  used as join key).

- call:

  Environment used in the error message.

## Value

\`physeq\`, without the columns of \`new_cols\` when \`overwrite\` is
\`TRUE\`.

## Author

Adrien Taudiere
