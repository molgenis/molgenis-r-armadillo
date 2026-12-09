# Changelog

## MolgenisArmadillo 3.0.1

CRAN release: 2026-11-23

Fix: version ‘dev’ is now a valid Armadillo version for the subset
function. Fix: the subset version check now works when the version is
prefixed with ‘v’ or suffixed with ‘-SNAPSHOT’.

## MolgenisArmadillo 3.0.0

CRAN release: 2026-03-26

Defunct: armadllo.get_token is defunct, from now on use
armadillo.get_credentials Fix: return error message if attemping to log
in without admin rights (previously failed silently)

## MolgenisArmadillo 2.9.2

Test fix: updated mocking in tests to use `with_mocked_bindings`

## MolgenisArmadillo 2.9.1

CRAN release: 2025-06-13

Bug Fix: subset now works correctly when variables to subset are
specified via the argument `target_vars` rather than by `subset_def`.

## MolgenisArmadillo 2.9.0

CRAN release: 2025-02-28

Bug Fix: subset now returns a warning rather than an error if some
target variables are not available.

## MolgenisArmadillo 2.1.1

## MolgenisArmadillo 2.1.0

## MolgenisArmadillo 2.0.1

## MolgenisArmadillo 2.0.0

CRAN release: 2023-02-23

## MolgenisArmadillo 1.1.3

CRAN release: 2022-04-01

## MolgenisArmadillo 1.1.2

## MolgenisArmadillo 1.1.1

## MolgenisArmadillo 1.1.0

### Features

#### Developer tools

- Install packages
- Whitelist packages \## Chores
- Make Mariska Slofstra maintainer

## MolgenisArmadillo 1.0.3

CRAN release: 2021-10-12

## MolgenisArmadillo 1.0.2

## MolgenisArmadillo 1.0.1

CRAN release: 2021-02-08

- Do not use arrow in unit tests

## MolgenisArmadillo 1.0.0

CRAN release: 2021-02-04

- Release to CRAN
- Loaded objects no longer are put into the parent environment but
  returned from their function instead.
