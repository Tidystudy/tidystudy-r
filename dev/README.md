# Development

Each step starts with a failing test. The tests read the test vectors of the specification, and `tests/testthat/vectors/` holds a copy of them. The file `SOURCE` in that folder names the commit of the specification and the hash of each file, so a test fails if a copied file changes.

The test vectors are generated in Python (`spec/tools/make_vectors.py`), and the package shares no code with that script. The planned verifier in Python will also share only the test vectors ([ADR-0005](https://github.com/Tidystudy/handbook/blob/main/adr/0005-separate-python-verifier.md)).

Functions check their arguments and their results, as the [coding practices](https://github.com/Tidystudy/handbook/blob/main/development/coding-practices.md) describe. Decisions are recorded as ADRs in the [handbook](https://github.com/Tidystudy/handbook).

## Tests

The tests are in `tests/testthat/`:

| File | What it tests |
|---|---|
| `test-leaf.R` | The hash of one value matches the test vectors. Wrong random values, kinds and texts are refused. |
| `test-tree.R` | The root hash of the Merkle tree matches the test vectors. |
| `test-order.R` | Cells sort by case, then by variable, in the same order whatever the locale (tested for C and en_US.UTF-8). |
| `test-record.R` | A fetch adds only new and changed cells. A withdrawal deletes the answers of its case and keeps the hashes. Input that breaks a rule stops with an error. |
| `test-part.R` | The check of a part gives the result the test vectors expect. Any changed bit, text or kind makes a part not valid. |
| `test-random.R` | Random values have the right length, differ each time and leave R's own random numbers unchanged. |
| `test-vectors-unchanged.R` | The copy of the test vectors matches the hashes in `vectors/SOURCE`. |

## Update the test vectors

Copy the test vectors from a checkout of `spec`:

```sh
Rscript dev/update-vectors.R <path to a checkout of spec> <commit of spec>
```

Then run the tests, and commit the new vectors together with the code that needs them.

## Continuous integration

A workflow runs `R CMD check` on Linux with the current release of R for every push to `main` and every pull request, except when only Markdown files change. Other platforms will follow once the package has functions for users.

