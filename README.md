# Integration tests

These tests check the seams between nine R packages: the places where one reads what another makes. Each package's own tests run against the CRAN releases of the others. These run the `main` branches together. DesignLibrary has no seam test of its own: its tests build designs with the other packages, and `suites.R` runs them.

| Seam | What crosses it | Test file |
|---|---|---|
| randomizr to estimatr | `horvitz_thompson()` reads a declaration's class, probabilities, blocks, and clusters | `test-randomizr-estimatr.R` |
| randomizr to ri2 | `conduct_ri()` reads the list of assignments and their probabilities | `test-randomizr-ri2.R` |
| estimatr to ri2 | `conduct_ri()` refits estimators for studentized, adjusted, and F-statistics, and in test functions | `test-estimatr-ri2.R` |
| randomizr and estimatr to estimatrTools | `wild_bootstrap()` reads a declaration and refits an estimator; `prep_dis()` feeds one | `test-estimatrTools.R` |
| randomizr and estimatr to excheckr | `check_balance()` reads a declaration or a fit's F-statistic | `test-excheckr.R` |
| estimatr to metaprep | `prep_fit()` matches `tidy()` rows to `vcov()` entries by name | `test-metaprep.R` |
| fabricatr, randomizr, and estimatr to DeclareDesign | the whole chain, from model to diagnosis | `test-chain.R` |

## Running them

```sh
bash install.sh                        # main of every package, into library/
Rscript --vanilla run.R library        # the seams, about 10 seconds
Rscript --vanilla suites.R library     # each package's own tests, about two minutes
```

To test a branch before merging it, name its checkout. The committed `HEAD` takes the place of that package's `main`:

```sh
bash install.sh ~/git_projects/ri2
```

The workflow does the same every Monday and on request, on the released R and, for the seams alone, on R-devel. Pushes and pull requests run on the released R only.

A package runs these tests on its own pull requests by calling the workflow. Its checkout takes the place of its `main`:

```yaml
on: pull_request

permissions: read-all

jobs:
  integration:
    uses: DeclareDesign/integration_tests/.github/workflows/integration.yaml@main
```

A pull request that changes what a seam test expects fails here until both changes are on `main`. Check the pair locally, then merge them together.

## How a test knows the right answer

`tests/helper-designs.R` holds small designs of every class randomizr can declare. Each comes with a list of every assignment it can make and the probability of each, written without randomizr. The tests compute the estimate, variance, or p-value from that list and compare it with the package's answer at every assignment. If two packages share a mistake, comparing them with each other shows nothing, so no test does only that.

A package may also refuse a design, and then the test expects the refusal. `conduct_ri()` does not take a balanced declaration, for example.

## Adding to them

- **A new kind of declaration in randomizr** needs an entry in `helper-designs.R`. Every function that reads declarations is then tested on it.
- **A new function that reads another package's output** needs a test at that seam.
- **A bug inside one package** belongs in that package's tests, not here.

Before trusting a new test, run it on a version with the bug and see it fail.
