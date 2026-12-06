## Patch

A previous patch resulted in new CRAN errors.
This patch attempts to resolve them,
while also anticipating a change in behavior in {rms} (version 8.3-0)
brought to my attention by the maintainer.

## Checks and environments

* local OS X, R 4.5.2
  * `devtools::check()`
  * `devtools::check(env_vars = c('_R_CHECK_DEPENDS_ONLY_' = "true"))`
  * `devtools::check(manual = TRUE, remote = TRUE)`
* Win-Builder
  * `devtools::check_win_oldrelease()`
  * `devtools::check_win_release()`
  * `devtools::check_win_devel()`

## Check results

* Occasionally my computers could not verify the current time.

No ERRORs, WARNINGs, or other NOTEs obtained.
