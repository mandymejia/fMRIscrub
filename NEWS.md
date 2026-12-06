# 0.15.1

* `DVARS()`: fix the sign of the ZD z-score so that it matches Afyouni and
  Nichols's code (`NDVARS_X2 = -norminv(Pval)` in `DVARSCalc.m` of
  github.com/asoroosh/DVARS). ZD was `qnorm(1 - pchisq(X, v))`, which falls as
  DVARS rises. It was positive only where `pchisq(X, v) >= 0.99999`, through
  the overflow approximation. So the ZD half of the dual cutoff acted as
  "upper-tail p <= 1e-5" whatever the cutoff. ZD is now `-qnorm(p)` for
  the upper-tail p-value `p`, and rises with DVARS. The normal approximation
  `(X - v)/sqrt(2v)` is used only where that is infinite, as in their code.
* `DVARS()`: the default `cutoff_ZD` is now `qnorm(1 - .05/(T-1))`
  (Bonferroni over the `T-1` DVARS values, as in Afyouni and Nichols), not
  `qnorm(1 - .05/T)`.
* `DVARS()`: the robust SD of DVARS^2 (`sd_hIQR()`) now uses MATLAB's
  quantile definition (`quantile(type=5)`), as in `DVARSCalc.m`, instead of
  R's default (`type=7`). This changes ZD slightly.
* Flags from `DVARS()` change: more volumes now pass the ZD half of the dual
  cutoff. `D`, `DVARS` and `DPD` are unchanged.

# 0.15.0

* Robust outlier detection methods have been moved to the `rrobot` R package. 
* `TR_for_resp_filt` argument to modified FD added

# 0.13.0

* Robust outlier detection methods: `robdist.R` and `SHASH.R`

# 0.12.1

* Use `fMRItools` where possible and remove duplicated functions from here.
* Remove AppVeyor
* Remove fusedPCA (glmgen is not on CRAN, and C++ has some problems)

# 0.8.0

* Renamed `clever` to `projection scrubbing`
* Renamed `PCATF` to `fusedPCA`
* Update documentation
* Some other interface changes
* Remove robust distance-related stuff (for now)

# 0.7.0

* Renamed the package from `clever` to `fMRIscrub`
* Fix outdated documentation