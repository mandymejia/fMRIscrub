# 0.16.0

* `DVARS()`: new argument `mask`, to choose the voxels of 4D (NIFTI) data: a
  3D array, NIFTI object or NIFTI file. It is passed to
  `fMRItools::as.matrix_ifti()`, so `fMRItools (>= 0.11.0)` is required. 4D arrays, NIFTI objects and files,
  and `"xifti"` objects were already accepted, through
  `fMRItools::as.matrix_ifti()`, which uses the voxels which are not always
  zero or missing. The documentation now says so more clearly.
* `DVARS()`: warns if `X` has at least as many rows (timepoints) as columns
  (voxels or vertices), since it may be voxels by timepoints by mistake.

# 0.15.2

Changes to results:

* `pscrub()`: with the PCA projection, if no PC has high kurtosis, nothing is
  flagged: leverage is zero and the cutoff is `NA`. This is what the ICA 
  projection, and PCA with component detrending, already did. Before, PCA 
  without component detrending used the PC with the highest kurtosis, and so
  flagged volumes in data without high-kurtosis PCs.
* `pscrub()`: columns with a median absolute deviation of zero are masked out
  with a warning (`mask` value -2), instead of causing an error.
* `pscrub()`: if PESEL estimates no components, two are used, as when it 
  estimates one.
* `pscrub()`: the sign of a PC may differ from before. Leverage and flags are
  not affected.
* `DVARS()`: `cutoff_DPD=NULL` and/or `cutoff_ZD=NULL` now work. With one 
  `NULL`, `outlier_flag` was the numeric measure rather than flags.
* `DVARS()`: stops if `normalize=TRUE` and the data are already centered, 
  instead of returning meaningless `D` and `DVARS`. Stops if there are missing
  values.
* `leverage()`: `are_norm=TRUE` returned one value per component instead of 
  one per observation.
* `summary()` of a result now returns a summary object, and `print()` prints
  it as text. Before, both drew the plot (`print()` drew it twice). Use 
  `plot()` for the plot.

Other fixes:

* `pscrub()`, `rob_stabilize()`: the state of the caller's random number 
  generator is restored after a seed is set. Before, calling `pscrub()` reset 
  the caller's stream of random numbers.
* `pscrub()`: `seed` now covers the simulation of the kurtosis cutoff too 
  (new `seed` argument to `high_kurtosis()`).
* `pscrub()`: `cutoff` does not have to be a whole number. `kurt_quantile` 
  must be at least 0 and less than 1.
* `pscrub()`: the warning about a missing intercept in `nuisance` is given if 
  any column is not centered, rather than only if none is.
* `FD()`: arguments are validated, with informative errors: invalid units, a 
  TR too long for the respiratory filter, `lag`, and `detrend=0`.
* `flags2spikes()`: no warnings when nothing is flagged; logical flags must 
  have length `n_time`.
* `plot()`: `main` and `sub` no longer error, and `ylab` is no longer ignored.
  The legend is shown by default if two measures are plotted (`DVARS`).
* `artifact_images()`: removed `use_dt`, which had no effect.
* `rob_stabilize()` always returns a plain vector.
* `high_kurtosis()` stops if the components have fewer than five observations.
* `flags_to_nuis_spikes()`, `scrub()` and `scrub_xifti()` give a standard 
  deprecation warning.
* (Internal) `pscrub_multi()`: a separate ICA is computed for each number of 
  components, returned as `ICA` and `ICA2`; `measure_info` follows the order 
  of `projection`; and `plot()` dispatches for its results.

Speed and memory:

* `pscrub()`: PESEL is computed in the package (about 5 times faster; same 
  result as `pesel`, which is now only suggested); the PCA uses `eigen()` on 
  the T x T cross-product; with `get_dirs=TRUE` the directions are computed 
  for the PCs which are kept, without the SVD of the whole data matrix (about
  4 times faster); the check for missing values is about 30 times faster; 
  centering and scaling are done in blocks of columns; with `full_PCA`, only 
  the PCs which can be used are detrended.
* `DVARS()`: computed in blocks of columns (about 4 times faster, and no 
  full-size copies of the data).
* `leverage()`: does not form the n x n hat matrix.
* `high_kurtosis()`: the simulation uses `rnorm()`; `MASS` is no longer 
  imported.

Documentation: corrected to match the code (return values, `mask` values, 
classes, units of the FD cutoff), and stale references removed. aCompCor, 
detrending and nuisance regression are in `fMRItools`.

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