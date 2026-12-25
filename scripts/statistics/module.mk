FCN_FILE_DIRS += %reldir%

%canon_reldir%_FCN_FILES = \
  %reldir%/.oct-config \
  %reldir%/bounds.m \
  %reldir%/center.m \
  %reldir%/corr.m \
  %reldir%/corrcoef.m \
  %reldir%/corrcov.m \
  %reldir%/cov.m \
  %reldir%/discrete_cdf.m \
  %reldir%/discrete_inv.m \
  %reldir%/discrete_pdf.m \
  %reldir%/discrete_rnd.m \
  %reldir%/empirical_cdf.m \
  %reldir%/empirical_inv.m \
  %reldir%/empirical_pdf.m \
  %reldir%/empirical_rnd.m \
  %reldir%/fillmissing.m \
  %reldir%/histc.m \
  %reldir%/iqr.m \
  %reldir%/kendall.m \
  %reldir%/kurtosis.m \
  %reldir%/mad.m \
  %reldir%/mape.m \
  %reldir%/mean.m \
  %reldir%/meansq.m \
  %reldir%/median.m \
  %reldir%/mode.m \
  %reldir%/moment.m \
  %reldir%/movmad.m \
  %reldir%/movmax.m \
  %reldir%/movmean.m \
  %reldir%/movmedian.m \
  %reldir%/movmin.m \
  %reldir%/movprod.m \
  %reldir%/movstd.m \
  %reldir%/movsum.m \
  %reldir%/movvar.m \
  %reldir%/normalize.m \
  %reldir%/prctile.m \
  %reldir%/quantile.m \
  %reldir%/range.m \
  %reldir%/ranks.m \
  %reldir%/rms.m \
  %reldir%/rmmissing.m \
  %reldir%/rmse.m \
  %reldir%/run_count.m \
  %reldir%/runlength.m \
  %reldir%/skewness.m \
  %reldir%/spearman.m \
  %reldir%/standardizeMissing.m \
  %reldir%/statistics.m \
  %reldir%/std.m \
  %reldir%/var.m \
  %reldir%/zscore.m

%canon_reldir%dir = $(fcnfiledir)/statistics

%canon_reldir%_DATA = $(%canon_reldir%_FCN_FILES)

FCN_FILES += $(%canon_reldir%_FCN_FILES)
