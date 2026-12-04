# Tests setup: null graphics device
# 2026 12 04
# ---------------------------

# Open a null PDF graphics device for the entire test run, so that NO plot
# (including error paths and future tests) can ever fall back to R's default
# device --- which, in non-interactive runs, would write an "Rplots.pdf" file
# into the test directory. The device is closed again in teardown.R.
#
# Uses only base R (no extra package dependency). This is a suite-wide safety
# net; individual tests may still open their own (nested) null devices.

grDevices::pdf(NULL)

# eof.
