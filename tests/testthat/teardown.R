# Tests teardown: close graphics device(s)
# 2026 12 04
# ---------------------------

# Close any graphics device opened during testing (e.g., the null device from
# setup.R). dev.list() never includes device 1 (the permanent null device),
# so this is always safe. Uses only base R (no extra package dependency).

for (d in grDevices::dev.list()) grDevices::dev.off(d)

# eof.
