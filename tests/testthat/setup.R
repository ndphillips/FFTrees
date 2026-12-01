# setup.R
# 2026 12 01
# ----------

# Goal: Route all plotting to a throwaway device during tests
#       (draw to the current device; this avoids creating Rplots.pdf):


# Route plotting to the temp device, so no stray Rplots.pdf is created:
grDevices::pdf(tempfile())

# Using defer() would require withr in Suggests:
# withr::defer(grDevices::dev.off(), teardown_env())


# ----------
# eof.
