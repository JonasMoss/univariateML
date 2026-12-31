"""Constants of the study. They were fixed before any tool output was examined."""
SEED = 20261231

# Main threshold, in log-likelihood units: deficiency = l(MLE) - l(returned).
# Near a regular maximum the deficiency is d^2/2, where d is the distance from
# the MLE in standard errors, so 0.005 is one tenth of a standard error.
TOL = 0.005
TOL_GRID = [1e-6, 1e-4, 1e-3, 0.005, 0.05, 0.5]

# A return is a known non-global mode when its likelihood is within TOL of that
# mode and every coefficient is within this relative distance of it.
MODE_REL = 0.10

# Alternative criterion for the sensitivity table: every coefficient within
# this relative distance of the MLE, regardless of the likelihood.
COEF_GRID = [1e-4, 1e-3, 1e-2, 1e-1]

DPS = 60  # decimal digits for the reference fits and all likelihoods

# Messages counted as an explicit report that no estimate exists or that the
# sample is degenerate for the family.
EXPLICIT = (r"does not exist|no (finite )?(mle|maximum|estimate)|unbounded|"
            r"constant|identical|(all|observations|values).*(same|equal)|"
            r"under-?dispers|degenerate")
