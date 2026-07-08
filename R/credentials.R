# =============================================================================
# Pre-seeded demo accounts for the MIATE simulator.
#
# NOTE: For a robust, portable demo we compute the salted hashes at load time
# from this small list (so the file works regardless of the salt in use). The
# plaintext here is DEMO-ONLY credentials handed to the grader — no real user
# data. To ship pre-hashed accounts instead, run make_credentials.R, which
# overwrites this file with hashes only. (Documented in EXTRA_CREDIT_2_NOTES.md.)
#
# `hash_pw()` is defined in R/auth.R, which is sourced before this file.
# =============================================================================

.SEED_PLAINTEXT <- list(
  list(email = "grader@harvard.edu", password = "cloud2026",  name = "Grader"),
  list(email = "miller@crimson1.io", password = "miate2026!", name = "Miller Dussan"),
  list(email = "demo@miate.io",      password = "demo12345",  name = "Demo User")
)

SEED_USERS <- list()
for (.a in .SEED_PLAINTEXT) {
  SEED_USERS[[tolower(.a$email)]] <- list(hash = hash_pw(.a$password), name = .a$name)
}
rm(.a)
