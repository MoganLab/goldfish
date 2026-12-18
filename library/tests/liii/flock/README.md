# (liii flock) tests

The tests cover native lock acquisition/release, contention between separate
Goldfish processes, timeout diagnostics, and automatic release when a holder
process exits. `take-process-lock-test.scm` contains the cross-process cases.
