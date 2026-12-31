# Legacy generated tests assert an older API that no longer exists in the split
# thinkbayes / think-base packages (for example removed methods and old call
# signatures). Keep the files for reference, but exclude them from the
# maintained test suite. See README.md.
collect_ignore = [
    "test_think_base_comprehensive.py",
    "test_think_bayes_chapters.py",
    "test_think_bayes_core.py",
    "test_think_bayes_core_fixed.py",
]
