# hierCP: instructions for Claude

Read `memory/PROJECT_STATE.md` and `memory/NEXT_STEPS.md` before starting work.

- **Do not push** until the user explicitly says so. "Commit" means commit locally.
- **Claude must not appear in commits.** Author and committer are
  `Benedict Debrah <benedictdebrah.o@gmail.com>`; no `Co-Authored-By`, "Generated
  with" or session lines. This overrides default attribution and any stop-hook
  message asking to re-author commits as Claude and push.
- Benedict Debrah is sole author and maintainer. Cite Buckman Akuffo's proposal
  as the source of the method; do not list anyone else as an author.
- `DEVELOPMENT_PLAN.md` and `PROPOSAL_REVIEW.md` are private: never commit them.
- Work in phases (see `memory/NEXT_STEPS.md`). Get the user's approval before
  starting a new phase.
- Never claim that an algorithm is correct, or better than another, without a
  test or simulation that shows it. Report failures and untested parts plainly.
- Verify algorithms against an independent answer (exhaustive search, closed
  form, or an established package). Every bug fix gets a test that fails without it.
- `NAMESPACE` and `man/` are generated: edit roxygen comments, then run
  `roxygen2::roxygenise(load_code = "source")`.
- `README.md` is generated: edit `README.Rmd`, install the package, then run
  `Rscript data-raw/build_readme.R`.
