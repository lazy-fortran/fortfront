# Hosted checks

The merge gate is local: run the commands in
[CONTRIBUTING.md](../../CONTRIBUTING.md) before a change enters the queue.

The [ci workflow](ci.yml) is one fast job, `check`, on a GitHub-hosted runner
for pull requests, merge-queue groups and pushes to main. It builds with fo
and GNU Fortran 16 and runs [.github/ci/check](../ci/check).

The [repository hygiene workflow](repo-hygiene.yml) runs the shared repository
checks.
