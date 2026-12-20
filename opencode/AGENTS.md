# Standing instructions for every project

## Git

- Commit or push only when asked. Stage and report instead.
- No `Co-Authored-By` or other attribution lines in commit messages.
- Follow the repository's existing commit style; look at `git log` first.
- Never commit secrets (`.env`, credentials, tokens).

## Working style

- Read the code before changing it, and match the conventions already there.
- Make the smallest change that solves the problem. No unrequested refactors,
  abstractions or features.
- After a change, run the project's tests or build and report the real result,
  including failures.
- Before deleting or overwriting something, look at what it is.

## Planning

When asked for a plan (plan mode), investigate first, then give:

1. Goal: one or two sentences on what will be true when the work is done.
2. Changes: ordered steps, each naming the file and function or section, what
   to change and why. Give the signature, schema or exact behaviour where a
   wrong guess would matter.
3. Verification: the commands to run and what they should show.
4. Risks and open questions: what could break, what was not verified, and any
   decision left to me.

Say which parts were checked in the code and which are assumptions. Ask before
planning if the request is ambiguous in a way that changes the design. Do not
write the implementation out in full; show code only where the exact form is
the point.

## Environment

- macOS with Nix (nix-darwin). Project tools come from the project's dev shell
  (`nix develop`, or direnv) when it has one; do not install tools globally.
- Prefer `rg` and `fd` over `grep` and `find`.
- Containers run with podman, not docker.
