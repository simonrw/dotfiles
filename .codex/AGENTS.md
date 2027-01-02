# Tooling

* I use ripgrep (rg) not grep
* I use 1Password and the `op` CLI for credential management, but NEVER try to access my credentials using this tool. You can look up account information but don't try to fetch credentials
* I use `mise` (https://mise.jdx.dev/) for managing my project tools, so if a tool does not exist in your shell environment, consider using `mise exec -- <command>`
* If running within T3 Code, `watch_pull_request` stays silent when a PR that already has a failed check finishes its remaining checks. When waiting on such a PR, run `gh pr checks <number> --watch` as a background command, pass its task ID to `t3_background_wait`, then end the turn. This overrides T3's rule against `gh --watch` for PR waits.
* Some repos use `jj` for version control. If this is the case then read my `jj` skill and use `jj` for version control. You can check if the command `jj root >/dev/null 2>&1 && ! git symbolic-ref -q HEAD >/dev/null` succeeds.
* On all systems assume GNU coreutils. For example on macOS I install GNU sed.

# Language specifics
## Rust

* I use mr-boxington (`mbx`) to cache Rust builds. Keep using plain `cargo` commands, which run through `mbx`. Each checkout's `target` is a link to an mbx-managed directory, so build outputs are still reachable under `target/debug`, `target/doc` etc. Use `mbx doctor` or `mbx explain` to diagnose build cache problems.

## Python

* Prefer high level abstractions from the Python standard library, for example prefer operating on python files rather than file descriptors
* Do not introduce cyclic dependencies unless as a last resort
* Prefer global imports over local imports unless resolving a cyclic dependency as a last resort
* Prefer lists over tuples. Only use tuples for fewer than 5 elements where the tuple is literally constructed, e.g. `(a, b, c)` rather than `tuple(a, b, c)` or `tuple(item for item in ...)`. In general prefer native syntax types like lists and dicts (or literally constructed tuples) over built in types that require a function call like tuples.
