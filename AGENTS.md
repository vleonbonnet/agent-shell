# Agent Shell - Project Guidelines

## Communication norms

PR and issue conversations are human relationships. The maintainer prefers
talking directly to humans.

When contributing:

- Write your own PR descriptions and issue comments. Don't have AI generate them.
- If you used AI to research something, summarize the findings in your own words
  and give your level of endorsement rather than pasting AI output verbatim.
  Concise, human-written summaries save the maintainer from having to parse
  lengthy generated text.
- Review all code in your PR yourself and vouch for its quality.

## Contributing

This is an Emacs Lisp project. See [CONTRIBUTING.org](CONTRIBUTING.org) for style guidelines, code checks, and testing. Please adhere to these guidelines.

## This fork

- Read the section of `FORK.org` on what you change first. Describe each new feature or fix there, not in the README.
- Commit each feature or fix with its tests, so that a merge of upstream conflicts in few places.
- Give a behavior that not every user wants an option whose default keeps upstream's behavior.
- Run the tests with the fork of acp.el: `make test DEPS="../acp ../shell-maker ../compat"`, where `../acp` is a checkout of https://github.com/vleonbonnet/acp.el.
- Keep `agent-shell-status` returning `disconnected`, and the `:connection-*` keys of the state. Other packages read them.
- Leave private data out of commits, tests and documents: this repository is public.
