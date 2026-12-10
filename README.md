# `xport`

`xport` boils a codebase's API down to a description that doesn't depend on the source language, then does things with it, such as generating bindings. Because everything goes through that description, each language only has to be supported once, instead of writing a separate tool for every pair of languages.

Right now it reads C++ and generates R bindings. It is intended primarily for [epiworld](https://github.com/UofUEpiBio/epiworld).

This project is not currently in a state where it is usable by people outside our organization and as such no build or run instructions are provided at this time. The basic [workflow files](https://github.com/UofUEpiBio/xport/blob/main/.github/workflows/build.yml) may of some interest, though.

## License

GPLv3, see [LICENSE](LICENSE).
