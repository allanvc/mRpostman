# Contributing to mRpostman

Contributions are welcome: bug reports, questions, documentation fixes,
and code.

## Reporting a problem

Open an issue at <https://github.com/allanvc/mRpostman/issues> and
include:

  - what you ran (a short script, with the server address and all
    credentials removed);
  - what you expected and what happened instead, with the full error
    message;
  - the output of `packageVersion("mRpostman")`,
    `curl::curl_version()$version`, and `sessionInfo()`;
  - the mail provider or server software, when you know it (Gmail,
    Outlook, Dovecot, and so on).

The libcurl version matters: many problems depend on it, and the package
is tested with several versions.

Never paste passwords, OAuth tokens, or the content of private messages.
With `verbose = TRUE` the log shows the conversation with the server;
remove addresses and message text from it before posting.

## Asking a question or proposing a feature

Use an issue for these as well. For a feature, say which IMAP command or
extension it concerns (with the RFC number when there is one) and what
you would like to do with it from R.

## Sending a pull request

1.  Fork the repository and create a branch from `master`.

2.  Install the development dependencies and load the package:
    
    ``` r
    install.packages("devtools")
    devtools::install_dev_deps()
    devtools::load_all()
    ```

3.  Make the change. Every public operation has two layers, and both are
    edited: the method of the `ImapCon` class in `R/R6.R` (signature and
    roxygen documentation) and its internal function `<operation>_int()`
    in `R/<operation>-int.R`.

4.  Add a test under `tests/testthat/`. The tests run without a mail
    server: they feed the parsers and the command layer with the text a
    server would send (see `tests/testthat/helper-canned.R`). A change
    in how a reply is read needs a test with such a reply.

5.  Run `devtools::document()` (the files under `man/` and `NAMESPACE`
    are generated, do not edit them by hand) and then
    `devtools::check()`. Both must finish without errors or warnings.

6.  Add an entry to `NEWS.md` that says what changed for the user.

7.  Open the pull request and describe the problem it solves and how you
    tested it.

`README.md` is generated from `README.Rmd`: edit the `.Rmd` file and run
`devtools::build_readme()`.

## Testing against a real server

The package ships a disposable Dovecot server for tests (see
`vignette("sandbox", package = "mRpostman")`):

``` sh
cd "$(Rscript -e 'cat(system.file("docker", package = "mRpostman"))')"
docker build -t mrpostman-sandbox .
docker run -d --name mrpostman-sandbox -p 127.0.0.1:1430:143 mrpostman-sandbox
```

With the container running, the tests that need a server run as part of
`devtools::test()`; without it they are skipped.

## Support and maintenance

mRpostman is maintained by its author in his spare time. Issues are read
and answered as time allows, usually within two weeks; there is no
guaranteed response time. Bugs that return wrong results have priority
over new features. Releases go to CRAN, and the development version is
the `master` branch of the GitHub repository.

## Code of conduct

Be respectful and constructive. Discussions are about the code and the
protocol, not about the people.
