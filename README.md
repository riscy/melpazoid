[![CI](https://github.com/riscy/melpazoid/actions/workflows/test.yml/badge.svg)](https://github.com/riscy/melpazoid/actions/workflows/test.yml)

> [!NOTE]
> It is not necessary to use melpazoid to get your package on MELPA, but maybe it can help.

**melpazoid** is a bundle of scripts I use to review Emacs packages, primarily
submissions to [MELPA](https://github.com/melpa/). I've been using this to help
check MELPA [pull requests](https://github.com/melpa/melpa/pulls).
(Contributions to this code are appreciated, but I currently prefer
[issues](https://github.com/riscy/melpazoid/issues) over pull requests.)

The ambition is *correctly configured* checks that run in a "clean" environment,
either through CI or through a container on a local machine.  However, many of
these checks are not foolproof and will raise false positives, and some are
opinionated.

The different sections of melpazoid's output include:
1. [byte-compile-file](https://www.gnu.org/software/emacs/manual/html_node/elisp/Byte-Compilation.html#Byte-Compilation) in a fresh runtime
1. [checkdoc](https://cedet.sourceforge.net/checkdoc.shtml) with some small concessions
1. [package-lint](https://github.com/purcell/package-lint) with `package-lint-main-file` set
1. [license and copyright validation](https://www.gnu.org/licenses/license-list.en.html#GPLCompatibleLicenses)
1. [forward declarations](https://www.gnu.org/software/emacs/manual/html_node/elisp/Declaring-Functions.html)
1. my own growing collection of common issues and antipatterns

1--4 are strict requirements of the [MELPA checklist](https://github.com/melpa/melpa/blob/main/.github/PULL_REQUEST_TEMPLATE.md). Normally the build will
exit with a failure if there is any byte-compile or package-lint `error` --
leeway is given for any `warning`.

# Usage
You can add melpazoid to your CI (e.g. GitHub actions) *or* use it locally:

## Add it to GitHub actions
The very easiest is if your package is hosted on GitHub. Just run the
following from your project root:
```bash
mkdir -p .github/workflows
curl -o .github/workflows/melpazoid.yml \
  https://raw.githubusercontent.com/riscy/melpazoid/main/melpazoid.yml
```
then edit the file (`.github/workflows/melpazoid.yml`) and change the values
of `RECIPE` and `EXIST_OK` to fit.  Instructions are in the file.

## Use it locally
You will need Python ≥ 3.10 and Docker or Podman. An image will be built with
(hopefully) all of your requirements installed. By default, it will be run with
no network access. The output scroll will report any discovered issues.

### Review an open MELPA PR
If you've already opened a PR against MELPA, you can use the Makefile.
```bash
MELPA_PR_URL=https://github.com/melpa/melpa/pull/6718 make
```

### Review a recipe
If you just have a recipe, you can use the Makefile:
```bash
RECIPE='(shx :repo "riscy/shx-for-emacs" :fetcher github)' make
```
Note the apostrophes around the RECIPE. You can also test a specific branch:
```bash
RECIPE='(shx :repo "riscy/shx-for-emacs" :fetcher github :branch "develop")' make
```

### Review a package that exists on your machine
Use the Makefile:
```bash
RECIPE='(shx :repo "riscy/shx-for-emacs" :fetcher github)' \
LOCAL_REPO='~/my-emacs-packages/shx-for-emacs' make
```
Instead of cloning from `riscy/shx-for-emacs` in this example, melpazoid
will use the files in `LOCAL_REPO`.

### Review a package's license(s)
If you only wish to use melpazoid's basic license checks, refer to the
following examples:

```bash
python3 melpazoid/melpazoid.py --license ../melpa/recipes/magit  # a recipe file
python3 melpazoid/melpazoid.py --license --recipe='(shx :repo "riscy/shx-for-emacs" :fetcher github)'
```

### Review loop
melpazoid will run in a loop and review anything that looks reviewable.
Just run melpazoid.py directly, or use `make` by itself.
