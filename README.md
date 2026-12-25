# Infector

Find changes to Haskell code that your Cabal tests miss.

## Installation

```sh
# On Linux or macOS, use a release of GHC 9.10, 9.12, or 9.14 with cabal-install 3.16.1.0 or a later release of 3.16 or 3.18.
cabal update
mkdir -p "$HOME/.local/bin"
cabal install infector --installdir="$HOME/.local/bin" --install-method=copy
export PATH="$HOME/.local/bin:$PATH"
```

## Usage

```sh
# Run infector run at the root of your Cabal project, or try the example from the package's sources below.
sample=$(mktemp -d)
cabal get infector --destdir="$sample"
cp -R "$sample"/infector-*/fixtures/e2e/eligibility "$sample/eligibility"
cd "$sample/eligibility"

# The suite checks ages 17 and 19 and misses the change at age 18, so the command exits with status 1.
infector run
# src/Eligibility.hs:4:31  survived 3675ea67442a428a
# - eligible age minimumAge = age >= minimumAge
# + eligible age minimumAge = age > minimumAge
# Reached by: eligibility:test:ages

# The same suite detects the change from >= to < at the same location.
infector run --mutant 45ce868d8289a320
# Killed by: eligibility:test:ages

# Both operands are variables, so the GHCi example demonstrates the operator.
ghc -ignore-dot-ghci -e '((18 :: Int) >= 18, (18 :: Int) > 18)'
# (True,False)

# Add the missing assertion to the sample and replay the survivor.
sed 's/eligible 19 18/and [eligible 18 18, eligible 19 18]/' test/Main.hs > "$sample/Main.hs"
mv "$sample/Main.hs" test/Main.hs
infector run --mutant 3675ea67442a428a --report json=report.json
# Killed by: eligibility:test:ages
```

## Documentation

[Read the documentation](docs/README.md).

## Contact

Report bugs and request features in [GitHub Issues](https://github.com/34dipity/infector/issues).
For general questions, private inquiries, or questions about more than one project, email [hi@yasunobu.dev](mailto:hi@yasunobu.dev).
Follow the [security policy](https://github.com/34dipity/infector/blob/main/SECURITY.md) to report a vulnerability.

## License

Licensed under the [Apache License, Version 2.0](LICENSE-APACHE) or the [Massachusetts Institute of Technology (MIT) license](LICENSE-MIT), at your option.

Contributions use both licenses unless you state other terms.
