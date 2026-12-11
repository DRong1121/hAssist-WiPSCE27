# hAssist-WiPSCE27

This repository contains the software and experimental results associated with the WiPSCE 2027 paper. hAssist uses rewrite rules to repair non-syntactic errors in Python programs.

## Prerequisites

- Python 3 (to launch the web interface for browsing rewrite rules)
- Glasgow Haskell Compiler (GHC), version **8.10.7** recommended
- Cabal (`cabal-install`), the Haskell build tool

Run all commands below from the root directory of this repository.

## 1. Browse the Rewrite Rules

Launch the web interface using:

```bash
python3 sever.py
```

The web interface allows you to browse the two groups of rewrite rules:

- **Expression**: rewrite rules for expressions.
- **Statement**: rewrite rules for statements.

For the definitions of the rewrite rules, refer to [Rewrite_Rules.pdf](docs/Rewrite_Rules.pdf) in the `docs/` directory.

## 2. Build hAssist

Make sure that GHC and Cabal are installed. Build the tool using:

```bash
cabal build
```

After a successful build, Cabal will produce the `hAssist` executable in the `dist-newstyle/` directory. The exact executable path depends on your platform, GHC version, and build configuration.

## 3. Run hAssist on an Erroneous Submission

To run hAssist on an erroneous Python submission from a particular programming assignment, you need the following files:

| File | Description |
| --- | --- |
| `rulesets/ruleset<ID>.yaml` | The rewrite rules to use for the assignment. |
| `tests/test<ID>.yaml` | The unit tests for the assignment. |
| Python submission (`.py`) | The erroneous student program to be repaired. |

`<ID>` denotes the assignment ID. For example, `ruleset1.yaml` and `test1.yaml` correspond to Assignment 1. Use the ruleset and test file corresponding to the same assignment.

### Usage

Use the `--rewriteAndTestFile` option, followed by the ruleset file, test file, and Python submission, in that order. Cabal can run the executable without requiring a machine-specific absolute path:

```bash
cabal run hAssist -- --rewriteAndTestFile \
  <ruleset-file> <test-file> <python-submission>
```

Replace the three placeholders with the corresponding file paths before running the command.

### Example: Assignment 1

```bash
cabal run hAssist -- --rewriteAndTestFile \
  ./rulesets/ruleset1.yaml \
  ./tests/test1.yaml \
  ./test_data/sub-019a0c1f-4422-7602-be7f-a1754a14581f.py
```

An example of successful output is shown below (the reported rewrite rules and counts depend on the submission):

```text
Successfully parsed python file.
Unit test(s) succeeded.
FloatToInt: 2
NearestString: 1
```

## 4. Test Newly Implemented Rewrite Rules

If you implement additional rewrite rules, add their names to the corresponding assignment-specific YAML file in the `rulesets/` directory (e.g., `ruleset1.yaml`). Rebuild hAssist and run it using the corresponding ruleset, test file, and Python submission as described above.
