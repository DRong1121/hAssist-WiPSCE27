# hAssist: Experimental Results

## Introduction

This document describes the experimental results accompanying the WiPSCE ’27 paper *Analyzing Programming Errors in Secondary School Students’ Python Programs: A Quantitative Study* by Rong Dang and Tom Schrijvers. The results are distributed in `results.zip` and provide the aggregated statistics used to investigate the frequency and persistence of non-syntactic programming errors in secondary school students’ Python programs.

**Error identification.** hAssist applies rewrite rules to repair incorrect Python programs. The selected rules in a successful repair provide evidence of the corresponding error patterns. The rules are classified into 9 groups and 18 subgroups according to the programming concepts and AST fragments they target. See [Rewrite_Rules.pdf](Rewrite_Rules.pdf) for the definition, internal name, and transformation example of each rule.

**Dataset.** The main study considers 20,478 submissions with non-syntactic errors from 4,306 students across eight assignments. Of these submissions, 18,668 were successfully repaired. The archive contains 34,806 rule occurrences used in the error analysis. As explained in Section 4 of the paper, the `FloatToInt` rule is excluded from this analysis because it addresses an ambiguity in the assignment instructions rather than an error that can unambiguously be attributed to students. A submission repaired only by this rule still counts as a successfully repaired implementation.

**Notation.** A1–A8 denote the eight programming assignments. A *rule occurrence* is one application of a rewrite rule in a successful repair; a *submission* is one version of a student's program; a *user file* is the sequence of submissions made by one student for one assignment, ordered by timestamp and deduplicated as described in Section 3.2 of the paper.

## Contents

1. [Overview of the Results Archive](#1-overview-of-the-results-archive)
2. [Error Frequency](#2-error-frequency)
   - [Rule-Level Frequency](#21-rule-level-frequency)
   - [Group-Level Frequency](#22-group-level-frequency)
3. [Error Persistence](#3-error-persistence)
   - [Rule-Level Persistence](#31-rule-level-persistence)
   - [Group-Level Persistence](#32-group-level-persistence)
4. [Results Across Assignment Groups](#4-results-across-assignment-groups)
5. [Relationship to the Paper](#5-relationship-to-the-paper)
6. [Appendix A: Overview of Error Categories](#appendix-a-overview-of-error-categories)

## 1. Overview of the Results Archive

### 1.1 File organization

The archive contains 16 YAML files under `results/`. The files are organized along three dimensions: the level of analysis (individual rewrite rules or error categories), the metric (frequency or persistence), and the assignment scope.

| File name pattern | Description |
| --- | --- |
| `rules_frequency_<scope>.yaml` | Frequency of each applied rewrite rule. |
| `groups_frequency_<scope>.yaml` | Frequency of each error category. |
| `rules_persistence_<scope>.yaml` | Duration and student-repair rate of each rewrite rule. |
| `groups_persistence_<scope>.yaml` | Duration and student-repair rate aggregated by error category. |

Each pattern is available for the following four scopes:

| Scope | Assignments | Programming concepts |
| --- | --- | --- |
| `all_assignments` | A1–A8 | All concepts covered in the study |
| `assignments_1-3` | A1: Rectangle Area; A2: Rectangle Perimeter; A3: Soccer Training | Variables, numeric operators, and function calls |
| `assignments_4-6` | A4: Even or Odd; A5: Positive or Negative; A6: Heatwave | Logical operators and `if` structures |
| `assignments_7-8` | A7: Count Down; A8: Odd to 10 | `while` loops, logical operators, and `if` conditionals |

### 1.2 Overview of the experimental data

| Scope | Non-syntactic erroneous submissions | Repaired submissions | Distinct applied rules | Error categories | Rule occurrences |
| --- | ---: | ---: | ---: | ---: | ---: |
| A1–A3 | 13,102 | 12,158 | 62 | 10 | 23,419 |
| A4–A6 | 4,761 | 4,356 | 64 | 13 | 7,091 |
| A7–A8 | 2,615 | 2,154 | 42 | 11 | 4,296 |
| A1–A8 | 20,478 | 18,668 | 140 | 18 | 34,806 |

The erroneous and repaired submission counts correspond to Tables 1 and 3 of the paper. The remaining counts are taken from the frequency files and exclude `FloatToInt`. Rules and categories can occur in more than one assignment group, so the numbers of distinct rules and categories are not additive across scopes.

**Reading the YAML files.** Numeric values are serialized as strings using YAML block scalars (`|-`). Convert them to integers or floating-point numbers when processing the files. Frequency percentages are expressed on a 0–100 scale, whereas student-repair rates are stored as proportions on a 0–1 scale. The `__MACOSX/` entries in the ZIP archive are macOS metadata and are not experimental data.

## 2. Error Frequency

Error frequency is measured by the number of occurrences of applied rewrite rules (Section 4.2 of the paper). A single repaired submission may require several rewrite rules, including multiple applications of the same rule.

### 2.1 Rule-Level Frequency

**Files:** `rules_frequency_<scope>.yaml`

Each file contains metadata for the selected scope and a mapping named `rule_statistics`, indexed by the descriptive names of rewrite rules. The rules are ranked by `appearance` in descending order.

#### File-level fields

| Field | Description |
| --- | --- |
| `tag` | Assignment scope. |
| `total_num_of_assignments` | Number of assignments in the selected scope. |
| `total_num_of_rules` | Number of distinct rewrite rules recorded in the frequency results. |
| `total_rule_num` | Total number of rule occurrences, excluding `FloatToInt`. |
| `total_file_num` | Number of successfully repaired submissions in the selected scope, including submissions repaired only by `FloatToInt`. |
| `ranking` | Ranking criterion (`appearance`). |
| `rule_statistics` | Mapping from rewrite rule names to their frequency statistics. |

#### Rule-level fields

| Field | Description |
| --- | --- |
| `appearance` | Total number of applications of the rule. |
| `appearance_percentage` | Percentage of all rule occurrences attributable to the rule: `appearance / total_rule_num × 100`. |
| `submission_count` | Number of repaired submissions in which the rule was applied at least once. |
| `submission_percentage` | Percentage of repaired submissions in which the rule was applied: `submission_count / total_file_num × 100`. |
| `assignment_count` | Number of assignments in the selected scope in which the rule was applied. |

#### Example: `NearestString`

*From `rules_frequency_all_assignments.yaml` (excerpt).*

```yaml
rule_statistics:
  NearestString:
    appearance: |-
      17235
    appearance_percentage: |-
      49.52
    submission_count: |-
      11109
    submission_percentage: |-
      59.51
    assignment_count: |-
      6
```

`NearestString` (Group 1a: Mismatched String Literals) was applied 17,235 times in 11,109 repaired submissions from six assignments. It accounts for 49.52% of all rule occurrences and occurs in 59.51% of the repaired submissions across A1–A8. The difference between `appearance` and `submission_count` indicates that the same rule can be applied more than once in a submission.

### 2.2 Group-Level Frequency

**Files:** `groups_frequency_<scope>.yaml`

Each file contains a mapping named `group_statistics`, indexed by error category identifiers such as `Group1a`, `Group4b`, and `Group9c`. These identifiers correspond to the categories in Table 4 of the paper and Appendix A of this document. The file-level metadata are the same as in Section 2.1, except that no `ranking` field is present and `group_statistics` replaces `rule_statistics`.

#### Group-level fields

| Field | Description |
| --- | --- |
| `appearance` | Sum of the occurrences of all rewrite rules belonging to the category. |
| `appearance_percentage` | Sum of the rule-level occurrence percentages for the category. |
| `submission_percentage` | Sum of the rule-level submission percentages for the category. |

**Aggregation.** The stored group percentages are obtained by summing the corresponding rule-level percentages. Small rounding differences can therefore arise when recomputing percentages directly from occurrence counts. In particular, group-level `submission_percentage` is **not** the percentage of distinct repaired submissions containing at least one error from that category: a submission can contribute to multiple rules within the same category. The archive does not provide the distinct submission count per category.

#### Example: `Group1a` — Mismatched String Literals

*From `groups_frequency_all_assignments.yaml` (excerpt).*

```yaml
group_statistics:
  Group1a:
    appearance: |-
      18884
    appearance_percentage: |-
      54.25
    submission_percentage: |-
      67.67
```

The rules in Group 1a were applied a total of 18,884 times, corresponding to approximately 54.3% of all rule occurrences, as reported in Table 4. The value 67.67 is the sum of the submission percentages of the individual rules in this category, not a deduplicated submission-level prevalence.

## 3. Error Persistence

Error persistence is measured using the duration of errors and the student-repair rate (Section 4.3 of the paper). An error is considered relatively persistent when it has a long average duration and a low student-repair rate. Frequency provides additional context for assessing the prevalence of persistent errors.

**Duration.** The duration of an error is the number of consecutive versions in which the corresponding rewrite rule is required for repair, regardless of whether it is required at the same location in the program. The average duration is computed over student-level durations; the median is computed over the student-level average durations. Duration is measured in consecutive versions, not elapsed time.

**Student-repair rate.** The percentage of user files containing a given error before the final submission in which that error is no longer present in the final submission. A correction is counted when the corresponding rewrite rule is no longer required in the final version or the final version is labeled `NO ERROR`. This metric describes students’ observed corrections, not the repair success rate of hAssist.

### 3.1 Rule-Level Persistence

**Files:** `rules_persistence_<scope>.yaml`

Each file contains `tag`, `total_num_of_assignments`, `ranking` (`avg_duration`), and a list named `rule_statistics`. Entries are ranked by average duration in descending order.

#### Rule-level fields

| Field | Description |
| --- | --- |
| `rule_name` | Descriptive name of the rewrite rule. |
| `avg_duration` | Mean of the student-level average durations of the corresponding error. |
| `median_duration` | Median of the student-level average durations of the corresponding error. |
| `self_fixed_rate` | Student-repair rate, stored as a proportion (e.g., `0.46` denotes 46%). |

#### Example: `LiteralToInput`

*From `rules_persistence_assignments_1-3.yaml` (excerpt).*

```yaml
rule_statistics:
- rule_name: |-
    LiteralToInput
  avg_duration: |-
    1.72
  median_duration: |-
    1.33
  self_fixed_rate: |-
    0.46
```

`LiteralToInput` (Group 4a: `input()` Misuse) was applied 150 times in A1–A3, according to the corresponding frequency file. The error persists for 1.72 consecutive versions on average, with a median student-level average duration of 1.33. Only 46% of the eligible user files no longer contain the error in their final version.

### 3.2 Group-Level Persistence

**Files:** `groups_persistence_<scope>.yaml`

Each file contains `tag`, `total_num_of_assignments`, and a list named `group_statistics`. There is no `ranking` field. Each entry describes an error category rather than an individual rewrite rule.

#### Group-level fields

| Field | Description |
| --- | --- |
| `group_name` | Error category identifier. |
| `avg_duration` | Unweighted mean of the average durations of the rules with persistence results in the category. |
| `median_duration` | Unweighted mean of the rule-level median durations (not a pooled median). |
| `self_fixed_rate` | Unweighted mean of the rule-level student-repair rates. |

**Aggregation.** Each rule contributes equally to group-level persistence, irrespective of how frequently it occurs. Group-level persistence is therefore not weighted by occurrences, submissions, or students.

#### Example: `Group6b` — Operator Misunderstanding

*From `groups_persistence_assignments_1-3.yaml` (excerpt).*

```yaml
group_statistics:
- group_name: |-
    Group6b
  avg_duration: |-
    1.92
  median_duration: |-
    1.53
  self_fixed_rate: |-
    0.56
```

The rules in Group 6b have an average duration of 1.92 versions and an average student-repair rate of 56%. The corresponding frequency file records 1,208 occurrences for this category. This combination of frequency, relatively long duration, and low student-repair rate illustrates why Group 6b is identified as the most persistent error category in A1–A3.

## 4. Results Across Assignment Groups

The following examples combine the frequency and persistence files for the same scope. They illustrate the assignment-specific interpretation of errors discussed in Sections 4.2 and 4.3 of the paper.

| Assignments | Category highlighted for persistence in the paper | Occurrences | Average duration | Student-repair rate |
| --- | --- | ---: | ---: | ---: |
| A1–A3 | Group 6b: Operator Misunderstanding | 1,208 | 1.92 | 56% |
| A4–A6 | Group 1c: Redundant String Literals | 361 | 2.10 | 58% |
| A7–A8 | Group 2: Assignment Misuse | 71 | 1.45 | 76% |

### 4.1 A1–A3: Variables, Numeric Operators, and Function Calls

The most frequent categories are Group 1a (14,960 occurrences), Group 6a (2,352), and Group 3 (1,642). Group 6b is highlighted for its persistence. `DivToIntDiv` is frequent (2,347 occurrences), while `LiteralToInput` is particularly noteworthy for its low student-repair rate (46%).

### 4.2 A4–A6: Logical Operators and If Conditionals

The most frequent categories are Group 1a (3,801 occurrences), Group 8a (743), and Group 4b (441). Group 1c is highlighted for its persistence. Within this category, `DropFirstPrintArgs` occurs 28 times and has an average duration of 2.75 versions. `FixEvenOddCondition` occurs 507 times and has an average duration of 1.80 versions.

### 4.3 A7–A8: While Loops

The most frequent categories are Group 9b (1,644 occurrences), Group 7a (741), and Group 9c (571). Group 2 is highlighted in terms of repair difficulty: its student-repair rate is 76%, with 71 occurrences. `InputIntAssignToLiteral` within this category has a student-repair rate of 53%. Group 1c has a slightly lower rate (75%), but only four occurrences; Group 4b has a longer average duration (2.60 versions), but a higher student-repair rate (92%). These results demonstrate why persistence is interpreted using multiple metrics rather than ranking by duration alone.

## 5. Relationship to the Paper

### 5.1 Correspondence with the reported results

| Paper reference | Relevant archive files | Interpretation |
| --- | --- | --- |
| Section 4.1, Tables 1–3 and Figure 3 | Frequency file metadata | The metadata provide the repaired submission totals and rule occurrence totals for the four scopes. The per-assignment submission statistics and repair-success rates are not separately included. Table 3 counts applications of `FloatToInt`, whereas the archive excludes them from rule occurrence totals. |
| Section 4.2, Table 4 | `groups_frequency_all_assignments.yaml` | Overall occurrences and occurrence percentages for the 18 error categories. |
| Section 4.2 | `rules_frequency_assignments_*.yaml`, `groups_frequency_assignments_*.yaml` | Frequency analysis within each assignment group. |
| Section 4.3, Figure 4 | `groups_frequency_assignments_1-3.yaml`, `groups_persistence_assignments_1-3.yaml` | Frequency and persistence for A1–A3. |
| Section 4.3, Figure 5 | `groups_frequency_assignments_4-6.yaml`, `groups_persistence_assignments_4-6.yaml` | Frequency and persistence for A4–A6. |
| Section 4.3, Figure 6 | `groups_frequency_assignments_7-8.yaml`, `groups_persistence_assignments_7-8.yaml` | Frequency and persistence for A7–A8. |
| Section 4.3 | Corresponding `rules_persistence_*.yaml` and `rules_frequency_*.yaml` | Rule-level examples discussed in the text. |

For Figures 4–6, match category identifiers between the group frequency and persistence files for the same scope. The horizontal axis represents `avg_duration`, the vertical axis represents `self_fixed_rate × 100`, and the marker size represents `appearance`. Match individual rules by name (`rule_statistics` keys in frequency files and `rule_name` entries in persistence files).

### 5.2 Notes on interpreting the archived results

- The archive contains aggregated statistics, not the original student programs, user-file histories, individual repair outputs, or held-out validation-set results. The underlying student-level metrics cannot be independently recomputed from these files alone.
- A4–A6 has 64 rule-frequency entries but 63 rule-persistence entries. `InputStmtToPrint` has three occurrences in the frequency file but no corresponding persistence entry for this scope. The reason is not specified in the archive; a missing entry should not be interpreted as a zero duration or a zero student-repair rate.
- In Section 4.3 of the paper, the average duration of 2.16 and median duration of 2.0 are attributed to `ExtendPrefix` (723 occurrences). The A1–A3 YAML files instead report these durations for `ExtendSuffix` (301 occurrences), while `ExtendPrefix` has an average duration of 1.78 and a median duration of 1.33. The discrepancy is noted here without modifying the archived data.
- Statistics for `all_assignments` should be read directly from the corresponding files rather than reconstructed by taking an unweighted mean of the statistics from the three assignment scopes. The assignment scopes differ in their numbers of submissions, rules, and students.

## Appendix A. Overview of Error Categories

The category identifiers follow Table 4 of the paper and the classification in `Rewrite_Rules.pdf`. The YAML files use the identifiers without spaces (e.g., `Group1a` rather than `Group 1a`).

| Category identifier | Topic | Error type | Occurrences (A1–A8) |
| --- | --- | --- | ---: |
| `Group1a` | String Literals | Mismatched String Literals | 18,884 |
| `Group1b` | String Literals | Missing String Literals | 1,255 |
| `Group1c` | String Literals | Redundant String Literals | 413 |
| `Group2` | Assignment Statement | Assignment Misuse | 149 |
| `Group3` | Type Conversion | Mismatched Type | 1,869 |
| `Group4a` | Function Calls | `input()` Misuse | 387 |
| `Group4b` | Function Calls | `print()` Misuse | 1,041 |
| `Group5` | Calculation Formulas | Inappropriate Formula | 1,377 |
| `Group6a` | Operators | Mismatched Operator | 2,569 |
| `Group6b` | Operators | Operator Misunderstanding | 1,208 |
| `Group7a` | Comparisons | Inappropriate Boolean Expression | 1,159 |
| `Group7b` | Comparisons | Inappropriate Comparison Statement | 458 |
| `Group8a` | If Conditionals | Inappropriate Even/Odd Condition | 1,016 |
| `Group8b` | If Conditionals | Inappropriate Heatwave Condition | 268 |
| `Group8c` | If Conditionals | Inappropriate If Structure | 328 |
| `Group9a` | While Loops | Inappropriate Increment/Decrement | 210 |
| `Group9b` | While Loops | `while` Body | 1,644 |
| `Group9c` | While Loops | `while` Others | 571 |
| **Total** | | | **34,806** |
