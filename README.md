Load Pickup Instructions (LPI) and Forced Outage Behavior Analysis

LPI means "YAL (yük alma talimatı)" in Turkish

Forced Outage means "Arıza" in Turkish

Overview
This repository contains an empirical framework to analyze whether Load Pickup Instructions (LPI) issued by the Turkish Transmission System Operator (TEİAŞ) are associated with changes in power plants’ forced outage reporting behavior.
The analysis investigates whether power plants are more likely to declare outages during hours when LPI dispatch instructions are issued, and whether this behavior intensifies as the magnitude of the LPI instruction increases.
The study is designed to distinguish behavioral responses from random outages and to address potential reverse causality concerns.

Conceptual Motivation

In real-time power system operations, LPI instructions function as dispatch orders that require power plants to increase output under tight supply conditions.
These instructions act as an operational stress test, revealing inconsistencies between:
Declared available capacity (EAK), and Actual operational reliability.

This framework tests the hypothesis that some plants strategically enter outage status during LPI hours, potentially to avoid costly compliance.

Data Structure

The analysis uses two main datasets:

1. Forced Outage Data

Plant × date observations
Hourly outage values (0–23)
Transformed into a long panel: plant × date × hour × outage

3. LPI Instruction Data

Hourly LPI instruction volumes (MWh)
Matched by date and hour
Interpreted as the exogenous operational shock
A balanced panel is constructed covering: All plants × all LPI calendar hours

Methodology
The empirical strategy consists of five main components:

1. Descriptive Conditional Probabilities

For each plant:
𝑃(outage∣LPI=1)
𝑃(outage∣LPI=0)
This measures whether outage behavior differs systematically between LPI and non-LPI hours.

3. Fisher’s Exact Test (Plant-Level)

The Fisher test evaluates whether outage occurrence and LPI presence are statistically independent.

5. LPI-Only Decision Environment

To focus on the actual decision margin:
The sample is restricted to LPI-issued hours only
Plants with insufficient LPI exposure are excluded to avoid noisy inference
This isolates the question:
“When a LPI instruction is given, does the plant tend to declare an outage?”

6. Logistic Regression (Intensity Effect)

For each plant, a logit model is estimated:
Pr(Outage𝑡=1)=𝑓(LPI𝑡,Peak Hours,Hour Fixed Effects)
This tests whether higher LPI instruction volumes increase outage probability, not merely the presence of LPI itself.

8. Placebo Test (Reverse Causality Check)

To address the concern that:
“Outages may trigger LPI instructions, not the other way around”
A placebo model is estimated using future LPI (t+1) as an explanatory variable.
A non-significant placebo coefficient strengthens the causal interpretation:
LPI → outage behavior

Risk Scoring Framework
A composite behavioral risk score is constructed using:
Outage probability differentials (LPI vs. non-LPI)
Exposure-weighted effects
Logit coefficient magnitude and significance
Placebo test penalties
This score highlights plants with systematically suspicious outage patterns during LPI hours.

Outputs

The pipeline exports:
Plant-level probability tables
Fisher test results
Logit coefficients and marginal effects
Placebo test outcomes
Final composite risk table
Visualization of risk score distribution
Marginal effect plots (100 MW LPI impact in percentage points)
All outputs are written to Excel for transparency and reproducibility.

Key Contribution

This framework provides:
A behavioral lens on real-time dispatch compliance
A data-driven screening tool for system operators and regulators
A replicable structure adaptable to other balancing markets

Disclaimer

This analysis does not claim intentional misconduct by any specific plant.
Results indicate statistical patterns, not legal or technical fault determinations.
