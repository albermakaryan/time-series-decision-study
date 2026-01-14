# Shiny Time-Series Decision-Making Experiment

## Overview
This repository contains an **R Shiny application** designed to study **behavioral biases in decision-making under uncertainty**, using interactive **time-series visualizations** and controlled experimental manipulations. The project is intended for **academic research**, **methodological development**, and **future article** in behavioral economics, decision theory, and human–computer interaction (HCI).

The app simulates an **investment decision task** in which participants manage a portfolio of two currencies over multiple rounds. Across experimental conditions, different cognitive biases (e.g., framing, anchoring, herd effects, scarcity, decoy effects) are systematically introduced through changes in forecasts, visual cues, and information structure.

The project is currently under **active development** (approximately **16% complete**). Version control is used from an early stage to ensure transparency, reproducibility, and structured iteration.

---

## Live Application
**Shiny App**  
https://behciysu.shinyapps.io/SurveyTimeSeries/

> Note: This is a research prototype. Performance may be affected by simultaneous users, and some experimental flows are still under development.

---

## Data Storage
**Google Sheets – Experimental Data Log**  
https://docs.google.com/spreadsheets/d/1Q6hYktPNB_WDyM8lhGHHvjHmLY7-A90r3lpDP3TXRHE/edit

The Google Sheet serves as a lightweight backend for logging:

- Participant choices (**BUY / SELL / HOLD**)
- Decision timestamps and response times
- Experimental condition identifiers
- Exposure to forecasts, anchors, herd signals, or AI-based information
- Confidence ratings (where applicable)

This setup supports rapid iteration while maintaining structured behavioral data.

---

## Experimental Task Description

Participants are instructed to imagine they are **investing real retirement savings** in a portfolio consisting of **two currencies**.

In each round, participants must choose **one action**:

- **BUY MORE Currency A**
- **SELL Currency A**
- **HOLD** the current position

Participants are shown **time-series graphs**, sometimes accompanied by **forecasts or AI-generated signals**, and sometimes without them.

Key properties of the task:

- No hidden information
- No external data
- No deception beyond experimental manipulations
- All decision-relevant information is explicitly displayed

---

## Experimental Design

### Sample Size and Deployment
- The experiment is distributed via a **public Shiny link**, enabling large-scale data collection.
- A known limitation is reduced performance under high simultaneous usage, to be addressed in later deployment stages.

### Experimental Blocks
- Participants are assigned to **three groups (A, B, C)**.
- Grouping introduces randomization and allows future experimental expansion.

### Randomization
To avoid interface-driven bias:

- The order of **forecast models**
- The order of **action buttons**

are randomized to prevent **position, order, and primacy effects**.

### Neutral Interface Design
All interface elements are intentionally neutral:

- Primary blue: `#0056b3`
- Neutral background: `#e9ecef`

No option is visually emphasized unless explicitly required by the experimental manipulation.

### Hover and Information Access
- Hover text is disabled in presentation slides.
- In the live dashboard, participants can **hover over graphs** to inspect exact values and trends.

### Data Logging
The app automatically records:

- Choices
- Decision times
- Condition exposure
- Forecast, anchor, herd, or AI signal visibility

This enables **fine-grained behavioral analysis**.

### Multilingual Interface
- The app supports **predefined interface languages**
- Language logic can be extended as the experiment scales

---

## Repository Structure

```text
├── app.R
│   Main Shiny application entry point
│
├── experiments/
│   Experimental conditions and behavioral manipulations
│   ├── 0-baseline.R
│   ├── 1-decoyno.R
│   ├── 1-decoyyes.R
│   ├── 2-middle.R
│   ├── 3-Scarcity1.R
│   ├── 3-Scarcity2.R
│   ├── 4-framing-1.R
│   ├── 4-framing-2.R
│   ├── 5-statusquo.R
│   ├── 6-herdeffect.R
│   ├── 7-anchoring.R
│   ├── 8-middleAndNeutralAI.R
│   ├── 9-framingAndBiasedAI.R
│   ├── 10-herdeffectAndDebiasedAI.R
│   ├── ConfidenceModal.R
│   └── taskInstructions.R
│
├── helpers/
│   Supporting modules for participant flow and validation
│   ├── demographicsGroup1.R
│   ├── screening_behavioral.R
│   ├── technical_attention.R
│   └── post_experiment.R
│
├── testthat/
│   Tests for experimental logic (work in progress)
│   ├── testthat-0-baseline.R
│   ├── testthat-1-decoyno.R
│   ├── testthat-1-decoyyes.R
│   ├── testthat-2-middle.R
│   ├── testthat-3-Scarcity1.R
│   ├── testthat-3-Scarcity2.R
│   ├── testthat-6-herdeffect.R
│   ├── testthat-8-framingAI.R
│   └── testthat-8-middleAI.R
│
├── rsconnect/
│   Shiny deployment metadata
│
└── README.md
```

## Experimental Conditions (High-Level)

Each file in the `experiments/` directory represents a **self-contained behavioral manipulation** applied to the same core decision-making task.

- **Baseline**  
  No behavioral nudges or additional informational cues.

- **Decoy Effects**  
  Presence or absence of dominated alternatives to test context-dependent preferences.

- **Middle Option Bias**  
  Central tendency preferences when an intermediate option is available.

- **Scarcity**  
  Limited availability framing designed to induce urgency effects.

- **Framing Effects**  
  Gain versus loss framing of equivalent outcomes.

- **Status Quo Bias**  
  Persistence of default or previously selected options.

- **Anchoring**  
  Influence of initial reference values on subsequent decisions.

- **Herd Effects**  
  Exposure to social signals indicating the behavior of other participants.

- **AI-Augmented Conditions**  
  Comparison of **neutral** versus **biased** AI-generated forecasts and signals.

Confidence elicitation is implemented via a **dedicated modal component**, presented after decision-making in selected conditions.

---

## Development Status

- **Core experimental logic**: In progress  
- **Data logging**: Functional  
- **Testing coverage**: Partial  
- **UI/UX refinement**: Ongoing  
- **Scalability optimization**: Planned  

---

## Future Work

Planned extensions include:

- Full test coverage for all experimental conditions  
- Improved handling of concurrent users  
- Alignment with preregistration and replication standards  

---

## License

To be defined.  

