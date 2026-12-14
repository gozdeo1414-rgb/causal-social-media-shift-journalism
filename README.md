# Did the 2022 Twitter/X Overhaul Accelerate Independent Creator Media? A Causal Evaluation

## Executive Summary & Key Findings
Using **562 platform-months** of traffic data (`2020–2025`) from the **Wikimedia REST API**, this investigation applies a **Two-Way Fixed Effects Log Difference-in-Differences (Log-DiD)** and **Event Study** framework comparing independent creator/decentralized platforms (*Substack, Mastodon, Medium, Patreon*) against legacy news outlets (*BBC News, The Guardian, Reuters, Associated Press*):
- **Massive Post-Takeover Surge (+813%):** Following the October–November 2022 Twitter/X takeover and verification overhaul, relative public attention to independent creator platforms jumped by **+2.21 log points** (`+813.2%`, `p < 0.0001`) compared to traditional news organizations.
- **Pre-Trend Acceleration Nuance:** A placebo test assigned in October 2021 detects a smaller baseline growth trend (`+0.55 log points`, `p < 0.001`), confirming that while creator platforms were already growing, the late-2022 social media shock quadrupled the pace of divergence.
- **Legacy News Stability:** Traditional news outlets maintained stable baseline attention, indicating that platform disruption primarily redistributed user curiosity toward decentralized social networks and newsletter ecosystems.

## Visual Evidence
### 1. Independent Creator Platforms vs. Legacy News Outlets (2020–2025)
![Main Shift Chart](visuals/01_media_ecosystem_shift_main.png)
### 2. Quarterly Event Study Estimates
![Event Study](visuals/02_media_event_study_quarters.png)
### 3. Platform-Level Attention Shift (Post-Nov 2022 vs. Pre-Takeover)
![Platform Shift](visuals/03_platform_level_shift.png)

## Methodology
$$\ln(\text{Views}_{it}) = \alpha_i + \lambda_t + \beta (\text{CreatorMedia}_i \times \text{PostTakeover}_t) + \epsilon_{it}$$