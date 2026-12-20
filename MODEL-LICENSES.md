# Models, data and licences

What the Naranjo Assistant uses, and under what terms. Checked 20 December 2026 against each model's Hugging Face page and the licence texts linked below.

**Not legal advice.** Licence terms change, and how they apply to you depends on your use and organisation. For any use beyond a personal demo, have your legal or procurement team review the actual licence texts.

## Local models (run in the browser)

The app downloads pre-compiled browser builds made by the MLC project (`mlc-ai/...-MLC` on Hugging Face). Those repositories state no licence of their own. They're conversions of the original models, so the original model's licence is the one that applies.

| Model in the app | Maker | Licence | Key terms | Our evaluation |
|---|---|---|---|---|
| **Qwen3.5 4B** (recommended) | Alibaba (Qwen team) | Apache 2.0 | Permissive: commercial use, modification and redistribution allowed. Keep the licence and notices. Includes a patent grant. | 95–96% correct |
| **Qwen3.5 2B** (lite) | Alibaba (Qwen team) | Apache 2.0 | As above | 83–84% correct |
| Qwen3 4B | Alibaba (Qwen team) | Apache 2.0 | As above | 90% correct |
| Qwen3.5 9B, Qwen3 8B | Alibaba (Qwen team) | Apache 2.0 | As above | Not evaluated |
| Llama 3.2 3B | Meta | Llama 3.2 Community License (custom) | See below | Not evaluated |
| Phi-3.5 mini | Microsoft | MIT | Permissive: keep the copyright and licence notice | Not evaluated |
| Others under "All WebLLM models" | Various | Varies | Not reviewed. Check each model card before use. (Gemma, for example, has Google's own Gemma Terms of Use.) | Not evaluated |

**Llama 3.2 Community License, key terms:**
- Companies whose products had more than 700 million monthly active users when Llama 3.2 was released must request a separate licence from Meta.
- If you *distribute* the model, or a product containing it, you must include a copy of the licence and prominently display "Built with Llama".
- Use must comply with Meta's Acceptable Use Policy, which the licence incorporates.

This app doesn't distribute Llama itself: the user's browser downloads it from Hugging Face, where Meta gates the original weights behind accepting the licence. Even so, if you make Llama a default or recommended option, have legal read the licence first.

**Where the model comes from.** Some organisations restrict AI models developed by companies in certain countries, as a matter of policy, regardless of licence. The Qwen models are developed by Alibaba. If that matters at your organisation, Phi (Microsoft, MIT) and Llama (Meta) are alternatives. Neither has been evaluated on this task yet.

## Cloud models (optional, with your own API key)

| Option | Terms that apply | Notes |
|---|---|---|
| Claude (Anthropic API) | Anthropic's Commercial Terms of Service and Usage Policy, accepted when you create a Claude Console account | API inputs and outputs aren't used for model training by default, and are deleted from Anthropic's systems within 30 days unless otherwise agreed. API access is billed separately from Claude chat plans. |
| OpenAI-compatible endpoint (OpenRouter, Ollama, LM Studio, a company gateway…) | The provider's terms, plus the licence of whichever model it serves | With Ollama or LM Studio the model runs on your own machine. With hosted services, case text goes to that provider. |

## Software

| Component | Licence |
|---|---|
| WebLLM (`@mlc-ai/web-llm`), loaded at runtime | Apache 2.0 |
| Reagent, promesa (ClojureScript libraries) | MIT, MPL-2.0 |
| React | MIT |
| llama.cpp (used only for the offline evaluation) | MIT |
| This app's own code | No licence chosen yet. Add a `LICENSE` file (e.g. MIT or Apache 2.0) before inviting others to reuse it. |

## Data

| Data | Source | Licence / status |
|---|---|---|
| Synthetic test cases (`cases.edn`) | Written for this project. Fictional patients. | Part of this project |
| Real-world examples (`real_cases.edn`) | US Vaccine Adverse Event Reporting System (VAERS), symptom text of six reports, taken from the Hugging Face dataset `chrisvoncsefalvay/vaers-outcomes` | VAERS data is published by the US government (CDC and FDA) and is in the public domain. The Hugging Face compilation is labelled Apache 2.0. Each example carries its VAERS ID, so it can be checked against the official VAERS data files. |
| FDA drug labels (Q1 lookup) | openFDA | Public domain; openFDA terms of service apply |
| FDA vaccine labels (Q1 lookup) | DailyMed (US National Library of Medicine), downloaded when the site is deployed | US government data; DailyMed's terms apply. Label text is published by FDA. |
| PubMed case report counts | NCBI E-utilities | Counts and links only; no abstracts are stored or shown. NCBI usage guidelines apply. |
| FAERS report counts | openFDA drug adverse events | Public domain; openFDA terms of service apply |
