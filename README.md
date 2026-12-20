# Naranjo Assistant

A demo that applies the **Naranjo adverse drug reaction probability scale** to a free-text case narrative, using a small language model that runs **entirely in the visitor's browser** (WebGPU via [WebLLM](https://github.com/mlc-ai/web-llm)). It's written in **ClojureScript** with **Reagent**, built with shadow-cljs, and deployed to GitHub Pages by a GitHub Actions workflow.

**Live demo:** `https://<your-username>.github.io/naranjo-assistant/`

## How it works

- **The model reads, code scores, the reviewer decides.** For each of Q2–Q10 the model proposes Yes / No / Don't know and cites the numbered sentences it relied on. The score and category are calculated in code, and every answer can be changed by the reviewer.
- **Built for slow hardware ("lean" design).**
  - The narrative's sentences are numbered, and answers cite sentence numbers rather than copying text: a few tokens per answer.
  - The questions are asked as one growing conversation, so WebLLM reads the narrative once and keeps it in its cache.
  - Written reasoning is produced only when the reviewer clicks **Double-check** on an answer. That sends one more request: the model takes a fresh look at that answer (with what the answer means and any label findings), replies AGREE or DISAGREE, and gives two or three sentences of reasons. It never changes the answer. It's a second look by the same model, not the reasoning behind the original answer, so agreement is mild reassurance and disagreement, shown as a flag, is the useful signal.
  - Q6 (placebo) and Q7 (drug level) are answered Don't know by rule when the narrative mentions neither.
- **Evidence rule.** A Yes or No that cites no valid sentence is set to Don't know and flagged. Cited sentences are highlighted in the narrative.
- **Q1 from the FDA label.** "Previous conclusive reports" can't be judged from a narrative, so the app fetches the drug's label from [openFDA](https://open.fda.gov/apis/drug/label/) and searches its safety sections for the event, with the model suggesting label-style synonyms first.
  - A class name such as "influenza vaccine" or "flu vaccine" is searched across all matching products ("listed on 3 of 4 FDA labels"). Matching ignores accents and hyphens (Guillain-Barré = Guillain Barre).
  - The drug field can list several products separated by commas: the first is the suspect that is scored, and the others' labels are checked too. If another product's label lists the event, Q5 (alternative causes) gets a note. The model is told which product is the suspect and which were also given.
  - **Vaccines:** openFDA has no vaccine labels, and DailyMed (which has them) can't be called from a web page. So the deploy workflow downloads every DailyMed vaccine label (`scripts/build_vaccine_labels.py`, document type 53404-0) and publishes the safety sections as `data/vaccine-labels.json`, refreshed weekly. The app searches it for anything that looks like a vaccine, and for any name openFDA doesn't know (brand names like SHINGRIX). If DailyMed is down at build time, the site still deploys and vaccine lookups say the file is missing.
  - If no label is found, the panel links to a DailyMed search.
- **Other evidence, never scored.** Below the labels, the panel shows how many PubMed case reports mention the suspect and the event (NCBI E-utilities, with a link to the search), and for drugs, how many FAERS reports list the drug and include the event (openFDA). For vaccines it links to VAERS on CDC WONDER instead, since FAERS doesn't cover vaccines and VAERS has no query service a page can use. Spontaneous report counts are unverified and depend on how widely a drug is used, so they're labelled as context only. Published case reports are what Q1 actually asks about.
- **Will it run here?** A tab that checks WebGPU, half-precision support, GPU details, memory, whether the model files and code can be downloaded from this network, and whether the browser has a built-in AI model. Then it runs a timed speed test. **Copy report** gives a text summary to send to IT.
- **Privacy.** By default the model runs on the user's GPU. The only network calls are the one-time model download (cached afterwards) and the label and evidence lookups (openFDA, PubMed), which send the drug name and event terms only, never case text.
- **Optional cloud models.** For comparison, the app can also use Claude (Anthropic API) or any OpenAI-compatible server with the user's own key. See [Cloud models](#cloud-models-optional).
- **Real-world examples.** Besides the 12 synthetic cases with reference answers, the example menu has six unscored reports from VAERS (public-domain US data), to show how the app copes with real, messier text.

## Code layout

```
src/naranjo/
  core.cljc       the scale: questions, points, scoring, categories
  sentences.cljc  splitting a narrative into numbered sentences
  lean.cljc       the lean prompts, Q6/Q7 rules, the evidence rule
  verify.cljc     quote checking (used by the original prompt design in the eval)
  label.cljc      searching an FDA label for the event; deciding Q1
  prompts.cljc    suggested models; the original prompt design (kept for comparison)
  cases.edn       synthetic test cases (inlined at compile time by cases.cljs)
  real_cases.edn  six real VAERS reports, unscored, with their VAERS IDs
  cloud.cljc      cloud engines' pure parts: request bodies, responses, cost
  cloud_engine.cljs  Claude and OpenAI-compatible engines (fetch from the browser)
  casefile.cljs   reading private test-case files (JSON/EDN)
  reply.cljs      reading JSON out of a model reply
  llm.cljs        WebLLM engine (+ mock engine), assessing a case, Double-check
  label_api.cljs  label lookups (openFDA, vaccine file) and PubMed/FAERS counts
  evidence.cljc   PubMed and FAERS query builders (context, not scored)
  benchmark.cljs  benchmark runner, run storage, JSON/Markdown export
  app.cljs        Reagent UI
public/
  index.html, css/style.css, worker.js (WebLLM web worker), data/results.json
  data/vaccine-labels.json   built by the deploy workflow (not in the repository)
scripts/
  build_vaccine_labels.py    downloads vaccine labels from DailyMed (stdlib Python)
  test_build_vaccine_labels.py  offline test of its parser
test/naranjo/     cljs.test unit tests
eval/             offline evaluation against a local model server (nbb)
```

The `.cljc` namespaces are plain Clojure with no browser dependencies, so the same code runs in the app, the tests and the offline evaluation.

WebLLM isn't bundled. It's loaded at runtime with a dynamic `import()` from a pinned CDN URL (`naranjo.llm/webllm-version` and `public/worker.js`, currently `0.2.89`). The build output is an ES module (`:target :esm`).

## Develop

Requires Node 18+ and Java 11+ (Java 21 recommended).

```bash
npm install
npm run dev          # shadow-cljs watch; open http://localhost:8000 (hot reload)
npm test             # cljs.test unit tests on Node
npm run release      # optimised build into public/js/
```

To try the interface without a GPU, open `http://localhost:8000/?mock`. Answers then come from a scripted stand-in that returns the reference answers for the built-in examples. It's for UI testing only, and a banner says so.

For REPL-driven work, connect your editor to shadow-cljs's nREPL (`npx shadow-cljs watch app`, then select the `:app` build). With a model loaded in the browser you can call `naranjo.llm/assess-question` directly and iterate on prompts in `naranjo.prompts`.

## Deploy to GitHub Pages

1. Create a repository (e.g. `naranjo-assistant`) and push to `main`.
2. In the repository, go to **Settings → Pages → Build and deployment** and set Source to **GitHub Actions**.
3. Every push to `main` then runs `.github/workflows/pages.yml`: install, unit tests, release build, deploy. The site appears at `https://<username>.github.io/<repo>/`.

To host it on your own site instead, run `npm run release` and copy the `public/` folder.

## Models

The default is **Qwen3.5 4B**, the most accurate model in the offline evaluation (`eval/RESULTS.md`). **Qwen3.5 2B** is the lighter option for machines with 8 GB of memory: its mistakes were mostly a cautious Don't know. The selector also offers Qwen3 4B and larger models, plus every other model in WebLLM's prebuilt list (marked "not evaluated"). Qwen3 1.7B is left out of the suggestions because it answered Yes too readily. The f16 or f32 build is chosen automatically depending on the GPU.

Licences for every model and component are listed in [MODEL-LICENSES.md](MODEL-LICENSES.md). The suggested Qwen models are Apache 2.0, Phi-3.5 is MIT, and Llama 3.2 has Meta's custom community licence.

## Cloud models (optional)

Choose **Claude (Anthropic API)** or **OpenAI-compatible server** at the bottom of the model menu and click **Connect**.

- **Claude:** you need an API key from [console.anthropic.com](https://console.anthropic.com). API use is billed separately from Claude chat plans. The page calls `api.anthropic.com` directly, using the `anthropic-dangerous-direct-browser-access` header, which is meant for users bringing their own key. Models offered: Haiku 5.5, Sonnet 5.5, Opus 5.5 and Fable 5.2. The menu shows a rough cost per case, and the app shows an estimate after each case and per benchmark run.
- **OpenAI-compatible:** you supply a server address, model ID and (if needed) a key. This covers OpenRouter, a company gateway, or Ollama or LM Studio on your own computer. A local server must allow requests from the page's origin; for Ollama, set `OLLAMA_ORIGINS`. Servers that reject JSON-schema output fall back to JSON requested in the prompt.
- **Fair comparison:** by default cloud models get the same lean prompts as the local models. For Claude, thinking is switched off where the model allows it (Haiku, Sonnet) and effort is set to low where it doesn't (Opus, Fable). The **reason before answering** option lets Claude think first, which is slower and costs more.
- **Data and keys:**
  - The privacy label at the top of the page changes to show where case text is going.
  - Connecting requires ticking a box confirming that only synthetic, de-identified or approved cases will be sent. The confirmation applies to each destination separately.
  - The key is kept in memory only, unless **Remember the key** is ticked. A remembered key is readable by every page on the same origin, which on GitHub Pages means all of the account's sites. Use a dedicated key with a spending limit.
  - Server addresses and model choices are remembered; keys aren't, unless you ask.

## Benchmark (no expert annotation needed)

`src/naranjo/cases.edn` holds 12 synthetic cases written *backwards*: the answer to each question was chosen first, then a narrative was written to fit, so the correct answers are known by construction. Where a question is genuinely ambiguous, more than one answer is accepted. Between them the cases cover every scoring answer, and they use varied styles: discharge summary, call-centre shorthand, consumer email, social media post.

The **Benchmark** tab runs the selected model over all cases and reports:
- accuracy per question,
- the share of cases that land in the same category as the reference,
- the mean score error,
- how often the model's Yes/No quotes are actually in the text,
- accuracy before and after the quote rule.

**Your own test cases:** **Load your own…** reads a JSON or EDN file of cases in the browser. Nothing is uploaded, so the file can hold cases you can't publish, such as company cases or licensed corpora. The expected format is shown in the app.

**Publishing results:** run the benchmark for each model and mode, click **Download JSON** for each run, then paste the run objects into the array in `public/data/results.json` and commit. Published runs appear in the "Runs compared" table for every visitor. **Copy as Markdown** gives a table for this README.

**Adding cases:** add maps to `cases.edn`, with `:truth` mapping each question number to a vector of acceptable answers (the first is canonical). Read each narrative yourself to check it supports the answers.

## Offline quality evaluation

`eval/` runs the synthetic cases against any OpenAI-compatible local endpoint (llama.cpp's `llama-server`, Ollama, LM Studio). It uses the same `.cljc` scoring and prompt code as the app, plus [nbb](https://github.com/babashka/nbb) to run ClojureScript on Node without a build:

```bash
llama-server -m Qwen3.5-4B-Q4_K_M.gguf --jinja -c 4096 --cache-ram 256 --port 8080 &
npx nbb --classpath src:eval eval/naranjo_eval.cljs --label Qwen3.5-4B --mode lean-chain
npx nbb --classpath src:eval eval/summarise.cljs eval/results src/naranjo/cases.edn
```

See `eval/RESULTS.md` for the December 2026 results. In short: Qwen3.5 4B with the lean design (`src/naranjo/lean.cljc`) got 95–96% of answers right. The browser app uses the `lean-chain` form (questions as one conversation), which scored 95%, with every case in the right category.

## Requirements

For local models, a browser with WebGPU: recent Chrome or Edge on desktop is the most reliable. The default model downloads about 2–3.5 GB on first use. Without WebGPU, cloud models, the examples and manual scoring still work.

## Limitations

- Naranjo was designed for clinical settings. In spontaneous reports, Q6–Q8 are usually Don't know, which pulls scores toward "possible". Many PV teams use WHO-UMC categories instead.
- Benchmark cases are synthetic and tidier than real reports, so expect real-world accuracy to be lower. The VAERS examples are real but have no reference answers. VAERS reports are unverified, and a report doesn't mean the vaccine caused the event.
- The cloud engines were tested against simulated API responses. Run a small benchmark with your own key before relying on them.
- Not a medical device. Not for clinical or regulatory decisions. Don't enter identifiable patient data.

## Reference

Naranjo CA, Busto U, Sellers EM, et al. A method for estimating the probability of adverse drug reactions. *Clin Pharmacol Ther.* 1981;30(2):239–245. Question wording in the app is paraphrased.
