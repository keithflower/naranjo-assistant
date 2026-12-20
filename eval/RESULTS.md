# Offline quality evaluation (December 2026)

**Question:** can a small local model answer the Naranjo questions well enough, fast enough, for a browser app on commodity laptops?

**Setup**
- 12 synthetic cases (`src/naranjo/cases.edn`), with correct answers known by construction. Q2–Q10 are scored; Q1 comes from the FDA label.
- Models: 4-bit GGUF builds (Q4_K_M) run with llama.cpp `llama-server` on a 2-core cloud CPU with no GPU. These are the same models WebLLM ships, though its 4-bit builds (q4f16) are packaged differently, so expect small differences.
- Temperature 0; thinking off; answers constrained to a JSON schema.
- Prompt designs (`src/naranjo/lean.cljc`):
  - **lean-per-q:** numbered sentences; evidence cited by sentence number; no free-text reasoning; Q6/Q7 put to the model only when the narrative mentions a placebo or drug level; one call per question, with the narrative as a shared, cached prefix.
  - **lean-chain:** as lean-per-q, but the questions are asked as one growing conversation (q2, a2, q3, a3…). This is the form the browser app uses, because WebLLM only reuses its cache when a request continues the previous conversation.
  - **lean-all:** the same, but all questions in one call.
- Run with `eval/naranjo_eval.cljs`, summarised with `eval/summarise.cljs`.
- "Category" counts a case as agreeing if the predicted category is reachable from the accepted answers. Two cases accept answers worth different points.

## Results

| Model | Mode | Correct | Category | Score err | Q2 | Q3 | Q4 | Q5 | Q6 | Q7 | Q8 | Q9 | Q10 | Calls | Prompt tok | Output tok | s/case (2-core CPU) |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| Qwen3-4B-Q4_K_M | lean-all | **91%** | 92% | 0.7 | 92% | 83% | 92% | 83% | 92% | 92% | 92% | 100% | 92% | 1.0 | 907 | 170 | 65.3 |
| Qwen3.5-4B-Q4_K_M | lean-all | **87%** | 92% | 1.2 | 75% | 67% | 92% | 67% | 100% | 100% | 100% | 100% | 83% | 1.0 | 763 | 164 | 57.0 |
| Qwen3-1.7B-Q4_K_M | lean-all | **80%** | 58% | 2.3 | 92% | 92% | 92% | 25% | 92% | 92% | 83% | 92% | 58% | 1.0 | 907 | 122 | 23.3 |
| Qwen3.5-2B-Q4_K_M | lean-all | **74%** | 42% | 2.3 | 67% | 67% | 42% | 50% | 92% | 92% | 92% | 83% | 83% | 1.0 | 1042 | 183 | 30.2 |
| Qwen3.5-4B-Q4_K_M | lean-chain | **95%** | 100% | 0.3 | 100% | 100% | 100% | 92% | 100% | 100% | 100% | 83% | 83% | 7.3 | 1327 | 102 | 62.9 |
| Qwen3.5-2B-Q4_K_M | lean-chain | **84%** | 83% | 1.3 | 67% | 100% | 92% | 33% | 92% | 92% | 92% | 100% | 92% | 7.3 | 1381 | 167 | 92.5 |
| Qwen3.5-4B-Q4_K_M | lean-per-q | **96%** | 92% | 0.4 | 100% | 92% | 83% | 100% | 100% | 100% | 100% | 100% | 92% | 7.3 | 1232 | 101 | 52.6 |
| Qwen3-4B-Q4_K_M | lean-per-q | **90%** | 100% | 0.8 | 92% | 83% | 83% | 75% | 100% | 92% | 92% | 100% | 92% | 7.3 | 1059 | 112 | 43.5 |
| Qwen3.5-2B-Q4_K_M | lean-per-q | **83%** | 83% | 1.2 | 67% | 92% | 83% | 33% | 100% | 92% | 100% | 92% | 92% | 7.3 | 1232 | 167 | 31.6 |
| Qwen3-1.7B-Q4_K_M | lean-per-q | **80%** | 42% | 2.6 | 92% | 83% | 75% | 50% | 92% | 92% | 67% | 92% | 75% | 7.3 | 1059 | 117 | 23.5 |

**Prompt tok** = prompt tokens actually processed per case, after cache reuse. **Output tok** = tokens generated per case. Both are hardware-independent, so they're the basis for estimating speed on other machines.

## Findings

1. **Qwen3.5 4B with one question per call is the best combination:** 96% of answers correct, Q5 (alternative causes) 100%, mean score error 0.4 points.
   - Its remaining errors are mostly reading "not restarted" as a No on Q4 rather than Don't know.
   - Qwen3 4B is close behind: 90% correct and every case in the right category.
2. **Asking the questions as one conversation (lean-chain) works as well as asking them separately.**
   - Qwen3.5 4B: 95% correct, 100% of cases in the right category, mean score error 0.3.
   - Qwen3.5 2B: 84% correct.
   - Seeing its earlier answers didn't mislead the model. For Qwen3.5 4B the Q4 "not restarted" mistake disappeared; its remaining errors were mostly Don't know vs No on Q9 and Q10, which mostly don't change the score.
   - This is the design the browser app uses.
3. **One question per call beats all-at-once** for both Qwen3.5 models (2B: 83% vs 74%; 4B: 96% vs 87%), and isn't slower, because writing output dominates the time. For Qwen3 1.7B the two are level (80%), and Qwen3 4B is level too (90% vs 91%).
4. **The 2B-class models fail in opposite directions:**
   - **Qwen3 1.7B** says Yes too readily (16 of 22 errors are a wrong Yes), so only 42% of cases land in the right category.
   - **Qwen3.5 2B** says Don't know too readily. Most of its errors are a Don't know where the right answer was Yes or No, which is safer: those answers score 0 and invite the reviewer to fill them in.
5. **Speed:** about 100–170 output tokens per case. Even on this 2-core CPU, the best design takes 44–53 s per case with the 4B models.

## Estimated time per case on laptops (not measured)

Taken from the token counts above, assuming WebLLM on integrated graphics:
- **Intel Iris Xe class:** roughly 150–300 tok/s prefill and 8–15 tok/s decode for a 4B model, so about **15–25 s per case**.
- **Apple M1/M2:** under 10 s per case.

## A note on running the evaluation

On a machine with 8 GB of memory, start `llama-server` with `--cache-ram 256`. Its default RAM prompt cache (8 GB) ran this machine out of memory part-way through the Qwen3.5 4B conversation-mode run. Qwen3.5's hybrid architecture saves large states. The results above come from the run with the smaller cache.

## Caveats

- **12 cases is a small sample.** One case is about 8 percentage points of category agreement.
- **The cases are synthetic, written by an AI.** Real narratives are messier.
- **WebLLM builds differ slightly from GGUF builds,** and WebLLM's Qwen3.5 support is new. Speed and quality should be confirmed in the browser on a real work laptop.

## Q5 and Explain, now called Double-check (December 2026)

Prompted by a real VAERS report (flu vaccine given with yellow fever and tetanus vaccines, then an upper respiratory infection, then Guillain-Barré syndrome). Q5 was answered Yes (correct: two plausible alternative causes), but Explain argued against it and ended with "Answer: unknown".

**Experiment: let the model use medical knowledge for Q5.** Added one guidance line allowing general knowledge of whether something *mentioned in the narrative* is a recognised cause of the event (`--q5-knowledge yes`). Qwen3.5 4B, lean-chain, 12 synthetic cases:

| Variant | Correct | Category | Score err | Q5 | Q9 | Q10 |
|---|---|---|---|---|---|---|
| Current prompt | 95% | 100% | 0.3 | 92% | 83% | 83% |
| + Q5 knowledge line | 95% | 100% | 0.3 | 92% | 83% | 83% |

Identical answers on every case, and on the VAERS report (Yes both ways). **Not adopted:** no measurable benefit, and it adds tokens. The switch stays in the eval for testing on real cases.

**What did change (in the app):**
- When other products are listed and their FDA labels include the event, Q5 and Explain get that as reference information (marked as coming from labels, not the narrative). Single-drug prompts are unchanged.
- Explain now states what the proposed answer *means*, using the question's own guidance line. Without this, Qwen3.5 4B misread Q5's reversed polarity (Yes = other causes exist): given the label context it replied DISAGREE while its reasoning supported Yes. With it, it agreed for the right reasons, and still disagreed when shown a wrong answer (Q5 = No).
- Explain must start with AGREE or DISAGREE. A disagreement, including a stray trailing "Answer: …", is shown as a flag on the question instead of buried in the text.
