// Runs the WebLLM engine off the main thread so the page stays responsive.
// Plain JavaScript (not compiled): it only hands messages to WebLLM's handler.
// Keep the version in step with naranjo.llm/webllm-version.
import { WebWorkerMLCEngineHandler } from "https://esm.run/@mlc-ai/web-llm@0.2.89";

const handler = new WebWorkerMLCEngineHandler();
self.onmessage = (msg) => handler.onmessage(msg);
