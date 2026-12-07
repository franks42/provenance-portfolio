#!/usr/bin/env node
// Local MCP server (stdio, no dependencies) with one read-only tool: the portfolio
// tree, for Claude Desktop and other MCP clients. It runs a command that prints the
// tree and accepts --activity; the addresses are that command's business (e.g. a
// script that reads them from the macOS Keychain and calls bin/portfolio.cljs).
//
//   node bin/portfolio-mcp.mjs /path/to/command
import { execFile } from "node:child_process";
import { createInterface } from "node:readline";

const command = process.argv[2];
if (!command) {
  console.error("Usage: node portfolio-mcp.mjs COMMAND");
  process.exit(2);
}

const TIMEOUT_MS = 180_000;
const VERSIONS = ["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"];

const TOOL = {
  name: "provenance_portfolio",
  title: "Figure / Provenance portfolio",
  description:
    "The user's current Figure Markets and Provenance Blockchain holdings (HASH, staking, vesting, " +
    "Democratized Prime lending, FGRS stock, YLDS, cash and crypto), read live from the chain and valued in USD. " +
    "Use it when asked about Figure, Provenance, HASH or Prime, or to include them in total net worth. " +
    "Takes 10-60 seconds. Use the 'Portfolio' total: 'All accounts' restates the same holdings, and 'free to move' " +
    "and 'vesting schedule' restate parts of them, so never add those. Unvested HASH is included in the total. " +
    "'INCOMPLETE' means some data failed to load and totals may be too low: say so.",
  inputSchema: {
    type: "object",
    properties: {
      activity: { type: "boolean", description: "Also list each account's recent transactions (slower). Default false." },
    },
    additionalProperties: false,
  },
  annotations: { readOnlyHint: true, destructiveHint: false, idempotentHint: true, openWorldHint: true },
};

// Only the last 4 characters of an address leave this machine's output.
const redact = (s) => s.replace(/\b((?:pb|tp)1)[02-9ac-hj-np-z]{34,}([02-9ac-hj-np-z]{4})\b/g, "…$2");

function runTool(args) {
  // Apps started from the Dock get a minimal PATH; add this node's directory (npx, nbb) and system tools.
  const PATH = [process.execPath.replace(/\/[^/]*$/, ""), "/opt/homebrew/bin", "/usr/local/bin", "/usr/bin", "/bin",
                process.env.PATH].filter(Boolean).join(":");
  return new Promise((resolve) => {
    const child = execFile(command, args?.activity === true ? ["--activity"] : [],
      { timeout: TIMEOUT_MS, maxBuffer: 10 * 1024 * 1024, env: { ...process.env, PATH } },
      (err, stdout, stderr) => {
        const text = err
          ? (err.killed ? "Timed out; macOS may be waiting for Keychain permission." : "Failed.") + "\n" + (stderr || err.message)
          : stdout;
        resolve({ content: [{ type: "text", text: redact(text).trim() }], isError: Boolean(err) });
      });
    child.stdin?.end();
  });
}

async function handle({ method, params }) {
  switch (method) {
    case "initialize":
      return {
        protocolVersion: VERSIONS.includes(params?.protocolVersion) ? params.protocolVersion : VERSIONS[0],
        capabilities: { tools: {} },
        serverInfo: { name: "provenance-portfolio", version: "0.4.1" },
      };
    case "ping": return {};
    case "tools/list": return { tools: [TOOL] };
    case "tools/call":
      if (params?.name !== TOOL.name) throw { code: -32602, message: "Unknown tool" };
      return runTool(params.arguments);
    default: throw { code: -32601, message: "Method not found" };
  }
}

const send = (m) => process.stdout.write(JSON.stringify({ jsonrpc: "2.0", ...m }) + "\n");

const rl = createInterface({ input: process.stdin });
rl.on("line", async (line) => {
  if (!line.trim()) return;
  let msg;
  try { msg = JSON.parse(line); } catch { return send({ id: null, error: { code: -32700, message: "Parse error" } }); }
  if (msg?.id === undefined || !msg.method) return; // notification or response
  try { send({ id: msg.id, result: await handle(msg) }); }
  catch (e) { send({ id: msg.id, error: { code: e.code ?? -32603, message: e.message ?? "Internal error" } }); }
});
rl.on("close", () => process.exit(0));
