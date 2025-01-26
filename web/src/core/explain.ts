/**
 * What `glados --explain` prints: the tokens, the syntax tree, the bytecode and the steps of
 * the virtual machine. Read with checks, so that the page never shows half of a document.
 */
import { isNumber, isObject, isString } from "./json";

export interface Token {
  line: number;
  column: number;
  kind: string;
  text: string;
}

export interface TreeNode {
  label: string;
  line: number;
  column: number;
  children: TreeNode[];
}

export interface Instruction {
  op: string;
  note: string;
  line: number;
  column: number;
}

export interface FunctionCode {
  index: number;
  name: string;
  params: number;
  locals: string[];
  captures: string[];
  code: Instruction[];
}

export interface Step {
  calls: { function: string; index: number; ip: number }[];
  stack: string[];
  locals: [string, string | null][];
  instruction: string | null;
  line: number;
  column: number;
  globals: [string, string][];
  printed: string;
  error: string | null;
}

export interface Explanation {
  tokens: Token[];
  tree: TreeNode | null;
  functions: FunctionCode[] | null;
  steps: Step[] | null;
  complete: boolean;
  error: { stage: string; line: number; column: number; text: string } | null;
}

const strings = (v: unknown): string[] | null => (Array.isArray(v) && v.every(isString) ? v : null);

function token(v: unknown): Token | null {
  return isObject(v) && isNumber(v.line) && isNumber(v.column) && isString(v.kind) && isString(v.text) ? { line: v.line, column: v.column, kind: v.kind, text: v.text } : null;
}

function tree(v: unknown): TreeNode | null {
  if (!isObject(v) || !isString(v.label) || !isNumber(v.line) || !isNumber(v.column) || !Array.isArray(v.children)) return null;
  const children = v.children.map(tree);
  return children.every((c): c is TreeNode => c !== null) ? { label: v.label, line: v.line, column: v.column, children } : null;
}

function functionCode(v: unknown): FunctionCode | null {
  if (!isObject(v) || !isNumber(v.index) || !isString(v.name) || !isNumber(v.params) || !Array.isArray(v.code)) return null;
  const locals = strings(v.locals);
  const captures = strings(v.captures);
  const code = v.code.map((i: unknown) => (isObject(i) && isString(i.op) && isString(i.note) && isNumber(i.line) && isNumber(i.column) ? { op: i.op, note: i.note, line: i.line, column: i.column } : null));
  if (locals === null || captures === null || !code.every((i): i is Instruction => i !== null)) return null;
  return { index: v.index, name: v.name, params: v.params, locals, captures, code };
}

function pair<T>(v: unknown, second: (x: unknown) => x is T): [string, T] | null {
  return Array.isArray(v) && v.length === 2 && isString(v[0]) && second(v[1]) ? [v[0], v[1]] : null;
}

function step(v: unknown): Step | null {
  if (!isObject(v) || !Array.isArray(v.calls) || !isNumber(v.line) || !isNumber(v.column) || !isString(v.printed)) return null;
  const stack = strings(v.stack);
  const calls = v.calls.map((c: unknown) => (isObject(c) && isString(c.function) && isNumber(c.index) && isNumber(c.ip) ? { function: c.function, index: c.index, ip: c.ip } : null));
  const locals = Array.isArray(v.locals) ? v.locals.map((l: unknown) => pair(l, (x): x is string | null => x === null || isString(x))) : null;
  const globals = Array.isArray(v.globals) ? v.globals.map((g: unknown) => pair(g, isString)) : null;
  if (stack === null || locals === null || globals === null || !calls.every((c) => c !== null) || !locals.every((l) => l !== null) || !globals.every((g) => g !== null)) return null;
  const instruction = isString(v.instruction) ? v.instruction : null;
  const error = isString(v.error) ? v.error : null;
  return { calls: calls as Step["calls"], stack, locals: locals as Step["locals"], instruction, line: v.line, column: v.column, globals: globals as Step["globals"], printed: v.printed, error };
}

/** The document, or null when it is not one `glados --explain` writes. */
export function parseExplanation(text: string): Explanation | null {
  let raw: unknown;
  try {
    raw = JSON.parse(text);
  } catch {
    return null;
  }
  if (!isObject(raw) || !Array.isArray(raw.tokens)) return null;
  const tokens = raw.tokens.map(token);
  if (!tokens.every((t): t is Token => t !== null)) return null;
  const functions = isObject(raw.bytecode) && Array.isArray(raw.bytecode.functions) ? raw.bytecode.functions.map(functionCode) : null;
  if (functions !== null && !functions.every((f): f is FunctionCode => f !== null)) return null;
  const trace = isObject(raw.trace) && Array.isArray(raw.trace.steps) ? raw.trace : null;
  const steps = trace === null ? null : (trace.steps as unknown[]).map(step);
  if (steps !== null && !steps.every((s): s is Step => s !== null)) return null;
  const error = isObject(raw.error) && isString(raw.error.stage) && isNumber(raw.error.line) && isNumber(raw.error.column) && isString(raw.error.text) ? { stage: raw.error.stage, line: raw.error.line, column: raw.error.column, text: raw.error.text } : null;
  return {
    tokens,
    tree: raw.tree === null ? null : tree(raw.tree),
    functions: functions as FunctionCode[] | null,
    steps: steps as Step[] | null,
    complete: trace !== null && trace.complete === true,
    error,
  };
}
