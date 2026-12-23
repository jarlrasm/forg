import { readFileSync } from 'node:fs';
import { pathToFileURL } from 'node:url';

const escape = (s, attr) => {
  const e = s.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
  return attr ? e.replaceAll('"', '&quot;') : e;
};

let moved = 0;

class Node {
  parent = null;
  get parentNode() { return this.parent; }
  get nextSibling() {
    if (!this.parent) return null;
    const siblings = this.parent.children;
    return siblings[siblings.indexOf(this) + 1] ?? null;
  }
  remove() {
    if (!this.parent) return;
    const siblings = this.parent.children;
    siblings.splice(siblings.indexOf(this), 1);
    this.parent = null;
  }
  replaceWith(node) {
    const p = this.parent;
    if (!p) return;
    node.remove();
    p.children[p.children.indexOf(this)] = node;
    node.parent = p;
    this.parent = null;
  }
}

class Text extends Node {
  constructor(data) { super(); this.data = data; }
  get outerHTML() { return escape(this.data, false); }
}

class Element extends Node {
  constructor(tag) { super(); this.tagName = tag; this.attributes = new Map(); this.children = []; this.listeners = {}; }
  setAttribute(name, value) { this.attributes.set(name, String(value)); }
  removeAttribute(name) { this.attributes.delete(name); }
  getAttribute(name) { return this.attributes.get(name) ?? null; }
  appendChild(child) { child.remove(); this.children.push(child); child.parent = this; return child; }
  insertBefore(child, before) {
    if (child.parent) moved++;
    child.remove();
    const at = before ? this.children.indexOf(before) : this.children.length;
    this.children.splice(at, 0, child);
    child.parent = this;
    return child;
  }
  replaceChildren(...nodes) {
    for (const c of this.children) c.parent = null;
    this.children = [];
    for (const n of nodes) this.appendChild(n);
  }
  addEventListener(type, f) { (this.listeners[type] ??= []).push(f); }
  dispatchEvent(event) { for (const f of this.listeners[event.type] ?? []) f(event); }
  matches(selector) {
    if (selector.startsWith('#')) return this.getAttribute('id') === selector.slice(1);
    if (selector.startsWith('.')) return (this.getAttribute('class') ?? '').split(/\s+/).includes(selector.slice(1));
    return this.tagName === selector;
  }
  *elements() {
    yield this;
    for (const c of this.children) if (c instanceof Element) yield* c.elements();
  }
  querySelector(selector) {
    for (const e of this.elements()) if (e.matches(selector)) return e;
    return null;
  }
  get outerHTML() {
    const attrs = [...this.attributes].map(([k, v]) => ` ${k}="${escape(v, true)}"`).join('');
    return `<${this.tagName}${attrs}>${this.children.map((c) => c.outerHTML).join('')}</${this.tagName}>`;
  }
}

const body = new Element('body');
const root = body.appendChild(new Element('div'));
root.setAttribute('id', 'root');

let created = 0;
globalThis.document = {
  body,
  querySelector: (s) => body.querySelector(s),
  createElement: (tag) => (created++, new Element(tag)),
  createTextNode: (data) => (created++, new Text(data)),
};
const show = () => {
  console.log(`${body.outerHTML} (${created} new nodes${moved ? `, ${moved} moved` : ''})`);
  created = 0;
  moved = 0;
};

const nodeFetch = globalThis.fetch;
globalThis.fetch = async (url, init = {}) => {
  if (!String(url).startsWith('/')) return nodeFetch(url, init);
  const method = init.method ?? 'GET';
  const text = init.body instanceof Uint8Array ? new TextDecoder().decode(init.body) : init.body;
  const headers = [...new Headers(init.headers ?? [])].map(([k, v]) => `${k}: ${v}`);
  console.log(`fetch ${method} ${url}${text ? ` body=${text}` : ''}${headers.length ? ` [${headers.join(', ')}]` : ''}`);
  if (url === '/missing') return new Response('not here', { status: 404 });
  return new Response(`${method} ${url}${text ? ` ${text}` : ''}`, { status: 200 });
};
const args = process.argv.slice(2);
if (args.includes('--no-jspi')) {
  delete WebAssembly.Suspending;
  delete WebAssembly.promising;
}
const [moduleFile, eventsFile] = args.filter((a) => a !== '--no-jspi');
await import(pathToFileURL(moduleFile).href);
if (eventsFile === '--no-page') process.exit(0);
show();

const events = eventsFile ? readFileSync(eventsFile, 'utf8').split('\n').filter((l) => l.trim() !== '') : [];
const checks = { check: true, uncheck: false };
for (const line of events) {
  const [verb, selector, ...rest] = line.split(' ');
  if (verb === 'wait') {
    console.log(`> ${line}`);
    await new Promise((resolve) => setTimeout(resolve, Number(selector)));
    show();
    continue;
  }
  const type = verb in checks ? 'change' : verb;
  const target = [...body.elements()].find((e) => e.matches(selector) && e.listeners[type]);
  console.log(`> ${line}`);
  if (!target) {
    console.log(`nothing matches ${selector} and listens for ${type}`);
    continue;
  }
  if (type === 'input' || (type === 'change' && !(verb in checks))) target.value = rest.join(' ');
  if (verb in checks) target.checked = checks[verb];
  let prevented = false;
  target.dispatchEvent({ type, target, key: rest.join(' '), preventDefault: () => { prevented = true; } });
  if (prevented) console.log('(default prevented)');
  show();
}
