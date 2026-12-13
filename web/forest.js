const phrases = JSON.parse(document.getElementById("phrases").textContent);
const pictures = [...document.querySelectorAll("[data-words]")];
const list = document.querySelector("ol");
const title = document.querySelector("h2");
const hint = document.querySelector(".panel p");
const plural = (count, noun) => `${count} ${noun}${count === 1 ? "" : "s"}`;
const root = words => `S-${words}`;
const reset = document.querySelector(".reset");

const last = pictures.at(-1).dataset.words;
let state = { words: last, spell: "verbose", group: "none", node: null, phrase: null };

const listed = view => view.node ?? root(view.words);
const isWhole = view => view.node === null && view.phrase === null;

const stepsOf = view =>
  view.phrase === null
    ? [...new Set(phrases[listed(view)].map(p => p.steps[0]))]
    : phrases[listed(view)][view.phrase].steps;

const nodesOf = steps => steps.flatMap(step => step.split(/[>,]/)).filter(Boolean);

const trace = view => {
  const steps = new Set(stepsOf(view));
  const nodes = new Set([listed(view), ...nodesOf([...steps])]);
  const picture = pictures.find(p => p.dataset.words === view.words);
  picture.classList.toggle("traced", !isWhole(view));
  picture.querySelectorAll(".alt").forEach(e => e.classList.toggle("on", steps.has(e.dataset.alt)));
  picture.querySelectorAll(".node").forEach(e => {
    e.classList.toggle("on", nodes.has(e.dataset.node));
    e.classList.toggle("selected", !isWhole(view) && e.dataset.node === listed(view));
  });
};

const span = ([sym, text]) => {
  const element = document.createElement("span");
  element.className = `sym-${sym}`;
  element.textContent = text;
  return element;
};

const phraseItem = (phrase, index) => {
  const item = document.createElement("li");
  const button = document.createElement("button");
  button.append(...phrase.texts[`${state.spell}-${state.group}`].map(span));
  button.setAttribute("aria-pressed", state.phrase === index);
  button.addEventListener("click", () => update({ phrase: state.phrase === index ? null : index }));
  button.addEventListener("pointerenter", () => trace({ ...state, phrase: index }));
  button.addEventListener("pointerleave", () => trace(state));
  item.append(button);
  return item;
};

const update = change => {
  const focused = [...list.querySelectorAll("button")].indexOf(document.activeElement);
  const scroll = "node" in change ? 0 : list.scrollTop;
  state = { ...state, ...change };
  const node = listed(state);
  const cut = node.lastIndexOf("-");
  const found = phrases[node];
  reset.disabled = isWhole(state);
  pictures.forEach(p => p.hidden = p.dataset.words !== state.words);
  document.querySelectorAll("header [data-key]").forEach(b =>
    b.setAttribute("aria-pressed", state[b.dataset.key] === b.dataset.value));
  title.textContent = `${node.slice(0, cut)}, ${plural(Number(node.slice(cut + 1)), "word")}`;
  hint.textContent = `${plural(found.length, "way")} to build it. Pick one to trace it.`;
  list.replaceChildren(...found.map(phraseItem));
  list.scrollTop = scroll;
  if (focused >= 0) list.querySelectorAll("button")[focused]?.focus({ preventScroll: true });
  trace(state);
};

document.querySelectorAll("header [data-key]").forEach(button =>
  button.addEventListener("click", () => {
    const { key, value } = button.dataset;
    update(key === "words" ? { words: value, node: null, phrase: null } : { [key]: value });
  }));

document.querySelectorAll(".node").forEach(node => {
  const select = () => update({ node: node.dataset.node, phrase: null });
  node.setAttribute("tabindex", "0");
  node.setAttribute("role", "button");
  node.addEventListener("click", select);
  node.addEventListener("keydown", event => {
    if (event.key !== "Enter" && event.key !== " ") return;
    event.preventDefault();
    select();
  });
});

const showAll = () => update({ node: null, phrase: null });

reset.addEventListener("click", showAll);
document.querySelector(".picture").addEventListener("click", event => {
  if (!event.target.closest(".node")) showAll();
});
document.addEventListener("keydown", event => {
  if (event.key === "Escape") showAll();
});

update({});
