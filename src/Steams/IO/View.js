export const body = () => document.body;

export const createElement = (tag) => () => document.createElement(tag);

export const createText = (text) => () => document.createTextNode(text);

export const appendChild = (child) => (parent) => () => {
  parent.appendChild(child);
};

export const replaceNode = (replacement) => (current) => () => {
  current.replaceWith(replacement);
};

export const removeLastChild = (parent) => () => {
  parent.removeChild(parent.lastChild);
};

export const childAt = (index) => (parent) => () => parent.childNodes[index];

export const setText = (text) => (node) => () => {
  node.nodeValue = text;
};

export const setProperty = (name) => (value) => (node) => () => {
  node[name] = value;
};

export const clearProperty = (name) => (node) => () => {
  node[name] = null;
};

export const setHandler = (name) => (handler) => (node) => () => {
  node[name] = (event) => handler(event)();
};

export const eventValue = (event) => () => event.target.value;

export const isFocused = (node) => () => document.activeElement === node;
