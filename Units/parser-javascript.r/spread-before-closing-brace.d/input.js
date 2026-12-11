// A spread element at the end of an object literal, with the closing brace
// on the next line, must not end the surrounding function or class early.

class Builder {
  constructor(options) {
    this.options = {
      ...options
    };
  }
  run() {}
}

function merge(options) {
  const merged = {
    a: 1,
    ...options
  };
  return merged;
}

function last() {}
