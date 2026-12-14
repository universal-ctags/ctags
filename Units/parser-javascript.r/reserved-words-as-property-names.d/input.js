// Reserved words are valid property names.
var object = {
  first: 1,
  default: 2,
  catch(error) {},
  for: function () {},
  last: 3
};

class Lazy {
  default = 1;
  new() {}
  catch(onRejected) {}
  static function() {}
  get class() {}
  set delete(value) {}
  finally(onFinally) {}
}

Lazy.prototype.switch = function () {};

var shorthand = take(({ set }) => set);

class AfterShorthand {
  add() {}
}

// None of the statements below should be tagged.
var fallback = {
  value: a || function () {
    if (b) {}
    for (;;) {}
  },
};

var list = [
  function () {
    while (b) {}
    try { if (c) {} } catch (e) {} finally { switch (d) {} }
    if (e) {} else { return (f); }
  }
];

var labelled = [
  function () {
    run();
    done: { return h; }
  }
];

check(x.function);

var tail = 1;
