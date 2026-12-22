// A class expression given as an argument or an array element is a class.
customElements.define("x-one", class extends HTMLElement {
  connectedCallback() {}
  disconnectedCallback() {}
});

take(class Named {
  first() {}
  second = 1;
  third() {}
});

var list = [class { one() {} two() {} }];

new (class { once() {} twice() {} })();

take(a.class, b.class);

function after() {}
