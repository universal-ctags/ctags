// `<' and `/' after `++' or `--' are binary operators, not the start of
// JSX or of a regular expression.
function compare(end, begin) {
  if (end-- < begin) return false;
  for (var i = 0; i++ < 3;) {}
  return true;
}

function divide(n) {
  var half = n-- / 2;
  var third = n++ / 3;
  return half + third;
}

function after() {}
