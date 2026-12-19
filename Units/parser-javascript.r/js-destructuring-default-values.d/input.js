// See #3435 and #4166.
// An object literal or an array literal given as a default value in
// a destructuring pattern must not be parsed as a part of the pattern.
var{ c = {a: 1} } = { c: undefined };
var{ d = {a: 1} } = {d: 3};
var a = 1
var [x = {a: 2}, y] = [, 4];
var [x = [a, 2], z] = [, 4];
var { 'alpha': q = {'x': 9} } = {'alpha': 3};
const { e = function () { return {b: 1}; }, f = () => [g, 3] } = {};
let [h = (1, {i: 2}), [j = [k]] = [[]], ...l] = [];
function m () {}
