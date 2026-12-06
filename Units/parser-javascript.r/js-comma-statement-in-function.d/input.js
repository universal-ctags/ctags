// A statement that ends in a comma and goes on to a final part must not
// make the enclosing function look unterminated.
module = (function () {
	function declarations() {
		var x = 1, y;
	}
	function expressions() {
		x = 1, call();
	}
	function afterwards() {
		return 1;
	}
})();

function outer() {
	function a() {
		x = 1, y();
	}
	function b() {
	}
}

// The brace that follows the last value belongs to the enclosing block.
function oneLiner() { x = y }
function oneLiner2() { x = 1 }
function oneLiner3() { x = [] }
function destructuring() {
	const { c = 1, d = [] } = o;
	return c;
}
function last() {
}

methods = {
	a({ options }) {
		const { comments = [], tags = [] } = options[0] || {};
		return comments;
	},
	b() {
	},
};
