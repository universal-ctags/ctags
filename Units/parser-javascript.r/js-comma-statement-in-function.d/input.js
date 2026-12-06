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
