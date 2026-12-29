<?php
namespace App;

const GLOBAL_A = 1, GLOBAL_B = 'two';
const GLOBAL_C = [1, 2, [3, 4]], GLOBAL_D = array('x' => 5);
const GLOBAL_E = GLOBAL_A + 1;

class Lists {
    const A = 1, B = 2,
        C = 3;
    public const D = 4, E = 5;
    const ARR = [1, 2, 3], NEXT = self::A + 1;
    const FUNC = 1, RETURN = 2;
    const STR = 'a,b;c', AFTER_STR = 6;
    const string TYPED = 'x', OTHER = 'y';
    public const int|string UNION = 1;
    final public const ?int MAYBE = null;
    const ?Foo\Bar QUALIFIED = null;
    public function run() {}
}

function later() {}
