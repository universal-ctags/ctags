class T4 {
    "r4.i4" = 42
    "r4.f4"() { return 43; }
}
let t = new T4
console.log(t['r4.i4']);
console.log(t['r4.f4']());
