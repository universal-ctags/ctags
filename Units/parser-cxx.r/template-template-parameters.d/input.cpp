template<class, class> struct Pair {};

template<class T, template<class Key, class Value> class Container = Pair>
struct Index { Container<T, T> data; };

template<template<class> typename... Policies>
struct Options {};

template<template<class> class, int Size>
struct Unnamed {};

template<template<class X, bool Flag = sizeof(X) < 3> class,
         template<class> class Wrapper, class V>
struct Predicate { Wrapper<V> value; };
