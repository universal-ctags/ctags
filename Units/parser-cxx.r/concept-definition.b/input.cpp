template <typename T> concept foo = true;

template <typename T>
concept addable = requires(T a, T b) {
  {a + b};
};
