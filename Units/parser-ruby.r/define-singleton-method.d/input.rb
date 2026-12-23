module Factory
  define_singleton_method(:build) do
    :built
  end

  define_singleton_method "ready?" do
    true
  end

  self.define_singleton_method(:from_proc, -> { :copied })
  define_singleton_method("method.with.dot") { :dotted }
  define_singleton_method(:[], ->(index) { index })
  define_singleton_method('item#constant') { :fixed }
  define_singleton_method('$literal') { :scoped }
  define_method(:instance_only) { :instance }

  name = :computed
  define_singleton_method(name) { :dynamic }
  define_singleton_method("prefix_#{name}") { :interpolated }
  define_singleton_method('left' + 'right') { :expression }

  def self.finish
    :done
  end
end

class Outside
end
