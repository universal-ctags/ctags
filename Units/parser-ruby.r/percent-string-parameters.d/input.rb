class Message
  def render(text = %q{a)b}, color = false)
  end

  def escaped(text = %Q!a\!)b!, suffix = nil)
  end

  def format(label: %Q<#{name}>, width: 20)
  end

  def after
  end
end
