class Writer
  def quote(str, mark = "\"")
    mark + str + mark
  end

  def single(mark = '\'', slash = '\\')
    mark + slash
  end

  def loaded?(name, features = $")
    features.include?(name)
  end

  def rest(str = $')
    str
  end

  def pattern(re = /\"/)
    re
  end

  def paren(re = /\(/, hash = /\#/)
    re
  end

  def print(str, separator = $\)
    str
  end

  def split(sep = ',', last = "\\")
    sep
  end
end
