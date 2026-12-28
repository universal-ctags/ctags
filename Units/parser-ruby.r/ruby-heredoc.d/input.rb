# Taken from #454 submitted by @mislav
M.module_eval <<-RUBY
  def _run_#{type}() end
RUBY

class Indented
  def squiggly
    puts <<~EOS
      if you see this, "end" is missing
      begin
      class NotClass0
        def not_method0
        EOS # not the end marker
    EOS
  end

  def dash
    puts <<-EOS
      end
      end
      def self.not_method1
      EOS
  end

  def plain(str)
    str.sub("a", <<EOS)
  EOS
module NotModule0
=begin
__END__
EOS
  end
end

class Quoted
  def single
    <<~'end;'
      def not_method2
    end;
  end

  def double
    <<~"END OF TEXT".lines.map do |l|
      NOT_CONST0 = 1
      END OF
      END OF TEXT
      l.chomp
    end
  end

  def back_quote
    <<-`SH`
      function if () { :; }
    SH
  end
end

class Multiple
  def two
    [<<~A, <<-"B", "<<C"]
      def not_method3
      B
    A
      def not_method4
      A
    B
  end

  def block
    call(:x, <<~A) do
      attr_accessor :not_accessor0
    A
      nil
    end
  end

  def self.empty
    <<~A
    A
  end
end

class NotHereDoc
  class <<self
    def singleton
    end
  end

  def shift(a, n)
    a << n
    a<<n
    a[0]<<n
    a.push(1) <<n
    1 <<n
    a <<1
  end

  def <<(n)
  end

  def text
    # <<COMMENT
    "it\"s <<STRING" + '<<STRING'
  end

=begin
<<COMMENT
=end

  def last
  end
end
