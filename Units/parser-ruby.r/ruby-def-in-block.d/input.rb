module M
  if COND
    def m0; end
    def self.s0; end
    def M.s1; end
  end

  class << self
    unless COND
      def s2; end
    end
    def s3; end
    def self.s4; end
  end

  class C
    begin
      def m1; end
    end
    on_load do
      def m2; end
      def self.s5; end
    end
  end
end
