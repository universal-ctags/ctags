class Printer
  def close
    puts "say \"end\" here"
  end

  def open
    puts 'don\'t do it'
  end

  def scan(str)
    str.gsub(/\"(.*?)\"/) do |m|
      m
    end
  end

  def quoted_word(str)
    str =~ /\"end\"/
  end

  def end_word(str)
    str =~ /\bend\b/
  end

  def do_word(str)
    str =~ /\bdo\b/
  end

  def interpolation(str)
    str =~ /\#{/
  end

  def features
    $".each do |f|
      puts f
    end
  end

  def last
    'C:\\'
  end
end
