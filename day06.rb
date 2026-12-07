puts "graph {"
File.foreach("day06") { |line|
  from, *tos = line.scan(/\d+/)
  tos.each { |to|
    puts "n#{from} -- n#{to};"
  }
}
puts "n1[color=red,style=filled];"
puts "n2[color=red,style=filled];"
puts "n3[color=red,style=filled];"
puts "n2026[color=green,style=filled];"
puts "}"

# solve by looking at graph:
# p1: 625
# p2: 43,37
