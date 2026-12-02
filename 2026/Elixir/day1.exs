# Part 1
File.stream!("../input/day1-test.txt")
|> Stream.map(fn line ->
    case Integer.parse(line) do
      {num, _} -> num
      :error   -> 0
    end
end)
|> Enum.group_by(fn line -> line end)
|> Map.to_list()
|> Enum.sort(fn l, r -> Enum.count(elem(l, 1)) > Enum.count(elem(r, 1)) end)
|> Enum.take(3)
|> Enum.map(fn l -> elem(l, 0) end)
|> Enum.reduce(fn x, acc -> x*acc end)
|> IO.puts()

# Part 2
File.stream!("../input/day1-test.txt")
|> Stream.map(fn line ->
    case Integer.parse(line) do
      {num, _} -> num
      :error   -> 0
    end
end)
|> Enum.group_by(fn line -> line end)
|> Map.to_list()
|> Enum.sort(fn l, r -> Enum.count(elem(l, 1)) < Enum.count(elem(r, 1)) end)
|> Enum.take(3)
|> Enum.map(fn l -> elem(l, 0) end)
|> Enum.reduce(fn x, acc -> x*acc end)
|> IO.puts()
