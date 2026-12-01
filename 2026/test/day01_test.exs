defmodule Day01Test do
  use ExUnit.Case

  setup_all do
    [
      example:
        "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76",
      my: File.read!(Path.expand("./resources/input01.txt"))
    ]
  end

  test "part 1", %{example: example, my: my} do
    assert Day01.part1(example) == 186_276
    assert Day01.part1(my) == 33_712_536
  end

  test "part 2", %{example: example, my: my} do
    assert Day01.part2(example) == 193_050
    assert Day01.part2(my) == 39_373_224
  end
end
