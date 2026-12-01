defmodule Day01 do
  def part1(input), do: solution(input, :desc)
  def part2(input), do: solution(input, :asc)

  def solution(input, sorter) do
    input
    |> parseInput
    |> Enum.frequencies()
    |> Enum.sort_by(fn {_, count} -> count end, sorter)
    |> Stream.map(fn {id, _} -> id end)
    |> Enum.take(3)
    |> Enum.product()
  end

  def parseInput(input) do
    input
    |> String.split(~r/\R/, trim: true)
    |> Stream.map(&String.to_integer/1)
  end
end
