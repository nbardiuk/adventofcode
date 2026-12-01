defmodule Day01 do
  def part1(input) do
    solution(input, :desc)
  end

  def part2(input) do
    solution(input, :asc)
  end

  def solution(input, compare) do
    input
    |> parseInput
    |> Enum.frequencies()
    |> Enum.sort_by(fn {_, v} -> v end, compare)
    |> Stream.map(fn {k, _} -> k end)
    |> Enum.take(3)
    |> Enum.product()
  end

  def parseInput(input) do
    input
    |> String.split("\n", trim: true)
    |> Stream.map(&String.to_integer/1)
  end
end
