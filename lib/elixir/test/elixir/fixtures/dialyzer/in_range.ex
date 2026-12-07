defmodule Dialyzer.InRange do
  def string_to_number_in_range(x) do
    String.to_integer(x) in 1..10
  end

  def map_size_in_range(map) when is_map(map) do
    if map_size(map) in 0..1, do: :small, else: :big
  end
end
