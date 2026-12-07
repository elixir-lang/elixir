# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

Code.require_file("../test_helper.exs", __DIR__)

defmodule Kernel.MacrosTest.Nested do
  defmacro value, do: 1

  defmacro value_with_local_arrow(value), do: value <- value

  defp left <- right, do: left + right

  defmacro do_identity!(do: x) do
    x
  end

  defmacro unused_require do
    quote do
      require Integer
    end
  end

  defmacro outer_cond do
    quote do
      x = :outer_value
      Kernel.MacrosTest.Nested.inner_cond(x)
    end
  end

  defmacro inner_cond(body) do
    quote do
      cond do
        x = is_integer(1) -> unquote(body)
      end
    end
  end

  defmacro wrap_empty_var(expr) do
    empty = Macro.var(:"", nil)

    quote do
      (fn x ->
         unquote(empty) = List.wrap(x)
         unquote(empty)
       end).(unquote(expr))
    end
  end

  defmacro define_var(value) do
    quote do
      x = unquote(value)
      _ = x
    end
  end
end

defmodule Kernel.MacrosTest do
  use ExUnit.Case, async: true

  Kernel.MacrosTest.Nested = require Kernel.MacrosTest.Nested, as: Nested

  # Unused require from macro should not warn
  Kernel.MacrosTest.Nested.unused_require()

  @spec my_macro :: Macro.t()
  defmacro my_macro do
    quote(do: 1 + 1)
  end

  @spec my_private_macro :: Macro.t()
  defmacrop my_private_macro do
    quote(do: 1 + 3)
  end

  defmacro my_macro_with_default(value \\ 5) do
    quote(do: 1 + unquote(value))
  end

  defp by_two(x), do: x * 2

  defmacro my_macro_with_local(value) do
    value = by_two(by_two(value))
    quote(do: 1 + unquote(value))
  end

  defp eight, do: 8

  defmacro my_macro_with_local_in_bitstring_size(value) do
    <<value::size(eight())>>
  end

  defmacro my_macro_with_capture(value) do
    Enum.map(value, &by_two/1)
  end

  defmacrop identity_with_caller_guard(value) do
    case value do
      value when __CALLER__.line > 0 -> value
    end
  end

  test "__CALLER__ in a guard inside a macro body" do
    assert identity_with_caller_guard(42) == 42
  end

  test "require" do
    assert Kernel.MacrosTest.Nested.value() == 1
  end

  test "require with alias" do
    assert Nested.value() == 1
  end

  test "cond preserves hygienically distinct variables in the body" do
    assert Nested.outer_cond() == :outer_value
  end

  test "local with private macro" do
    assert my_private_macro() == 4
  end

  test "local with defaults macro" do
    assert my_macro_with_default() == 6
  end

  test "local with local call" do
    assert my_macro_with_local(4) == 17
  end

  test "macro calls a local <- operator defined later" do
    assert Nested.value_with_local_arrow(21) == 42
  end

  test "local with local call in bitstring size" do
    assert my_macro_with_local_in_bitstring_size(1) == <<1>>
  end

  test "local with capture" do
    assert my_macro_with_capture([1, 2, 3]) == [2, 4, 6]
  end

  test "macros cannot be called dynamically" do
    x = String.to_unsafe_atom("Elixir.Nested")
    assert_raise UndefinedFunctionError, fn -> x.func() end
  end

  test "macros with bang and do block have proper precedence" do
    import Kernel.MacrosTest.Nested

    assert (do_identity! do
              1
            end) == 1

    assert (Kernel.MacrosTest.Nested.do_identity! do
              1
            end) == 1
  end

  test "do not collide on empty variable name", config do
    import Kernel.MacrosTest.Nested
    assert wrap_empty_var(config) == [config]
  end

  test "variables defined by macros are removed once the expansion is done" do
    Nested.define_var(1)
    assert Enum.all?(Map.keys(__ENV__.versioned_vars), fn {_, context} -> is_atom(context) end)
  end
end
