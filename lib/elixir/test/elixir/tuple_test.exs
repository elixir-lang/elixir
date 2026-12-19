# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

Code.require_file("test_helper.exs", __DIR__)

defmodule TupleTest do
  use ExUnit.Case, async: true

  doctest Tuple

  # Tuple-related functions in the Kernel module.

  test "Kernel.elem/2" do
    assert elem({:a, :b, :c}, 1) == :b
  end

  test "Kernel.put_elem/3" do
    assert put_elem({:a, :b, :c}, 1, :d) == {:a, :d, :c}
  end

  test "evaluation order" do
    assert elem(send(self(), {:a, :b, :c}), send(self(), 1)) == :b
    assert Process.info(self(), :messages) == {:messages, [{:a, :b, :c}, 1]}
  end

  test "tuple updates evaluate all arguments before incrementing the index" do
    assert_raise ArithmeticError, fn ->
      put_elem(send(self(), {:a}), send(self(), Process.get(:index, :bad)), send(self(), :value))
    end

    assert Process.info(self(), :messages) == {:messages, [{:a}, :bad, :value]}
  end

  test "tuple insertion evaluates the value before incrementing the index" do
    tuple = {:a}

    assert_raise ArgumentError, fn ->
      Tuple.insert_at(tuple, send(self(), Process.get(:index, :bad)), String.to_integer("bad"))
    end

    assert_received :bad
  end

  test "keyword syntax is supported in tuple literals" do
    assert {1, 2, three: :four} == {1, 2, [three: :four]}
  end

  test "optional comma is supported in tuple literals" do
    assert Code.eval_string("{1,}") == {{1}, []}
    assert Code.eval_string("{1, 2, 3,}") == {{1, 2, 3}, []}
  end

  test "partial application" do
    assert (&{&1, 2}).(1) == {1, 2}
    assert (&{&1, &2}).(1, 2) == {1, 2}
    assert (&{&2, &1}).(2, 1) == {1, 2}
  end

  # Tuple module
  # We check two variants of each function due to inlining.

  test "duplicate/2" do
    assert Tuple.duplicate(:foo, 0) == {}
    assert Tuple.duplicate(:foo, 3) == {:foo, :foo, :foo}

    mod = Tuple
    assert mod.duplicate(:foo, 0) == {}
    assert mod.duplicate(:foo, 3) == {:foo, :foo, :foo}
  end

  test "insert_at/3" do
    assert Tuple.insert_at({:bar, :baz}, 0, :foo) == {:foo, :bar, :baz}

    mod = Tuple
    assert mod.insert_at({:bar, :baz}, 0, :foo) == {:foo, :bar, :baz}
  end

  test "delete_at/2" do
    assert Tuple.delete_at({:foo, :bar, :baz}, 0) == {:bar, :baz}

    mod = Tuple
    assert mod.delete_at({:foo, :bar, :baz}, 0) == {:bar, :baz}
  end
end
