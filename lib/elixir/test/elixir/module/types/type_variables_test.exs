# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

Code.require_file("type_helper.exs", __DIR__)

defmodule Module.Types.TypeVariablesTest do
  use ExUnit.Case, async: true

  import Module.Types.Descr

  describe "set operations" do
    test "variables with the same display name are distinct" do
      x1 = var(:x)
      x2 = var(:x)

      refute equal?(x1, x2)
      refute subtype?(x1, x2)
      refute subtype?(x2, x1)
    end

    test "follows the Boolean laws" do
      x = var(:x)
      y = var(:y)

      assert subtype?(opt_intersection(x, y), x)
      refute subtype?(x, opt_intersection(x, y))
      assert empty?(opt_intersection(x, opt_negation(x)))
      assert equal?(opt_union(x, opt_negation(x)), term())
      assert equal?(opt_union(opt_intersection(x, integer()), opt_difference(x, integer())), x)
    end

    test "follows the subtyping of Castagna and Xu" do
      x = var(:x)
      y = var(:y)

      refute empty?(x)
      refute empty?(opt_negation(x))
      refute empty?(opt_intersection(x, y))
      refute empty?(opt_difference(x, y))

      assert subtype?(none(), x)
      assert subtype?(x, term())
      refute subtype?(x, integer())
      refute subtype?(integer(), x)
      assert subtype?(opt_intersection(x, integer()), integer())
      refute disjoint?(x, integer())

      # Variables are arbitrary sets, not only the types they can be replaced
      # with, so this relation does not hold, although it holds for every
      # substitution (`:a` is a singleton).
      a = atom([:a])
      refute subtype?(tuple([a, x]), opt_union(tuple([a, opt_negation(a)]), tuple([x, a])))
    end

    test "bare and optimized operations agree" do
      x = var(:x)
      y = var(:y)

      assert equal?(bare_union(x, y), opt_union(x, y))
      assert equal?(bare_intersection(x, integer()), opt_intersection(x, integer()))
      assert equal?(bare_difference(x, y), opt_difference(x, y))

      assert equal?(
               bare_negation(opt_union(x, integer())),
               opt_negation(opt_union(x, integer()))
             )
    end

    test "results without variables keep the usual representation" do
      x = var(:x)
      x_integer = opt_intersection(x, integer())

      assert opt_union(x_integer, opt_difference(integer(), x)) == integer()
      assert bare_union(x_integer, opt_difference(integer(), x)) == integer()
      assert opt_difference(x, x) == none()
    end
  end

  describe "constructors" do
    test "with variables in tuples, lists, maps, and functions" do
      x = var(:x)
      not_x = opt_negation(x)

      assert empty?(opt_intersection(tuple([x]), tuple([not_x])))
      assert empty?(opt_intersection(non_empty_list(x), non_empty_list(not_x)))
      assert empty?(opt_intersection(closed_map(a: {x, false}), closed_map(a: {not_x, false})))

      assert subtype?(fun([term()], x), fun([term()], term()))
      refute subtype?(fun([term()], term()), fun([term()], x))
      assert subtype?(fun([term()], term()), fun([x], term()))
      refute subtype?(fun([x], term()), fun([term()], term()))
    end

    test "with variables in improper-list tails" do
      x = var(:x)
      type = non_empty_list(integer(), x)

      assert subtype?(non_empty_list(integer(), opt_intersection(x, atom())), type)
      refute subtype?(non_empty_list(integer(), atom()), type)

      assert to_quoted_string(list_cons(integer(), x)) == "list_cons(integer(), x)"
    end

    test "with variables in optional map fields" do
      map = closed_map(value: {var(:x), true})

      assert subtype?(empty_map(), map)
      assert equal?(opt_intersection(empty_map(), map), empty_map())
      assert equal?(opt_intersection(map, empty_map()), empty_map())
    end

    test "with variables inserted into maps and tuples" do
      x = var(:x)

      assert {:ok, map} = map_put_key(empty_map(), :value, x)
      assert {false, value} = map_fetch_key(map, :value)
      assert equal?(value, x)

      tuple = tuple_insert_at(tuple([integer()]), 1, x)
      assert {false, element} = tuple_fetch(tuple, 1)
      assert equal?(element, x)
    end
  end

  describe "projections" do
    # Operations specific to a constructor ignore top-level variables:
    # they work on the union of the leaves, so `x` alone is `term()`.
    test "of a variable alone" do
      x = var(:x)

      assert booleaness(x) == :maybe_both
      assert truthiness(x) == :undefined
      assert atom_fetch(x) == :error
      assert fun_apply(x, [integer()], false) == :badfun
      assert list_hd(x) == :badnonemptylist
      assert map_fetch_key(x, :value) == :badmap
      assert map_put(x, atom([:value]), integer()) == :badmap
      assert map_put_key(x, :value, integer()) == :badmap
      assert map_update(x, atom([:value]), integer(), :keep, true) == :badmap
      assert map_update_fun(x, atom([:value]), &{&1, &2}, :keep, true) == :badmap
      assert tuple_fetch(x, 0) == :badtuple
      assert tuple_delete_at(x, 0) == :badtuple
      assert tuple_insert_at(x, 0, integer()) == :badtuple
      assert tuple_replace_at(x, 0, integer()) == :badtuple
    end

    test "of a variable intersected with a constructor" do
      x = var(:x)
      fun = opt_intersection(x, fun([integer()], atom()))

      assert {:finite, [:ok]} = atom_fetch(opt_intersection(x, atom([:ok])))
      assert float_type?(opt_intersection(x, float()))
      refute float_type?(opt_intersection(x, integer()))

      assert {:ok, output} = fun_apply(fun, [integer()], false)
      assert equal?(output, atom())
      assert {:ok, output, :ok} = fun_apply_or_none(fun, [integer()])
      assert equal?(output, atom())

      assert {:ok, head} = list_hd(opt_intersection(x, non_empty_list(integer())))
      assert equal?(head, integer())

      map = opt_intersection(x, closed_map(value: {integer(), false}))
      assert {false, value} = map_fetch_key(map, :value)
      assert equal?(value, integer())

      assert {false, element} = tuple_fetch(opt_intersection(x, tuple([integer()])), 0)
      assert equal?(element, integer())

      # The tail of a proper list may have variables at the top level
      tail = opt_intersection(x, list(integer()))
      assert {false, elements} = list_of(non_empty_list(integer(), tail))
      assert equal?(elements, integer())
    end

    test "of map keys with variables" do
      map = closed_map(a: {integer(), false})
      key = opt_intersection(var(:x), atom([:a]))

      assert {:ok, value} = map_get(map, key)
      assert equal?(value, integer())

      assert {:ok, put} = map_put(map, key, atom())
      assert equal?(put, closed_map(a: {atom(), false}))

      assert {value, updated, []} = map_update(map, key, atom(), :keep, true)
      assert equal?(value, integer())
      assert equal?(updated, closed_map(a: {atom(), false}))

      assert {value, updated, []} = map_update_fun(map, key, &{&1, &2}, :keep, true)
      assert equal?(value, integer())
      assert equal?(updated, map)
    end
  end

  describe "top_vars" do
    test "returns the variables at the top level only" do
      x = var(:x)
      y = var(:y)

      assert top_vars(x) == MapSet.new([x])
      assert top_vars(opt_union(x, opt_intersection(y, integer()))) == MapSet.new([x, y])
      assert top_vars(tuple([x, closed_map(value: {y, false})])) == MapSet.new()
      assert top_vars(integer()) == MapSet.new()
    end
  end

  describe "gradual types" do
    test "keep their bounds below the variables" do
      x = var(:x)
      dynamic_x = dynamic(x)

      assert gradual?(dynamic_x)
      assert subtype?(dynamic_x, dynamic())
      assert equal?(upper_bound(dynamic_x), x)
      assert empty?(lower_bound(dynamic_x))

      x_integer = opt_intersection(x, integer())
      assert compatible?(x_integer, integer())
      assert {:ok, intersection} = compatible_intersection(x_integer, integer())
      assert equal?(intersection, x_integer)
    end
  end

  describe "recursive types" do
    test "with variables at the top level of a node" do
      # K = {K} or a
      a = var(:a)
      b = var(:b)
      k = recursive(:k, %{k: {:or, {:tuple, [{:var, :k}]}, a}})

      assert subtype?(a, k)
      assert subtype?(tuple([k]), k)
      refute subtype?(k, a)
      assert top_vars(k) == MapSet.new([a])

      # The unfolding of K has `a` at the top level, below the test on `b`
      assert subtype?(opt_intersection(b, k), k)
      assert subtype?(opt_intersection(b, k), unfold(k))
      assert subtype?(opt_union(opt_intersection(b, k), opt_difference(tuple([k]), b)), k)
    end

    test "with distinct nodes for the same type" do
      # N = {N} or a, and M = {{M} or a} or a
      a = var(:a)
      n = recursive(:n, %{n: {:or, {:tuple, [{:var, :n}]}, a}})
      m = recursive(:m, %{m: {:or, {:tuple, [{:or, {:tuple, [{:var, :m}]}, a}]}, a}})

      assert n != m
      assert subtype?(n, m)
      assert subtype?(m, n)

      # The same definition over another variable is another type
      refute subtype?(n, recursive(:n, %{n: {:or, {:tuple, [{:var, :n}]}, var(:a)}}))
    end

    test "with variables below constructors" do
      # L = nil or {a, L}
      a = var(:a)
      list = recursive(:l, %{l: {:or, atom([nil]), {:tuple, [a, {:var, :l}]}}})

      assert subtype?(tuple([opt_intersection(a, integer()), atom([nil])]), list)
      refute subtype?(tuple([integer(), atom([nil])]), list)
      assert empty?(opt_intersection(list, tuple([opt_negation(a), term()])))
      assert top_vars(list) == MapSet.new()
    end
  end

  describe "printing" do
    test "uses the type operators" do
      x = var(:x)
      y = var(:y)

      assert to_quoted_string(x) == "x"
      assert to_quoted_string(opt_negation(x)) == "not x"
      assert to_quoted_string(opt_intersection(x, integer())) == "x and integer()"
      assert to_quoted_string(dynamic(x)) == "x and dynamic()"
      assert to_quoted_string(tuple([x, y])) == "{x, y}"

      assert to_quoted_string(opt_union(x, opt_intersection(y, integer()))) ==
               "x or (y and not x and integer())"
    end

    test "numbers variables with the same display name by position" do
      x1 = var(:x)
      x2 = var(:x)

      assert to_quoted_string(opt_difference(x1, x2)) == "x__1 and not x__2"
      assert to_quoted_string(opt_difference(x2, x1)) == "x__2 and not x__1"

      # Fresh variables print with the same names, so printing does not
      # create an atom for every variable ever created
      assert to_quoted_string(opt_difference(var(:x), var(:x))) == "x__1 and not x__2"
    end

    test "recursive types with variables" do
      a = var(:a)
      list = recursive(:l, %{l: {:or, atom([nil]), {:tuple, [a, {:var, :l}]}}})

      assert to_quoted_string(list) == "recur(t1, nil or {a, t1})"
    end
  end
end
