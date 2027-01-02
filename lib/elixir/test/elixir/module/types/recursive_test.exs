# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

Code.require_file("type_helper.exs", __DIR__)

defmodule Module.Types.RecursiveTest do
  use ExUnit.Case, async: true

  import Module.Types.Descr
  import Module.Types.Of, only: [chardata: 0]

  setup do
    Process.flag(:max_heap_size, %{size: 25_000_000, kill: true, error_logger: false})
    :ok
  end

  defp recursive_node(descr) do
    recursive(:X, %{X: descr})
  end

  # linked_list(T) = {T, linked_list(T)} | nil
  defp linked_list(descr) do
    recursive(:X, %{X: {:or, atom([nil]), {:tuple, [descr, {:var, :X}]}}})
    |> unfold()
  end

  # Nodes are identified by their equations, so building the same equations
  # twice gives the same node. An unused equation makes the :x node distinct
  # from recursive(:x, equations), while being the same type.
  defp distinct_x(equations), do: recursive(:x, Map.put(equations, :unused, term()))

  defp int_linked_list(), do: linked_list(integer())
  defp number_linked_list(), do: linked_list(opt_union(integer(), float()))

  # binary_tree(T) = {T, binary_tree(T), binary_tree(T)} | nil
  defp binary_tree(descr) do
    recursive(:T, %{T: {:or, atom([nil]), {:tuple, [descr, {:var, :T}, {:var, :T}]}}})
    |> unfold()
  end

  describe "construction" do
    test "chardata can be escaped and pretty printed" do
      # Nodes are plain data, so they can be embedded in compiled code
      {escaped, []} = chardata() |> Macro.escape() |> Code.eval_quoted()
      assert escaped == chardata()

      expected =
        """
        recur(
          t1,
          binary() or empty_list() or
            non_empty_list(
              recur(
                t2,
                binary() or empty_list() or integer() or non_empty_list(t2, binary() or empty_list())
              ),
              binary() or empty_list()
            )
        )
        """
        |> String.trim()

      assert to_quoted_string(chardata()) == expected

      assert to_quoted(tuple([atom([:file]), chardata()])) ==
               {:{}, [], [to_quoted(atom([:file])), to_quoted(chardata())]}
    end

    test "node infrastructure" do
      descr = integer()

      assert unfold(recursive_node(descr)) == descr

      assert unfold(recursive_node(:term)) == unfold(:term)

      d = opt_union(integer(), atom())
      assert unfold(d) == d

      node =
        recursive(:X, %{X: integer()})

      assert unfold(node) == integer()

      d = opt_union(tuple([integer(), atom()]), list(float()))
      assert unfold(recursive_node(d)) == d
    end

    test "constructors accept nodes and descrs" do
      int = recursive_node(integer())
      empty = recursive_node(empty_list())
      keys = to_domain_keys(atom())

      assert equal?(tuple([int, float()]), tuple([integer(), float()]))
      assert equal?(open_tuple([int]), open_tuple([integer()]))
      assert equal?(list(int), list(integer()))
      assert equal?(non_empty_list(int), non_empty_list(integer()))
      assert equal?(non_empty_list(int, empty), non_empty_list(integer(), empty_list()))

      assert equal?(closed_map(a: {int, false}), closed_map(a: {integer(), false}))
      assert equal?(closed_map(a: {int, true}), closed_map(a: {integer(), true}))
      assert equal?(open_map(a: {int, false}), open_map(a: {integer(), false}))
      assert equal?(closed_map([{keys, int}]), closed_map([{keys, integer()}]))
      assert equal?(open_map([{keys, int}]), open_map([{keys, integer()}]))

      assert equal?(fun([int], int), fun([integer()], integer()))
      assert equal?(args_to_domain([int]), args_to_domain([integer()]))
      assert equal?(args_to_static_domain([int]), args_to_static_domain([integer()]))

      assert equal?(
               fun_from_non_overlapping_clauses([{[int], int}]),
               fun_from_non_overlapping_clauses([{[integer()], integer()}])
             )

      assert equal?(
               fun_from_inferred_clauses([{[int], int}]),
               fun_from_inferred_clauses([{[integer()], integer()}])
             )

      assert dynamic(int) == dynamic(integer())
    end

    test "folds the lists of node tails" do
      y = recursive(:y, %{y: {:not, {:tuple, [integer()]}}})
      assert equal?(non_empty_list(term(), y), non_empty_list(term(), unfold(y)))

      t = recursive(:t, %{t: {:list, atom()}})
      assert equal?(non_empty_list(integer(), t), non_empty_list(opt_union(atom(), integer())))
    end

    test "non-empty lists with a term() tail agree with their evaluation" do
      env = %{x: {:non_empty_list, {:var, :y}, :term}, y: {:or, dynamic(float()), dynamic()}}
      r = recursive(:x, env)
      e = non_empty_list(recursive(:y, env), term())

      assert equal?(lower_bound(r), lower_bound(e))
      assert equal?(upper_bound(r), upper_bound(e))
    end

    test "constructors accept recursive nodes" do
      # X = nil or {integer(), X}
      node =
        recursive(:X, %{X: {:or, atom([nil]), {:tuple, [integer(), {:var, :X}]}}})

      value = tuple([integer(), atom([nil])])
      keys = to_domain_keys(atom())

      assert subtype?(tuple([value]), tuple([node]))
      assert subtype?(tuple([value, atom()]), open_tuple([node]))
      assert subtype?(list(value), list(node))
      assert subtype?(non_empty_list(value), non_empty_list(node))
      assert subtype?(non_empty_list(integer(), value), non_empty_list(integer(), node))

      assert subtype?(closed_map(a: {value, false}), closed_map(a: {node, false}))
      assert subtype?(empty_map(), closed_map(a: {node, true}))
      assert subtype?(open_map(a: {value, false}), open_map(a: {node, false}))
      assert subtype?(closed_map([{keys, value}]), closed_map([{keys, node}]))
      assert subtype?(open_map([{keys, value}]), open_map([{keys, node}]))
      refute subtype?(closed_map(a: {integer(), false}), closed_map(a: {node, false}))

      assert subtype?(fun([node], value), fun([node], node))
      assert subtype?(fun([node], node), fun([value], node))
      assert subtype?(args_to_domain([value]), args_to_domain([node]))
      assert subtype?(args_to_static_domain([value]), args_to_static_domain([node]))

      assert subtype?(
               fun_from_non_overlapping_clauses([{[node], value}]),
               fun_from_non_overlapping_clauses([{[node], node}])
             )

      assert subtype?(
               fun_from_inferred_clauses([{[node], value}]),
               fun_from_inferred_clauses([{[node], node}])
             )

      assert equal?(dynamic(node), dynamic(unfold(node)))
    end
  end

  describe "syntactic equations" do
    test "allows set operations on variables under constructors" do
      # X = list(X or integer()) or nil
      x =
        recursive(:x, %{x: {:or, atom([nil]), {:list, {:or, integer(), {:var, :x}}}}})

      assert subtype?(atom([nil]), x)
      assert subtype?(list(integer()), x)
      assert subtype?(list(list(integer())), x)
      assert subtype?(list(atom([nil])), x)
      refute subtype?(list(atom()), x)
      refute subtype?(integer(), x)

      assert to_quoted_string(x) ==
               """
               recur(
                 t1,
                 nil or empty_list() or
                   non_empty_list(recur(t2, nil or empty_list() or integer() or non_empty_list(t2)))
               )\
               """
    end

    test "matches hand split equations" do
      binary_or_empty = opt_union(binary(), empty_list())

      # unicode:chardata() as a single equation
      chardata =
        recursive(:chardata, %{
          chardata:
            {:or, opt_union(binary(), empty_list()),
             {:non_empty_list, {:or, integer(), {:var, :chardata}}, binary_or_empty}}
        })

      # The same type with the list element split by hand into :head
      split =
        recursive(:chardata, %{
          chardata:
            {:or, opt_union(binary(), empty_list()),
             {:non_empty_list, {:var, :head}, binary_or_empty}},
          head: {:or, integer(), {:var, :chardata}}
        })

      assert equal?(chardata, split)
      assert subtype?(list(list(list(binary()))), chardata)
      assert subtype?(list(non_empty_list(integer(), binary())), chardata)
      refute subtype?(list(atom()), chardata)
      refute subtype?(non_empty_list(integer(), atom()), chardata)
    end

    test "shares identical arguments" do
      # x = nil or {x or integer(), ...} with seven identical arguments. Each
      # argument becomes the same node: as separate nodes, every one of them
      # would be printed again inside the others.
      arg = {:or, integer(), {:var, :x}}
      shared = recursive(:x, %{x: {:or, atom([nil]), {:tuple, List.duplicate(arg, 7)}}})

      by_hand =
        recursive(:x, %{x: {:or, atom([nil]), {:tuple, List.duplicate({:var, :a}, 7)}}, a: arg})

      assert equal?(shared, by_hand)
      assert to_quoted_string(shared) == to_quoted_string(by_hand)
    end

    test "supports intersections, differences, and negations" do
      # X = nil or {X and not nil} or {X}
      x =
        recursive(:x, %{
          x:
            {:or, atom([nil]),
             {:or, {:tuple, [{:and, {:var, :x}, {:not, atom([nil])}}]}, {:tuple, [{:var, :x}]}}}
        })

      assert subtype?(tuple([tuple([atom([nil])])]), x)
      refute subtype?(tuple([integer()]), x)

      # X = (nil or {X, X}) and not {nil, nil}
      x =
        recursive(:x, %{
          x:
            {:diff, {:or, atom([nil]), {:tuple, [{:var, :x}, {:var, :x}]}},
             tuple([atom([nil]), atom([nil])])}
        })

      assert subtype?(atom([nil]), x)
      refute subtype?(tuple([atom([nil]), atom([nil])]), x)
      refute subtype?(tuple([atom([nil]), tuple([atom([nil]), atom([nil])])]), x)
    end

    test "supports maps, open tuples, and mutual recursion" do
      m =
        recursive(:m, %{
          m: {:or, atom([nil]), {:closed_map, [next: {{:or, integer(), {:var, :m}}, false}]}}
        })

      assert subtype?(closed_map(next: {closed_map(next: {integer(), false}), false}), m)
      refute subtype?(closed_map(next: {atom(), false}), m)

      equations = %{
        x: {:or, atom([nil]), {:open_tuple, [integer(), {:var, :y}]}},
        y: {:or, atom([nil]), {:tuple, [boolean(), {:var, :x}]}}
      }

      x = recursive(:x, equations)
      y = recursive(:y, equations)

      assert subtype?(tuple([integer(), tuple([boolean(), atom([nil])]), float()]), x)
      assert subtype?(tuple([boolean(), atom([nil])]), y)
    end

    test "inlines variables outside of constructors" do
      a =
        recursive(:a, %{a: {:var, :b}, b: {:or, atom([nil]), {:tuple, [integer(), {:var, :a}]}}})

      assert to_quoted_string(a) == "recur(t1, nil or {integer(), t1})"
    end

    test "builds stable argument nodes" do
      equations = %{x: {:or, atom([nil]), {:tuple, [{:or, integer(), {:var, :x}}]}}}
      x = recursive(:x, equations)
      assert unfold(x) == unfold(x)
    end

    test "accepts any variable name" do
      # {:not, {:var, true}} has the shape of a map field
      refute empty?(
               recursive(true, %{true => {:or, atom([nil]), {:tuple, [{:not, {:var, true}}]}}})
             )

      assert gradual?(
               recursive(true, %{true => {:or, dynamic(), {:tuple, [{:not, {:var, true}}]}}})
             )

      # Equations are not structs
      assert equal?(recursive(:x, %{x: term(), __struct__: term()}), term())
      assert gradual?(recursive(:x, %{x: dynamic(), __struct__: term()}))
    end

    test "tells apart equations of the same group" do
      # x and y share their group key, so emptiness and printing must not
      # mistake one for the other: y = {x} is not empty because x is not.
      equations = %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}, y: {:tuple, [{:var, :x}]}}
      x = recursive(:x, equations)
      y = recursive(:y, equations)

      refute empty?(x)
      refute empty?(y)
      assert to_quoted_string(y) == "recur(t1, {recur(t2, nil or {t2})})"
    end

    test "builds nodes that can be escaped" do
      x = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      {escaped, []} = x |> Macro.escape() |> Code.eval_quoted()

      assert escaped == x
      assert subtype?(tuple([atom([nil])]), escaped)
    end

    test "identifies nodes by their equations" do
      equations = %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}}

      # The same equations give the same node, wherever they are built
      assert recursive(:x, equations) == recursive(:x, equations)

      # Other equations give another node, even for the same type
      other = recursive(:y, %{y: {:or, atom([nil]), {:tuple, [{:var, :y}]}}})
      assert other != recursive(:x, equations)
      assert equal?(other, recursive(:x, equations))
    end

    test "accepts nodes of other groups as types" do
      # child = nil or {child} and parent = nil or {child, parent}. Both
      # equations are named :x, and each :x refers to its own group.
      child = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      parent = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [child, {:var, :x}]}}})

      assert parent != child
      assert subtype?(tuple([tuple([atom([nil])]), atom([nil])]), parent)
      refute subtype?(tuple([integer(), atom([nil])]), parent)
      refute subtype?(tuple([atom([nil]), tuple([atom([nil])])]), parent)

      {escaped, []} = parent |> Macro.escape() |> Code.eval_quoted()
      assert escaped == parent
    end
  end

  describe "emptiness and subtyping" do
    test "emptiness" do
      # X = {X, X} is empty (no base case)
      nx = recursive(:X, %{X: {:tuple, [{:var, :X}, {:var, :X}]}})
      tx = unfold(nx)

      assert empty?(tx)

      # X = {X} is empty, so {X} is empty too
      nx = recursive(:X, %{X: {:tuple, [{:var, :X}]}})
      tx = unfold(nx)
      ttx = tuple([tx])

      assert empty?(tx)
      assert empty?(ttx)

      # X = {integer()} | {X, X} has base case, not empty
      nx =
        recursive(:X, %{X: {:or, tuple([integer()]), {:tuple, [{:var, :X}, {:var, :X}]}}})

      tx = unfold(nx)

      refute empty?(tx)

      ## mutual recursion
      # X = {int,Y} | nil, Y = {bool,X} | nil: both not empty
      equations = %{
        X: {:or, atom([nil]), {:tuple, [integer(), {:var, :Y}]}},
        Y: {:or, atom([nil]), {:tuple, [boolean(), {:var, :X}]}}
      }

      node_x = recursive(:X, equations)
      node_y = recursive(:Y, equations)

      tx = unfold(node_x)
      ty = unfold(node_y)

      refute empty?(tx)
      refute empty?(ty)

      # {int, {bool, nil}} <: X
      inner_y = tuple([boolean(), atom([nil])])
      assert subtype?(tuple([integer(), inner_y]), tx)

      # {bool, {int, nil}} <: Y
      inner_x = tuple([integer(), atom([nil])])
      assert subtype?(tuple([boolean(), inner_x]), ty)

      # {int, {bool, {int, nil}}} <: X
      level3 = tuple([integer(), atom([nil])])
      level2 = tuple([boolean(), level3])
      assert subtype?(tuple([integer(), level2]), tx)

      # X = {Y}|nil, Y = {X}: X not empty, Y not empty (Y can hold {nil})
      equations = %{X: {:or, atom([nil]), {:tuple, [{:var, :Y}]}}, Y: {:tuple, [{:var, :X}]}}
      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      tx = unfold(nx)
      ty = unfold(ny)
      refute empty?(tx)
      refute empty?(ty)

      ## cycle detection
      cases = [
        # X -> {Y}, Y -> {Z}, Z -> {X}
        {"3-cycle no base", true,
         %{
           X: {:tuple, [{:var, :Y}]},
           Y: {:tuple, [{:var, :Z}]},
           Z: {:tuple, [{:var, :X}]}
         }},
        # X -> {Y}, Y -> {Z}, Z -> {X} or nil
        {"3-cycle with base", false,
         %{
           X: {:tuple, [{:var, :Y}]},
           Y: {:tuple, [{:var, :Z}]},
           Z: {:or, atom([nil]), {:tuple, [{:var, :X}]}}
         }}
      ]

      for {desc, expected_empty, gen} <- cases do
        for name <- Map.keys(gen) do
          t = unfold(recursive(name, gen))

          if expected_empty do
            assert empty?(t), "#{desc}: expected empty but wasn't"
          else
            refute empty?(t), "#{desc}: expected not empty but was"
          end
        end
      end

      ## binary trees
      # Tree = {atom, Tree, Tree} | nil: not empty
      refute empty?(binary_tree(atom()))

      ## list-head recursion with base case is not empty
      # X = non_empty_list(X, []) | non_empty_list(integer(), [])
      nx =
        recursive(:X, %{
          X:
            {:or, non_empty_list(integer(), empty_list()),
             {:non_empty_list, {:var, :X}, empty_list()}}
        })

      tx = unfold(nx)
      refute empty?(tx)
    end

    test "subtyping" do
      ## recursion through a list tail
      # X = non_empty_list(integer(), {X}) | []
      tx =
        recursive(:X, %{
          X: {:or, empty_list(), {:non_empty_list, integer(), {:tuple, [{:var, :X}]}}}
        })
        |> unfold()

      # [] <: X
      assert subtype?(empty_list(), tx)

      # non_empty_list(integer(), {[]}) <: X
      assert subtype?(non_empty_list(integer(), tuple([empty_list()])), tx)

      ## binary trees
      int_bin_tree = binary_tree(integer())

      # nil is a valid tree
      assert subtype?(atom([nil]), int_bin_tree)

      # {42, nil, nil} is a valid tree
      assert subtype?(tuple([integer(), atom([nil]), atom([nil])]), int_bin_tree)

      # {1, {2, nil, nil}, {3, nil, nil}} is a valid tree
      leaf = tuple([integer(), atom([nil]), atom([nil])])
      assert subtype?(tuple([integer(), leaf, leaf]), int_bin_tree)

      # wrong arity: {1, nil} not a subtype
      refute subtype?(tuple([integer(), atom([nil])]), int_bin_tree)

      # wrong tag type: {float, nil, nil} not a subtype
      refute subtype?(tuple([float(), atom([nil]), atom([nil])]), int_bin_tree)

      # X = non_empty_list(integer(), {X}) | non_empty_list(integer()) | []
      gen = %{
        X:
          {:or, opt_union(non_empty_list(integer(), empty_list()), empty_list()),
           {:non_empty_list, integer(), {:tuple, [{:var, :X}]}}}
      }

      tx = recursive(:X, gen) |> unfold()
      assert subtype?(list(integer()), tx)

      # X = %{outer: %{inner: X}} | nil
      # Y = %{outer: %{inner: Y}} | %{outer: %{inner: integer}} | nil
      equations = %{
        X:
          {:or, atom([nil]),
           {:closed_map, outer: {{:closed_map, inner: {{:var, :X}, false}}, false}}},
        Y:
          {:or,
           opt_union(
             closed_map(outer: {closed_map(inner: {integer(), false}), false}),
             atom([nil])
           ), {:closed_map, outer: {{:closed_map, inner: {{:var, :Y}, false}}, false}}}
      }

      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      tx = unfold(nx)
      ty = unfold(ny)
      assert subtype?(tx, ty), "nested map wrapping map with recursive field"

      # X = nil | {integer, X}
      # Y = nil | {integer or float, Y}
      equations = %{
        X: {:or, atom([nil]), {:tuple, [integer(), {:var, :X}]}},
        Y: {:or, atom([nil]), {:tuple, [bare_union(integer(), float()), {:var, :Y}]}}
      }

      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      tx = unfold(nx)
      ty = unfold(ny)
      assert subtype?(tx, ty)
    end

    test "subtyping through function codomains" do
      # x = (-> x), built twice so that the two copies are distinct nodes
      equations = %{x: {:fun, [], {:var, :x}}}
      left = recursive(:x, equations)
      right = distinct_x(equations)

      assert left != right
      assert equal?(left, right)
      refute subtype?(left, fun([], atom([:ok])))
    end

    test "subtyping through overlapping recursive function domains" do
      # x = ((integer() or x) -> integer()) and (integer() -> integer()), built twice.
      # Applying the overlapping arrows checks the emptiness of differences of the
      # two copies, which must keep the coinductive assumptions to terminate.
      equations = %{
        x:
          {:and, {:fun, [{:or, integer(), {:var, :x}}], integer()},
           {:fun, [integer()], integer()}}
      }

      left = recursive(:x, equations)
      right = distinct_x(equations)

      assert left != right
      assert equal?(left, right)
      assert empty?(bare_difference(left, right))
      refute subtype?(left, fun([atom()], integer()))
    end

    test "recursive map domains" do
      # X = %{atom() => X}
      node =
        recursive(:X, %{X: {:open_map, [{to_domain_keys(atom()), {:var, :X}}]}})

      tx = unfold(node)
      rebuilt = open_map([{to_domain_keys(atom()), tx}])
      closed = closed_map([{to_domain_keys(atom()), tx}])

      assert subtype?(tx, rebuilt)
      refute empty?(opt_intersection(tx, rebuilt))
      refute subtype?(tx, closed)
      refute disjoint?(tx, closed)
    end

    test "real-world types" do
      ## integer linked list: X = {integer(), X} | nil
      int_list = int_linked_list()
      assert is_map_key(int_list, :tuple) and is_map_key(int_list, :atom)

      # {integer(), nil} <: X
      assert subtype?(tuple([integer(), atom([nil])]), int_list)
      # nil <: X
      assert subtype?(atom([nil]), int_list)
      # {integer(), {integer(), nil}} <: X
      assert subtype?(tuple([integer(), tuple([integer(), atom([nil])])]), int_list)
      # {integer(), integer()} </: X
      refute subtype?(tuple([integer(), integer()]), int_list)

      # Y = {number(), Y} | nil — integer list <: number list
      number_list = number_linked_list()
      assert subtype?(int_list, number_list)
      refute subtype?(number_list, int_list)

      ## json_value recursive type
      # json_value = nil | boolean() | number() | String.t() | [json_value()]
      #            | %{optional(String.t()) => json_value}
      json_value_node =
        recursive(:Json, %{
          Json:
            {:or,
             atom([nil])
             |> bare_union(boolean())
             |> bare_union(integer())
             |> bare_union(float())
             |> bare_union(binary()),
             {:or, {:list, {:var, :Json}},
              {:open_map, [{to_domain_keys(binary()), {:var, :Json}}]}}}
        })

      json_value = unfold(json_value_node)

      assert subtype?(atom([nil]), json_value)
      assert subtype?(list(binary()), json_value)
      assert subtype?(empty_map(), json_value)
      refute subtype?(pid(), json_value)

      ## IO.chardata recursive type
      chardata_node =
        recursive(:Char, %{
          Char:
            {:or,
             binary()
             |> bare_union(empty_list()),
             {:non_empty_list, integer() |> bare_union(binary()), {:tuple, [{:var, :Char}]}}}
        })

      chardata = unfold(chardata_node)

      assert subtype?(binary(), chardata)
      assert subtype?(empty_list(), chardata)
      assert subtype?(non_empty_list(integer(), tuple([empty_list()])), chardata)
      assert subtype?(non_empty_list(binary(), tuple([binary()])), chardata)
      refute subtype?(pid(), chardata)

      ## The chardata/0 constructor is the real unicode:chardata()
      assert subtype?(binary(), chardata())
      assert subtype?(empty_list(), chardata())
      assert subtype?(list(integer()), chardata())
      assert subtype?(list(binary()), chardata())
      assert subtype?(non_empty_list(integer(), binary()), chardata())
      # nested chardata, which the equation above does not admit
      assert subtype?(list(list(integer())), chardata())
      assert subtype?(list(list(list(binary()))), chardata())
      assert subtype?(list(non_empty_list(integer(), binary())), chardata())
      refute subtype?(list(atom()), chardata())
      refute subtype?(list(float()), chardata())
      refute subtype?(non_empty_list(integer(), atom()), chardata())
      refute subtype?(atom(), chardata())

      ## expression trees
      # Expr = integer() | {atom, Expr, Expr}, Binop = {atom, Expr, Expr}
      equations = %{
        Expr: {:or, integer(), {:tuple, [atom(), {:var, :Expr}, {:var, :Expr}]}},
        Binop: {:tuple, [atom(), {:var, :Expr}, {:var, :Expr}]}
      }

      nexpr_node = recursive(:Expr, equations)
      nbinop_node = recursive(:Binop, equations)

      texpr = unfold(nexpr_node)
      tbinop = unfold(nbinop_node)

      refute empty?(texpr)
      refute empty?(tbinop)

      # 42 is an Expr
      assert subtype?(integer(), texpr)

      # {:+, 1, 2} is an Expr and a Binop
      assert subtype?(tuple([atom(), integer(), integer()]), texpr)
      assert subtype?(tuple([atom(), integer(), integer()]), tbinop)

      # {:*, {:+, 1, 2}, 3} is an Expr
      inner = tuple([atom(), integer(), integer()])
      assert subtype?(tuple([atom(), inner, integer()]), texpr)
    end
  end

  describe "memoized emptiness" do
    # x_i = nil or {:t_i_j, x_j} for every j in 1..n: every equation refers
    # to every other one, so the same types are reached from many paths.
    defp dense_equations(n, drop \\ nil) do
      Map.new(1..n, fn i ->
        branches =
          for j <- 1..n, {i, j} != drop do
            {:tuple, [atom([:"t#{i}_#{j}"]), {:var, :"x#{j}"}]}
          end

        {:"x#{i}", Enum.reduce(branches, atom([nil]), &{:or, &2, &1})}
      end)
    end

    @tag timeout: 10_000
    test "compares equivalent copies of a densely recursive system" do
      equations = dense_equations(8)
      left = recursive(:x1, equations)
      right = recursive(:x1, Map.put(equations, :unused, term()))

      assert left != right
      assert subtype?(left, right)
      assert subtype?(right, left)
      assert equal?(left, right)

      # Removing one branch gives a strict subtype
      smaller = recursive(:x1, dense_equations(8, {8, 1}))
      assert subtype?(smaller, right)
      refute subtype?(right, smaller)
    end

    test "rolls back the results found under a failed assumption" do
      # Checking {k, j} assumes k is empty, then finds j = {k} empty under
      # that assumption, before finding k non-empty through {:a}. Asking j
      # again in the same check must not reuse the result found for j.
      equations = %{
        k: {:or, {:tuple, [{:var, :j}]}, {:tuple, [atom([:a])]}},
        j: {:tuple, [{:var, :k}]}
      }

      k = recursive(:k, equations)
      j = recursive(:j, equations)

      refute empty?(tuple([k, j]))
      refute empty?(tuple([j, k]))
      refute subtype?(tuple([k, j]), atom())
    end

    test "rolls back non-empty results found under a failed assumption" do
      # The field of x is {:b, term()} minus {:b, x}. Comparing x with a
      # copy skips negative maps whose fields look disjoint under an
      # assumption that is later found wrong, which makes some lines look
      # non-empty: those results must be dropped with the assumption.
      b = atom([:b])
      field = {:diff, {:tuple, [b, term()]}, {:or, b, {:tuple, [b, {:var, :x}]}}}
      equations = %{x: {:closed_map, [x: {field, false}]}}
      left = recursive(:x, equations)
      right = distinct_x(equations)

      refute empty?(left)
      assert subtype?(left, right)
      assert subtype?(right, left)

      # x is assumed empty, so the meet of {x} with {term()} is empty and the
      # negative {x} is skipped: the tuple part of x looks non-empty. Then x
      # is found non-empty through its list part, and the tuple part, which
      # is empty, is checked again.
      x =
        recursive(:x, %{
          x:
            {:or,
             {:diff, tuple([term()]),
              {:or, {:tuple, [{:var, :x}]}, {:tuple, [{:not, {:var, :x}}]}}},
             {:non_empty_list, integer()}}
        })

      tuples = Map.take(unfold(x), [:tuple])
      assert empty?(tuples)
      assert empty?(tuple([tuples, x]))
      assert empty?(tuple([x, tuples]))
      assert subtype?(tuple([x, tuples]), atom())

      # Same shape with closed maps
      m =
        recursive(:m, %{
          m:
            {:or,
             {:diff, closed_map(a: {term(), false}),
              {:or, {:closed_map, [a: {{:var, :m}, false}]},
               {:closed_map, [a: {{:not, {:var, :m}}, false}]}}}, {:non_empty_list, integer()}}
        })

      maps = Map.take(unfold(m), [:map])
      assert empty?(maps)
      assert empty?(tuple([m, maps]))
      assert subtype?(tuple([m, maps]), atom())

      # x = {map() and not r} is empty, as r contains every map
      t =
        recursive(:t, %{
          r: {:or, {:tuple, [{:var, :x}]}, open_map()},
          x:
            {:and, {:and, {:tuple, [term()]}, {:not, {:tuple, [{:var, :r}]}}},
             {:not, {:tuple, [{:not, open_map()}]}}},
          t: {:tuple, [{:var, :r}, {:var, :x}]}
        })

      assert empty?(t)
    end

    test "keeps the assumptions while applying functions" do
      # Comparing two intersections of arrows applies one of them to the
      # arguments of the other, and those arguments are the types being
      # compared. The names change the order of the arrows, which changes
      # the checks reached first, so we try several of them.
      for {lower, upper} <- [l: :u, u: :l, a: :b, b: :a, m: :n, n: :m, p: :q, q: :p] do
        equations = %{
          lower =>
            {:and, {:fun, [{:var, upper}], atom()},
             {:fun, [opt_union(integer(), atom())], term()}},
          upper => {:and, {:fun, [{:var, lower}], atom()}, {:fun, [integer()], term()}}
        }

        lower = recursive(lower, equations)
        upper = recursive(upper, equations)

        assert subtype?(lower, upper)
        refute subtype?(upper, lower)
        assert fun_apply(upper, [lower], false) == {:ok, atom()}
      end
    end

    test "early exits in map checks" do
      domain = to_domain_keys(atom())
      closed_b = closed_map(b: {integer(), false})

      # Checking t assumes t is empty, so the domain of the line is empty
      # and the closed negative map is checked field by field, until a
      # required field missing from it exits early.
      equations = %{
        t: {:diff, {:closed_map, [{domain, {:var, :t}}, {:a, {integer(), false}}]}, closed_b}
      }

      t = recursive(:t, equations)
      refute empty?(t)
      assert subtype?(t, recursive(:t, Map.put(equations, :unused, term())))

      # Intersecting map literals exits early when a required field is empty
      equations = %{
        u:
          {:or, atom([nil]),
           {:diff, {:closed_map, [{domain, {:var, :u}}, {:a, {integer(), false}}]}, closed_b}}
      }

      u = recursive(:u, equations)
      assert subtype?(closed_map(a: {integer(), false}), u)
      refute subtype?(u, atom([nil]))
    end
  end

  describe "type operators" do
    test "tuples" do
      # X = {integer(), X} | {integer(), atom()}
      nx =
        recursive(:X, %{X: {:or, tuple([integer(), atom()]), {:tuple, [integer(), {:var, :X}]}}})

      t = unfold(nx)

      assert {false, type} = tuple_fetch(t, 0)
      assert equal?(type, integer())
      assert {false, _type} = tuple_fetch(t, 1)

      result = tuple_values(t)
      assert subtype?(integer(), result)

      result = tuple_delete_at(t, 0)
      assert {false, _type} = tuple_fetch(result, 0)

      result = tuple_insert_at(t, 0, boolean())
      assert {false, type} = tuple_fetch(result, 0)
      assert equal?(type, boolean())

      # X = {X} | {atom()}
      nx =
        recursive(:X, %{X: {:or, tuple([atom()]), {:tuple, [{:var, :X}]}}})

      tx = unfold(nx)
      t = opt_difference(tx, tuple([atom()]))
      assert {false, type} = tuple_fetch(t, 0)
      assert equal?(type, tx)
    end

    test "maps" do
      # X = %{a: integer(), b: X} | %{a: integer(), b: atom()}
      nx =
        recursive(:X, %{
          X:
            {:or, closed_map(a: {integer(), false}, b: {atom(), false}),
             {:closed_map, a: {integer(), false}, b: {{:var, :X}, false}}}
        })

      assert {false, type} = map_fetch_key(unfold(nx), :a)
      assert equal?(type, integer())
      assert {false, _type} = map_fetch_key(unfold(nx), :b)
    end

    test "lists" do
      # X = non_empty_list(integer(), {X}) | non_empty_list(integer(), [])
      nx =
        recursive(:X, %{
          X:
            {:or, non_empty_list(integer(), empty_list()),
             {:non_empty_list, integer(), {:tuple, [{:var, :X}]}}}
        })

      assert {:ok, type} = list_hd(unfold(nx))
      assert equal?(type, integer())
      assert {:ok, _type} = list_tl(unfold(nx))

      # Recursive node as head element
      # X = non_empty_list(X, []) | non_empty_list(atom(), [])
      nx =
        recursive(:X, %{
          X:
            {:or, non_empty_list(atom(), empty_list()),
             {:non_empty_list, {:var, :X}, empty_list()}}
        })

      assert {:ok, _type} = list_hd(unfold(nx))
    end

    test "functions" do
      # X = {X} | {atom()}
      nx =
        recursive(:X, %{X: {:or, tuple([atom()]), {:tuple, [{:var, :X}]}}})

      assert {:ok, type} = fun_apply(fun([term()], integer()), [nx], false)
      assert equal?(type, integer())
    end
  end

  describe "printing" do
    test "prints a recursive node and an unfolding" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})

      assert to_quoted_string(node) == "recur(t1, nil or {t1})"
      assert to_quoted_string(unfold(node)) == "nil or {recur(t1, nil or {t1})}"
    end

    test "prints mutually recursive definitions" do
      node =
        recursive(:x, %{
          x: {:or, atom([nil]), {:tuple, [integer(), {:var, :y}]}},
          y: {:or, atom([nil]), {:tuple, [boolean(), {:var, :x}]}}
        })

      assert to_quoted_string(node) ==
               "recur(t1, nil or {integer(), recur(t2, nil or {boolean(), t1})})"
    end

    test "terminates on an intersection of recursive tuple fields" do
      equations = %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}}
      left = recursive(:x, equations)
      right = distinct_x(equations)
      type = bare_intersection(tuple([left]), tuple([right]))

      assert to_quoted_string(type) == "{recur(t1, nil or {t1})} and {recur(t1, nil or {t1})}"
    end

    test "keeps tuple exclusions restricted to tuples" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      type = bare_difference(tuple(), tuple([node]))

      assert to_quoted_string(type) == "{...} and not {recur(t1, nil or {t1})}"
    end

    test "terminates on an intersection of recursive map fields" do
      equations = %{
        x: {:or, atom([nil]), {:closed_map, a: {{:var, :x}, false}}}
      }

      left = recursive(:x, equations)
      right = distinct_x(equations)
      type = bare_intersection(closed_map(a: {left, false}), closed_map(a: {right, false}))

      assert to_quoted_string(type) ==
               "%{a: recur(t1, %{a: t1} or nil)} and %{a: recur(t1, %{a: t1} or nil)}"
    end

    test "prints key types, optional fields, and a recursive __struct__ field" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      type = closed_map([{to_domain_keys(integer()), node}, {:a, {node, true}}])

      assert to_quoted_string(type) ==
               "%{integer() => recur(t1, nil or {t1}), a: if_set(recur(t1, nil or {t1}))}"

      assert to_quoted_string(closed_map(__struct__: {node, false})) ==
               "%{__struct__: recur(t1, nil or {t1})}"
    end

    test "terminates on an intersection of recursive list elements" do
      equations = %{x: {:or, atom([nil]), {:non_empty_list, {:var, :x}}}}
      left = recursive(:x, equations)
      right = distinct_x(equations)
      type = bare_intersection(non_empty_list(left), non_empty_list(right))

      assert to_quoted_string(type) ==
               """
               non_empty_list(recur(t1, nil or non_empty_list(t1))) and
                 non_empty_list(recur(t1, nil or non_empty_list(t1)))\
               """
    end

    test "terminates on an intersection of recursive list tails" do
      equations = %{
        x: {:or, empty_list(), {:non_empty_list, integer(), {:tuple, [{:var, :x}]}}}
      }

      left = recursive(:x, equations)
      right = distinct_x(equations)
      type = bare_intersection(non_empty_list(integer(), left), non_empty_list(integer(), right))

      assert to_quoted_string(type) ==
               """
               non_empty_list(
                 integer(),
                 empty_list() or {recur(t1, empty_list() or non_empty_list(integer(), recur(t2, {t1})))}
               ) and
                 non_empty_list(
                   integer(),
                   empty_list() or {recur(t1, empty_list() or non_empty_list(integer(), recur(t2, {t1})))}
                 )\
               """
    end

    test "preserves the list element type in another tuple field" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      endings = bare_negation(non_empty_list(term(), term()))
      type = tuple([node, non_empty_list(integer(), endings)])

      assert to_quoted_string(type) ==
               "{recur(t1, nil or {t1}), non_empty_list(integer(), not non_empty_list(term(), term()))}"
    end

    test "list last types" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      endings = bare_negation(non_empty_list(term(), term()))
      to_quoted_string = &to_quoted_string(tuple([node, &1]))

      assert to_quoted_string.(non_empty_list(integer())) ==
               "{recur(t1, nil or {t1}), non_empty_list(integer())}"

      assert to_quoted_string.(non_empty_list(term(), term())) ==
               "{recur(t1, nil or {t1}), non_empty_list(term(), term())}"

      assert to_quoted_string.(non_empty_list(term(), endings)) ==
               "{recur(t1, nil or {t1}), non_empty_list(term(), term())}"

      assert to_quoted_string.(non_empty_list(integer(), atom())) ==
               "{recur(t1, nil or {t1}), non_empty_list(integer(), atom())}"

      assert to_quoted_string.(non_empty_list(integer(), bare_union(atom(), empty_list()))) ==
               "{recur(t1, nil or {t1}), non_empty_list(integer(), atom() or empty_list())}"

      assert to_quoted_string.(non_empty_list(integer(), node)) ==
               "{recur(t1, nil or {t1}), non_empty_list(integer(), recur(t1, nil or {t1}))}"

      assert to_quoted_string.(non_empty_list(node, endings)) ==
               """
               {recur(t1, nil or {t1}),
                non_empty_list(recur(t1, nil or {t1}), not non_empty_list(term(), term()))}\
               """
    end

    test "folds the lists of the tail into the elements after intersection" do
      equations = %{
        x: {:or, atom([nil]), {:non_empty_list, atom(), {:tuple, [{:var, :x}]}}}
      }

      left = recursive(:x, equations)
      right = distinct_x(equations)
      type = opt_intersection(non_empty_list(integer(), left), non_empty_list(integer(), right))

      assert to_quoted_string(type) ==
               """
               non_empty_list(
                 atom() or integer(),
                 nil or
                   {nil or
                      non_empty_list(
                        atom(),
                        {recur(t1, nil or non_empty_list(atom(), recur(t2, {t1})))} and
                          {recur(t1, nil or non_empty_list(atom(), recur(t2, {t1})))}
                      )}
               )\
               """
    end

    test "prints an intersection of recursive function results" do
      equations = %{x: {:or, atom([nil]), {:fun, [integer()], {:var, :x}}}}
      left = recursive(:x, equations)
      right = distinct_x(equations)

      assert to_quoted_string(bare_intersection(left, right)) ==
               """
               nil or
                 ((integer() -> recur(t1, nil or (integer() -> t1))) and
                    (integer() -> recur(t1, nil or (integer() -> t1))))\
               """
    end

    test "prints function exclusions with recursive arguments and results" do
      node = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})
      type = bare_difference(fun(1), fun([node], node))

      assert to_quoted_string(type) ==
               "fun(1) and not (recur(t1, nil or {t1}) -> recur(t1, nil or {t1}))"
    end

    test "prints both static and dynamic parts" do
      node =
        recursive(:x, %{x: {:or, atom([nil]), {:closed_map, a: {{:var, :x}, false}}}})

      static = closed_map(a: {node, false})
      type = bare_union(static, dynamic(bare_union(static, integer())))

      assert to_quoted_string(type) ==
               "dynamic(%{a: recur(t1, %{a: t1} or nil)} or integer()) or %{a: recur(t1, %{a: t1} or nil)}"
    end

    test "hides the empty literals of lower bounds" do
      # The lower bound of {:leaf, dynamic()} is {:leaf, none()}
      x =
        recursive(:x, %{
          x:
            {:or, atom([nil]),
             {:or, {:tuple, [atom([:leaf]), dynamic()]}, {:tuple, [{:var, :x}]}}}
        })

      assert to_quoted_string(x) ==
               "dynamic(nil or {:leaf, term()} or {recur(t1, nil or {:leaf, term()} or {t1})}) or nil or\n  {recur(t1, nil or {t1})}"

      m =
        recursive(:m, %{
          m:
            {:or, {:closed_map, [leaf: {dynamic(), false}]},
             {:closed_map, [x: {integer(), false}]}}
        })

      assert to_quoted_string(m) == "dynamic(%{leaf: term()}) or %{x: integer()}"

      t =
        recursive(:t, %{
          t: {:or, {:tuple, [atom([:leaf]), dynamic()]}, {:tuple, [atom([:x]), integer()]}}
        })

      assert to_quoted_string(t) ==
               "dynamic({:leaf, term()} and not {:x, integer()}) or {:x, integer()}"
    end

    test "lifts dynamic types out of equations" do
      # Negative positions take the opposite bound
      assert equal?(
               recursive(:x, %{x: {:fun, [dynamic()], integer()}}),
               fun([dynamic()], integer())
             )

      assert equal?(
               recursive(:x, %{x: {:diff, atom(), dynamic(atom([:a]))}}),
               bare_difference(atom(), dynamic(atom([:a])))
             )

      # X- and X+ refer to each other through function arguments
      x = recursive(:x, %{x: {:or, integer(), {:fun, [{:var, :x}], dynamic()}}})

      lower =
        recursive(:lower, %{
          lower: {:or, integer(), {:fun, [{:var, :upper}], none()}},
          upper: {:or, integer(), {:fun, [{:var, :lower}], term()}}
        })

      upper =
        recursive(:upper, %{
          lower: {:or, integer(), {:fun, [{:var, :upper}], none()}},
          upper: {:or, integer(), {:fun, [{:var, :lower}], term()}}
        })

      assert equal?(lower_bound(x), lower)
      assert equal?(upper_bound(x), upper)

      # Lists of a gradual recursive type are gradual at the top
      t = recursive(:t, %{t: {:or, dynamic(), {:or, empty_list(), {:list, {:var, :t}}}}})
      assert gradual?(t)
      assert equal?(opt_intersection(t, list(integer())), bare_intersection(t, list(integer())))
    end

    test "lifts dynamic(integer()) out of a recursive definition" do
      node = recursive(:x, %{x: dynamic(integer())})

      assert to_quoted_string(tuple([node])) == "dynamic({integer()})"
      assert gradual?(recursive(:x, %{x: {:closed_map, [a: {dynamic(), false}]}}))
    end

    test "numbers nested definitions by depth" do
      child = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [{:var, :x}]}}})

      parent =
        recursive(:x, %{x: {:or, atom([nil]), {:tuple, [child, {:var, :x}]}}})

      assert to_quoted_string(parent) == "recur(t1, nil or {recur(t2, nil or {t2}), t1})"
    end
  end

  describe "optimized set operations" do
    # The opt_* operations recurse into tuple elements, map field values and
    # list heads/tails. When those contain recursive nodes, the operations must
    # detect that they are revisiting the same pair of BDDs and terminate.
    #
    # Results are checked against a closed-form expectation where one exists,
    # and against the bare_* operations (recursion-safe by construction) otherwise.

    ## Recursive type builders. Each call builds fresh nodes, so two calls
    ## produce alpha-equivalent types with distinct node identities.

    # X = {integer(), X} | nil, as a node
    defp int_list_node() do
      recursive(:X, %{X: {:or, atom([nil]), {:tuple, [integer(), {:var, :X}]}}})
    end

    # M = %{a: M} | nil, as a node
    defp rec_map_node() do
      recursive(:M, %{M: {:or, atom([nil]), {:closed_map, a: {{:var, :M}, false}}}})
    end

    defp rec_map(), do: unfold(rec_map_node())

    # M = %{a: M, b: descr} | nil
    defp rec_map_with(descr) do
      recursive(:M, %{
        M: {:or, atom([nil]), {:closed_map, a: {{:var, :M}, false}, b: {descr, false}}}
      })
      |> unfold()
    end

    # M = %{atom() => M}
    defp domain_map() do
      recursive(:M, %{M: {:open_map, [{to_domain_keys(atom()), {:var, :M}}]}})
      |> unfold()
    end

    # L = non_empty_list(integer(), {L}) | []
    defp tail_list() do
      recursive(:L, %{
        L: {:or, empty_list(), {:non_empty_list, integer(), {:tuple, [{:var, :L}]}}}
      })
      |> unfold()
    end

    # L = non_empty_list(integer(), {L}) | atom(terminators) — an improper list
    defp improper_list(terminators) do
      recursive(:L, %{
        L: {:or, atom(terminators), {:non_empty_list, integer(), {:tuple, [{:var, :L}]}}}
      })
      |> unfold()
    end

    # E = {E, E} — no base case, so semantically empty
    defp empty_rec() do
      recursive(:E, %{E: {:tuple, [{:var, :E}, {:var, :E}]}})
      |> unfold()
    end

    test "required recursive map fields defer emptiness checks" do
      map =
        recursive(:M, %{M: {:closed_map, a: {{:var, :M}, false}}})
        |> unfold()

      assert empty?(map)
      assert map_fetch_key(dynamic(map), :a) == :badmap
    end

    # X = {integer(), Y} | nil and Y = {boolean(), X} | nil
    defp mutual_tuples() do
      equations = %{
        X: {:or, atom([nil]), {:tuple, [integer(), {:var, :Y}]}},
        Y: {:or, atom([nil]), {:tuple, [boolean(), {:var, :X}]}}
      }

      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      {unfold(nx), unfold(ny)}
    end

    test "PR example: X = nil | {integer(), X} intersected with itself" do
      node = int_list_node()
      tx = unfold(node)

      # All argument shapes must terminate: node/node, node/descr, descr/descr
      assert equal?(opt_intersection(node, node), tx)
      assert equal?(opt_intersection(node, tx), tx)
      assert equal?(opt_intersection(tx, node), tx)
      assert equal?(opt_intersection(tx, tx), tx)

      # Remaining operations on the same type
      assert equal?(opt_union(tx, tx), tx)
      assert empty?(opt_difference(tx, tx))

      neg = opt_negation(tx)
      assert empty?(opt_intersection(tx, neg))
      assert equal?(opt_union(tx, neg), term())
      assert equal?(opt_negation(neg), tx)
    end

    test "fast paths accept nodes" do
      node = int_list_node()
      tx = unfold(node)

      assert equal?(opt_union(none(), node), tx)
      assert equal?(opt_union(node, none()), tx)
      assert equal?(opt_union(term(), node), term())
      assert equal?(opt_intersection(term(), node), tx)
      assert equal?(opt_intersection(node, term()), tx)
      assert equal?(opt_difference(node, none()), tx)
      assert equal?(opt_difference(node, term()), none())
    end

    test "set operations on nodes built with constructors" do
      ## map intersection inside nodes
      # X = %{a: %{a: X}} | %{a: %{a: atom()}}
      # Y = %{a: %{a: X}} | %{a: %{a: atom()}}
      equations = %{
        X:
          {:or, closed_map(a: {closed_map(a: {atom(), false}), false}),
           {:closed_map, a: {{:closed_map, a: {{:var, :X}, false}}, false}}},
        Y:
          {:or, closed_map(a: {closed_map(a: {atom(), false}), false}),
           {:closed_map, a: {{:closed_map, a: {{:var, :Y}, false}}, false}}}
      }

      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      tx = unfold(nx)
      ty = unfold(ny)

      refute empty?(opt_intersection(tx, ty))
      assert equal?(opt_union(tx, ty), tx)

      # X = {{X}} | {{atom()}}
      # Y = {{Y}} | {{atom()}}
      equations = %{
        X: {:or, tuple([tuple([atom()])]), {:tuple, [{:tuple, [{:var, :X}]}]}},
        Y: {:or, tuple([tuple([atom()])]), {:tuple, [{:tuple, [{:var, :Y}]}]}}
      }

      nx = recursive(:X, equations)
      ny = recursive(:Y, equations)

      tx = unfold(nx)
      ty = unfold(ny)
      refute empty?(opt_intersection(tx, ty))
      assert equal?(opt_union(tx, ty), tx)
    end

    test "intersection of alpha-equivalent recursive types" do
      # Same shape built twice: distinct node identities, same semantics.
      # The seen set must recognize repetition by BDD, not by node identity.
      head_list = fn ->
        recursive(:L, %{
          L:
            {:or, non_empty_list(integer(), empty_list()),
             {:non_empty_list, {:var, :L}, empty_list()}}
        })
        |> unfold()
      end

      builders = [
        tuple_list: &int_linked_list/0,
        binary_tree: fn -> binary_tree(integer()) end,
        map: &rec_map/0,
        map_domain: &domain_map/0,
        tail_list: &tail_list/0,
        head_list: head_list
      ]

      for {label, builder} <- builders do
        a = builder.()
        b = builder.()

        assert equal?(opt_intersection(a, b), a),
               "#{label}: intersection of alpha-equivalent copies should equal the type"
      end
    end

    test "intersection of overlapping recursive types" do
      int_list = int_linked_list()
      number_list = number_linked_list()

      # int lists are a subtype of number lists
      assert equal?(opt_intersection(int_list, number_list), int_list)
      assert equal?(opt_intersection(number_list, int_list), int_list)

      # int and float lists only share the base case
      float_list = linked_list(float())

      assert equal?(opt_intersection(int_list, float_list), atom([nil]))

      # trees
      int_tree = binary_tree(integer())
      number_tree = binary_tree(bare_union(integer(), float()))
      assert equal?(opt_intersection(int_tree, number_tree), int_tree)

      # mutual recursion crosses two equations before repeating
      {tx, ty} = mutual_tuples()
      assert equal?(opt_intersection(tx, tx), tx)
      assert equal?(opt_intersection(tx, ty), atom([nil]))

      # recursive maps where one field is wider
      t_int = rec_map_with(integer())
      t_number = rec_map_with(bare_union(integer(), float()))
      assert equal?(opt_intersection(t_int, t_number), t_int)

      # an empty recursive type intersected with a non-empty one
      assert empty?(opt_intersection(empty_rec(), int_list))
    end

    test "union of recursive types" do
      int_list = int_linked_list()
      number_list = number_linked_list()

      # same descr and alpha-equivalent copies
      assert equal?(opt_union(int_list, int_list), int_list)
      assert equal?(opt_union(int_list, int_linked_list()), int_list)

      # subtype absorption
      assert equal?(opt_union(int_list, number_list), number_list)
      assert equal?(opt_union(number_list, int_list), number_list)

      # map union with one differing key holding recursive nodes: this is the
      # one_key_difference strategy, which recursively unions the field values
      m1 = rec_map()
      m2 = rec_map()
      assert equal?(opt_union(m1, m2), m1)

      # one differing non-recursive key next to a shared recursive node
      node = rec_map_node()

      union =
        opt_union(
          closed_map(a: {node, false}, b: {integer(), false}),
          closed_map(a: {node, false}, b: {float(), false})
        )

      assert equal?(
               union,
               closed_map(a: {node, false}, b: {bare_union(integer(), float()), false})
             )

      # tuple union with one differing index holding recursive nodes
      union = opt_union(tuple([integer(), node]), tuple([float(), node]))
      assert equal?(union, tuple([bare_union(integer(), float()), node]))

      # empty recursive type is a neutral element
      assert equal?(opt_union(empty_rec(), int_list), int_list)
    end

    test "difference of recursive types" do
      int_list = int_linked_list()
      number_list = number_linked_list()

      # differences that should be empty
      assert empty?(opt_difference(int_list, int_list))
      assert empty?(opt_difference(int_list, int_linked_list()))
      assert empty?(opt_difference(int_list, number_list))

      # a strict difference: number lists that are not int lists
      diff = opt_difference(number_list, int_list)
      refute empty?(diff)
      assert subtype?(tuple([float(), atom([nil])]), diff)

      # recursive maps, alpha-equivalent: one_key_difference recursion
      assert empty?(opt_difference(rec_map(), rec_map()))

      # improper lists with different terminators: recursion through the tail
      ta = improper_list([:a, :b])
      tb = improper_list([:a])
      diff = opt_difference(ta, tb)
      assert subtype?(atom([:b]), diff)
      refute empty?(diff)
      assert empty?(opt_difference(tb, ta))

      # top map minus a recursive single key open map, which unfolds
      # back into the same leaf: X = %{..., a: X} (X is empty)
      x =
        recursive(:X, %{X: {:open_map, a: {{:var, :X}, false}}})

      assert equal?(opt_difference(open_map(), x), open_map())

      # Y = %{..., a: Z}, Z = Y | nil
      y =
        recursive(:Y, %{
          Y: {:open_map, a: {{:var, :Z}, false}},
          Z: {:or, atom([nil]), {:var, :Y}}
        })

      diff = opt_difference(open_map(), y)
      assert equal?(diff, bare_difference(open_map(), y))
      assert subtype?(closed_map(a: {integer(), false}), diff)
      refute subtype?(closed_map(a: {closed_map(a: {atom([nil]), false}), false}), diff)
    end

    test "difference reaching the same recursive pair under different operations" do
      # opt_map_leaf_one_key_difference computes the difference, union or
      # intersection of the same pair of field values depending on the shape
      # of the surrounding BDD. The seen set must key on the operation as well.
      # No closed forms here, so results are checked against the bare ops.
      node_a = rec_map_node()
      node_b = rec_map_node()

      m_at = closed_map(a: {node_a, false}, t: {atom(), false})
      m_az = closed_map(a: {node_a, false}, t: {atom([:z]), false})
      m_bt = closed_map(a: {node_b, false}, t: {atom(), false})
      m_bz = closed_map(a: {node_b, false}, t: {atom([:z]), false})

      # a left BDD with union/negation structure makes the leaf difference
      # request the union of the recursive field values (type: :union)
      for left <- [bare_difference(m_at, m_az), bare_union(m_at, m_az)] do
        assert equal?(opt_difference(left, m_bt), bare_difference(left, m_bt))
      end

      # a negated right side exercises the same leaves under negation
      neg = bare_negation(m_bt)

      assert equal?(opt_difference(m_at, neg), bare_difference(m_at, neg))

      assert equal?(opt_intersection(m_at, neg), bare_intersection(m_at, neg))

      # a structured right side exercises the intersection context (type: :intersection)
      for right <- [bare_difference(m_bt, m_bz), bare_union(m_bt, m_bz)] do
        assert equal?(opt_difference(m_at, right), bare_difference(m_at, right))
      end

      # double negation through opt operations
      ta = unfold(node_a)
      assert equal?(opt_negation(opt_negation(ta)), ta)
    end

    test "operations on dynamic recursive types" do
      int_list = int_linked_list()
      number_list = number_linked_list()

      combos = [
        {dynamic(int_list), int_list},
        {int_list, dynamic(int_list)},
        {dynamic(int_list), dynamic(number_list)},
        {dynamic(int_list), number_list},
        {number_list, dynamic(int_list)}
      ]

      for {left, right} <- combos, op <- [:union, :intersection, :difference] do
        assert equal?(opt_op(op, left, right), bare_op(op, left, right)),
               "opt_#{op} disagrees with bare_#{op} on dynamic combination"
      end

      # gradual element inside the recursive definition itself
      build = fn ->
        recursive(:X, %{X: {:or, atom([nil]), {:tuple, [dynamic(integer()), {:var, :X}]}}})
        |> unfold()
      end

      tx = build.()
      ty = build.()

      # Gradual parts hidden behind a recursive node are not lifted to the
      # top of the descr (split_dynamic/1 treats nodes as static), so the
      # equal? oracle is imprecise on these types: even bare_intersection of
      # tx with an alpha-equivalent copy is not equal? to tx. We require
      # termination and agreement on concrete witnesses instead.
      witness = tuple([dynamic(integer()), atom([nil])])

      for op <- [:union, :intersection, :difference] do
        opt = opt_op(op, tx, ty)
        bare = bare_op(op, tx, ty)

        assert subtype?(witness, opt) == subtype?(witness, bare) and
                 empty?(opt) == empty?(bare),
               "gradual element #{op}: opt and bare disagree on witnesses"
      end
    end

    test "operations on nested mixed-constructor recursion" do
      # map <-> tuple mutual recursion: P = %{items: Q} | nil, Q = {integer(), P} | nil
      build_pq = fn ->
        recursive(:P, %{
          P: {:or, atom([nil]), {:closed_map, items: {{:var, :Q}, false}}},
          Q: {:or, atom([nil]), {:tuple, [integer(), {:var, :P}]}}
        })
        |> unfold()
      end

      tp1 = build_pq.()
      tp2 = build_pq.()

      assert equal?(opt_intersection(tp1, tp2), tp1)
      assert equal?(opt_union(tp1, tp2), tp1)
      assert empty?(opt_difference(tp1, tp2))

      # recursion through a list of maps: E = list(%{next: E} | nil)
      build_e = fn ->
        recursive(:E, %{
          E: {:list, {:or, atom([nil]), {:closed_map, next: {{:var, :E}, false}}}}
        })
        |> unfold()
      end

      te1 = build_e.()
      te2 = build_e.()
      assert equal?(opt_intersection(te1, te2), te1)
      assert equal?(opt_union(te1, te2), te1)
      assert empty?(opt_difference(te1, te2))

      # json against an alpha-equivalent copy, checked against the bare ops
      build_json = fn ->
        recursive(:Json, %{
          Json:
            {:or,
             atom([nil])
             |> bare_union(boolean())
             |> bare_union(integer())
             |> bare_union(float())
             |> bare_union(binary()),
             {:or, {:list, {:var, :Json}},
              {:open_map, [{to_domain_keys(binary()), {:var, :Json}}]}}}
        })
        |> unfold()
      end

      json1 = build_json.()
      json2 = build_json.()

      for op <- [:union, :intersection, :difference] do
        assert equal?(opt_op(op, json1, json2), bare_op(op, json1, json2)),
               "opt_#{op} disagrees with bare_#{op} on json"
      end
    end

    ## The systematic sweep: every opt operation must agree with its bare
    ## counterpart over a zoo of recursive types. Failures are accumulated
    ## so a regression reports every broken combination at once.

    defp opt_op(:union, left, right), do: opt_union(left, right)
    defp opt_op(:intersection, left, right), do: opt_intersection(left, right)
    defp opt_op(:difference, left, right), do: opt_difference(left, right)

    defp bare_op(:union, left, right), do: bare_union(left, right)
    defp bare_op(:intersection, left, right), do: bare_intersection(left, right)
    defp bare_op(:difference, left, right), do: bare_difference(left, right)

    defp agreement_error(fun) do
      if fun.(), do: [], else: ["optimized and bare results disagree"]
    end

    # Covers every structural kind the optimized operations recurse into,
    # plus non-recursive controls.
    defp opt_zoo do
      {mutual, _} = mutual_tuples()

      [
        int_list: int_linked_list(),
        number_list: number_linked_list(),
        int_tree: binary_tree(integer()),
        mutual: mutual,
        rec_map: rec_map(),
        rec_map_int: rec_map_with(integer()),
        map_domain: domain_map(),
        tail_list: tail_list(),
        improper_list: improper_list([:stop, :halt]),
        empty_rec: empty_rec(),
        plain_tuple: tuple([integer(), atom()]),
        plain_scalar: bare_union(atom([nil]), integer())
      ]
    end

    test "systematic: opt operations agree with bare operations over the zoo" do
      # Two zoos, so same-name pairs are alpha-equivalent, not identical
      zoo1 = opt_zoo()
      zoo2 = opt_zoo()

      binary_errors =
        for {name1, t1} <- zoo1,
            {name2, t2} <- zoo2,
            op <- [:union, :intersection, :difference],
            error <- agreement_error(fn -> equal?(opt_op(op, t1, t2), bare_op(op, t1, t2)) end) do
          "#{name1} #{op} #{name2}: #{error}"
        end

      negation_errors =
        for {name, t} <- zoo1,
            error <- agreement_error(fn -> equal?(opt_negation(t), bare_negation(t)) end) do
          "negation of #{name}: #{error}"
        end

      errors = binary_errors ++ negation_errors

      if errors != [] do
        flunk("#{length(errors)} optimized operation(s) failed:\n" <> Enum.join(errors, "\n"))
      end
    end
  end

  describe "public functions accept nodes" do
    # A non-recursive node unfolds to the descr itself, so every function
    # must return the same result for the node, as root or as dynamic part.
    defp assert_node(descr, fun) do
      node = recursive_node(descr)
      assert fun.(node) == fun.(descr)
      assert fun.(dynamic(node)) == fun.(dynamic(descr))
    end

    test "set operations accept nodes" do
      n = recursive_node(integer())
      assert equal?(bare_union(n, float()), bare_union(integer(), float()))
      assert equal?(bare_union(atom(), n), bare_union(atom(), integer()))
      assert equal?(opt_union(n, float()), bare_union(integer(), float()))

      n = recursive_node(bare_union(integer(), atom()))
      assert equal?(bare_intersection(n, integer()), integer())
      assert equal?(opt_intersection(n, integer()), integer())
      assert equal?(opt_intersection(atom(), n), atom())

      n = recursive_node(bare_union(integer(), float()))
      float_node = recursive_node(float())
      assert equal?(bare_difference(n, float()), integer())
      assert equal?(opt_difference(n, float()), integer())
      assert equal?(opt_difference(bare_union(integer(), float()), float_node), integer())
      assert equal?(opt_negation(float_node), opt_negation(float()))
    end

    test "set operations and relations" do
      assert_node(integer(), &bare_union(&1, atom()))
      assert_node(integer(), &bare_intersection(&1, integer()))
      assert_node(integer(), &bare_difference(&1, atom()))
      assert_node(integer(), &bare_negation/1)
      assert_node(integer(), &opt_union(&1, atom()))
      assert_node(integer(), &opt_intersection(&1, integer()))
      assert_node(integer(), &opt_difference(&1, atom()))
      assert_node(integer(), &opt_negation/1)
      assert_node(integer(), &empty?/1)
      assert_node(integer(), &subtype?(&1, integer()))
      assert_node(integer(), &subtype?(integer(), &1))
      assert_node(integer(), &equal?(&1, integer()))
      assert_node(integer(), &disjoint?(&1, atom()))
    end

    test "bounds and predicates" do
      # The dynamic part is never a node
      assert dynamic(recursive_node(integer())) == dynamic(integer())

      assert_node(integer(), &upper_bound/1)
      assert_node(integer(), &lower_bound/1)
      assert_node(dynamic(integer()), &upper_bound/1)
      assert_node(dynamic(integer()), &lower_bound/1)
      assert_node(dynamic(integer()), &gradual?/1)
      assert_node(dynamic(integer()), &only_gradual?/1)
      assert_node(integer(), &term_type?/1)
      assert_node(atom([:a]), &singleton?/1)
      assert_node(empty_list(), &empty_list_type?/1)
      assert_node(float(), &float_type?/1)
      assert_node(binary(), &bitstring_type?/1)
      assert_node(bitstring(), &bitstring_no_binary_type?/1)
      assert_node(boolean(), &booleaness/1)
      assert_node(atom([nil]), &truthiness/1)
      assert_node(atom([:a, :b]), &atom_fetch/1)
      assert_node(integer(), &to_domain_keys/1)
      assert_node(integer(), &compatible?(&1, integer()))
      assert_node(integer(), &compatible?(integer(), &1))
      assert_node(integer(), &compatible_intersection(&1, integer()))
      assert_node(integer(), &compatible_intersection(integer(), &1))
    end

    test "functions" do
      assert_node(args_to_domain([integer()]), &domain_to_args/1)
      assert_node(args_to_domain([integer()]), &domain_to_flat_args(&1, 1))
      assert_node(fun([integer()], atom()), &fun_apply(&1, [integer()], false))
      assert_node(fun([integer()], atom()), &fun_apply_or_none(&1, [integer()]))
    end

    test "lists" do
      assert_node(list(integer()), &list_of/1)
      assert_node(non_empty_list(integer()), &list_hd/1)
      assert_node(non_empty_list(integer()), &list_tl/1)
    end

    test "maps" do
      map = closed_map(a: {integer(), false})
      update = fn value, optional? -> {value, optional?} end

      assert_node(map, &map_fetch_key(&1, :a))
      assert_node(map, &map_to_list/1)
      assert_node(map, &map_get(&1, atom([:a])))
      assert_node(map, &map_put(&1, atom([:b]), float()))
      assert_node(map, &map_put(&1, term(), term()))
      assert_node(map, &map_put_key(&1, :b, float()))
      assert_node(map, &map_update(&1, atom([:a]), float(), :keep, true))
      assert_node(map, &map_update_fun(&1, atom([:a]), update, :keep, true))

      assert_node(atom([:a]), &map_get(map, &1))
      assert_node(atom([:a]), &map_put(map, &1, float()))
      assert_node(atom([:a]), &map_update(map, &1, float(), :keep, true))
      assert_node(atom([:a]), &map_update_fun(map, &1, update, :keep, true))
    end

    test "tuples" do
      tuple = tuple([integer(), atom()])

      assert_node(tuple, &tuple_fetch(&1, 0))
      assert_node(tuple, &tuple_values/1)
      assert_node(tuple, &tuple_delete_at(&1, 0))
      assert_node(tuple, &tuple_insert_at(&1, 0, float()))
      assert_node(tuple, &tuple_replace_at(&1, 0, float()))
    end
  end
end
