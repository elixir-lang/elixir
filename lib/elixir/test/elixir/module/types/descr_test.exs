# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

Code.require_file("type_helper.exs", __DIR__)

defmodule NoFieldsStruct do
  defstruct []
end

defmodule Decimal do
  defstruct [:sign, :coef, :exp]
end

defmodule Module.Types.DescrTest do
  use ExUnit.Case, async: true

  import Module.Types.Descr
  doctest Module.Types.Descr, import: true
  defmacro domain_key(arg) when is_atom(arg), do: [arg]

  defp number(), do: opt_union(integer(), float())
  defp empty_tuple(), do: tuple([])
  defp tuple_of_size_at_least(n) when is_integer(n), do: open_tuple(List.duplicate(term(), n))
  defp tuple_of_size(n) when is_integer(n) and n >= 0, do: tuple(List.duplicate(term(), n))

  defp list(elem_type, tail_type),
    do: opt_union(empty_list(), non_empty_list(elem_type, tail_type))

  defp map_with_default(descr), do: open_map([{to_domain_keys(:term), descr}])

  defp projected_negative_map(size) do
    Enum.reduce(1..size, open_map(k: {open_map(), false}, x: {term(), false}), fn index, acc ->
      opt_difference(
        acc,
        open_map([
          {:k, {open_map([{String.to_unsafe_atom("value#{index}"), {integer(), false}}]), false}},
          {String.to_unsafe_atom("field#{index}"), {integer(), false}}
        ])
      )
    end)
  end

  defp projected_negative_tuple(size) do
    Enum.reduce(1..size, open_tuple([open_tuple([]), term()]), fn index, acc ->
      opt_difference(
        acc,
        open_tuple([
          open_tuple([atom([String.to_unsafe_atom("value#{index}")])]),
          integer()
        ])
      )
    end)
  end

  describe "union" do
    test "bitmap" do
      assert opt_union(integer(), float()) == opt_union(float(), integer())
    end

    test "term" do
      assert opt_union(term(), float()) == term()
      assert opt_union(term(), binary()) == term()
    end

    test "none" do
      assert opt_union(none(), float()) == float()
      assert opt_union(none(), binary()) == binary()
    end

    test "atom" do
      assert opt_union(atom(), atom([:a])) == atom()
      assert opt_union(atom([:a]), atom([:b])) == atom([:a, :b])
      assert opt_union(atom([:a]), opt_negation(atom([:b]))) == opt_negation(atom([:b]))

      assert opt_union(opt_negation(atom([:a, :b])), opt_negation(atom([:b, :c])))
             |> equal?(opt_negation(atom([:b])))
    end

    test "all primitive types" do
      all = [
        atom(),
        integer(),
        float(),
        bitstring(),
        open_map(),
        non_empty_list(term(), term()),
        empty_list(),
        tuple(),
        fun(),
        pid(),
        port(),
        reference()
      ]

      assert Enum.reduce(all, &opt_union/2) |> equal?(term())
    end

    test "dynamic" do
      assert equal?(opt_union(dynamic(), dynamic()), dynamic())
      assert equal?(opt_union(dynamic(), term()), term())
      assert equal?(opt_union(term(), dynamic()), term())

      assert equal?(opt_union(dynamic(atom()), atom()), atom())
      refute equal?(opt_union(dynamic(atom()), atom()), dynamic(atom()))
    end

    test "tuple" do
      assert equal?(opt_union(tuple(), tuple()), tuple())

      t = tuple([integer(), atom()])
      assert equal?(opt_union(t, t), t)

      assert opt_union(tuple([integer(), atom()]), tuple([float(), atom()]))
             |> equal?(tuple([opt_union(integer(), float()), atom()]))

      assert opt_union(tuple([integer(), atom()]), tuple([integer(), binary()]))
             |> equal?(tuple([integer(), opt_union(atom(), binary())]))

      assert open_tuple([atom()])
             |> opt_union(tuple([atom(), integer()]))
             |> equal?(open_tuple([atom()]))

      assert tuple([opt_union(integer(), atom())])
             |> opt_difference(open_tuple([atom()]))
             |> equal?(tuple([integer()]))

      # Test union of open tuple
      # We assert using == on purpose as we want to return open tuples
      assert opt_union(open_tuple([]), tuple([atom()])) == open_tuple([])

      assert opt_union(open_tuple([]), opt_difference(open_tuple([]), tuple([atom()]))) ==
               open_tuple([])

      assert opt_union(opt_difference(open_tuple([]), tuple([atom()])), open_tuple([])) ==
               open_tuple([])
    end

    test "map" do
      assert equal?(opt_union(open_map(), open_map()), open_map())
      assert equal?(opt_union(closed_map(a: {integer(), false}), open_map()), open_map())

      assert equal?(
               opt_union(
                 closed_map(a: {integer(), false}),
                 opt_negation(closed_map(a: {integer(), false}))
               ),
               term()
             )

      a_integer_open = open_map(a: {integer(), false})
      assert equal?(opt_union(closed_map(a: {integer(), false}), a_integer_open), a_integer_open)

      closed = closed_map(a: {integer(), false}, b: {atom(), false})
      open = open_map(a: {integer(), false}, b: {boolean(), false})

      assert subtype?(closed, opt_union(closed, open))
      assert subtype?(open, opt_union(closed, open))
      assert subtype?(closed, opt_union(open, closed))
      assert subtype?(open, opt_union(open, closed))

      # Domain key types
      atom_to_atom = open_map([{domain_key(:atom), atom()}])
      atom_to_integer = open_map([{domain_key(:atom), integer()}])

      # Test union identity and different type maps
      assert opt_union(atom_to_atom, atom_to_atom) == atom_to_atom

      # Test subtype relationships with domain key maps
      refute open_map([{domain_key(:atom), opt_union(atom(), integer())}])
             |> subtype?(opt_union(atom_to_atom, atom_to_integer))

      assert opt_union(atom_to_atom, atom_to_integer)
             |> subtype?(open_map([{domain_key(:atom), opt_union(atom(), integer())}]))

      # Test unions with empty map
      assert opt_union(empty_map(), open_map([{domain_key(:integer), atom()}]))
             |> equal?(open_map([{domain_key(:integer), atom()}]))

      # Test union of open map
      # We assert using == on purpose as we want to return open maps
      assert opt_union(open_map(), open_map([{domain_key(:integer), atom()}])) == open_map()

      assert opt_union(open_map(), opt_difference(open_map(), closed_map(foo: {atom(), false}))) ==
               open_map()

      assert opt_union(opt_difference(open_map(), closed_map(foo: {atom(), false})), open_map()) ==
               open_map()

      # Ensure no duplicate, no matter the order
      assert opt_union(
               open_map(a: {integer(), false}),
               open_map(a: {number(), false}, b: {binary(), false})
             )
             |> opt_union(open_map(a: {integer(), false})) ==
               opt_union(
                 open_map(a: {number(), false}, b: {binary(), false}),
                 open_map(a: {integer(), false})
               )
               |> opt_union(open_map(a: {integer(), false}))
    end

    test "list" do
      assert opt_union(list(term()), list(term())) |> equal?(list(term()))
      assert opt_union(list(integer()), list(term())) |> equal?(list(term()))

      assert opt_union(opt_difference(list(term()), list(integer())), list(integer()))
             |> equal?(list(term()))
    end

    test "fun" do
      assert equal?(opt_union(fun(), fun()), fun())
      assert equal?(opt_union(fun(), none_fun(1)), fun())

      dynamic_fun = opt_intersection(fun(), dynamic())
      assert equal?(opt_union(dynamic_fun, fun()), fun())
    end

    test "removes leaves already in the union" do
      # The names below are chosen so the literals are ordered as x1 < y1 < a,
      # so `a` is stored in the union of `y1 or a` and `a and not x1` is stored
      # as `{x1, none, none, a}`, where `a` must be removed from its dual node.
      a = closed_map(a: {integer(), false}, b: {term(), false})
      x1 = closed_map(a: {integer(), false}, b: {atom([:x1]), false})
      y1 = closed_map(c: {atom([:y1]), false}, d: {term(), false})

      union = bare_union(y1, a)
      assert bare_union(bare_difference(a, x1), union) == union
    end

    test "optimizations (maps)" do
      # The tests are checking the actual implementation, not the semantics.
      # This is why we are using structural comparisons.
      # It's fine to remove these if the implementation changes, but breaking
      # these might have an important impact on compile times.

      # Optimization one: same tags, all but one key are structurally equal
      assert opt_union(
               open_map(a: {float(), false}, b: {atom(), false}),
               open_map(a: {integer(), false}, b: {atom(), false})
             )
             |> equal?(open_map(a: {opt_union(float(), integer()), false}, b: {atom(), false}))

      assert opt_union(
               closed_map(a: {float(), false}, b: {atom(), false}),
               closed_map(a: {integer(), false}, b: {atom(), false})
             ) == closed_map(a: {opt_union(float(), integer()), false}, b: {atom(), false})

      # Optimization two: we can tell that one map is a subtype of the other:
      assert opt_union(
               closed_map(a: {term(), false}, b: {term(), false}),
               closed_map(a: {float(), false}, b: {binary(), false})
             ) == closed_map(a: {term(), false}, b: {term(), false})

      assert opt_union(
               open_map(a: {term(), false}),
               closed_map(a: {float(), false}, b: {binary(), false})
             ) == open_map(a: {term(), false})

      assert opt_union(
               closed_map(a: {float(), false}, b: {binary(), false}),
               open_map(a: {term(), false})
             ) == open_map(a: {term(), false})

      assert opt_union(
               closed_map(a: {term(), false}, b: {tuple([term(), term()]), false}),
               closed_map(a: {float(), false}, b: {tuple([atom(), binary()]), false})
             ) == closed_map(a: {term(), false}, b: {tuple([term(), term()]), false})

      # Optimization three: leaves in an existing union of leaves are removed
      # if they are subtypes of the new leaf (such as in a catch-all clause)
      # and the new leaf is not added if it is a subtype of one of them.
      union =
        for key <- [:a, :b, :c], reduce: none() do
          acc -> opt_union(acc, closed_map(a: {atom([key]), false}, b: {atom([key]), false}))
        end

      assert opt_union(union, closed_map(a: {atom([:a]), false}, b: {term(), false})) ==
               opt_union(
                 closed_map(a: {atom([:a]), false}, b: {term(), false}),
                 opt_union(
                   closed_map(a: {atom([:b]), false}, b: {atom([:b]), false}),
                   closed_map(a: {atom([:c]), false}, b: {atom([:c]), false})
                 )
               )

      assert opt_union(union, closed_map(a: {term(), false}, b: {term(), false})) ==
               closed_map(a: {term(), false}, b: {term(), false})

      assert opt_union(union, closed_map(a: {atom([:a]), false}, b: {atom([:a]), false})) ==
               union
    end

    test "optimizations (tuples)" do
      # Optimization one: same tags, all but one key are structurally equal
      assert opt_union(
               open_tuple([float(), atom()]),
               open_tuple([integer(), atom()])
             ) == open_tuple([opt_union(float(), integer()), atom()])

      assert opt_union(
               tuple([float(), atom()]),
               tuple([integer(), atom()])
             ) == tuple([opt_union(float(), integer()), atom()])

      # Optimization two: we can tell that one tuple is a subtype of the other
      assert opt_union(
               tuple([term(), term()]),
               tuple([float(), binary()])
             ) == tuple([term(), term()])

      assert opt_union(
               open_tuple([term()]),
               tuple([float(), binary()])
             ) == open_tuple([term()])

      assert opt_union(
               tuple([float(), binary()]),
               open_tuple([term()])
             ) == open_tuple([term()])

      # Optimization three: nested tuples that differ in a single element are fused
      assert opt_union(
               tuple([tuple([atom([:mod]), atom([:a])]), binary()]),
               tuple([tuple([atom([:mod]), atom([:b])]), binary()])
             ) == tuple([tuple([atom([:mod]), atom([:a, :b])]), binary()])

      # Optimization four: tuples are fused into an existing union of tuples.
      # Unions built incrementally, such as the union of previous clauses,
      # would otherwise grow by one leaf per clause, making type checking
      # of functions with many clauses quadratic (see "Tuple fusion" in Descr).
      union =
        for a <- [:a, :b, :c], b <- [true, false], reduce: none() do
          acc -> opt_union(acc, tuple([atom([a]), atom([b]), binary()]))
        end

      assert union == tuple([atom([:a, :b, :c]), boolean(), binary()])

      union =
        for a <- [:a, :b, :c], b <- [true, false], reduce: none() do
          acc -> opt_union(acc, tuple([tuple([atom([:mod]), atom([a])]), atom([b])]))
        end

      assert union == tuple([tuple([atom([:mod]), atom([:a, :b, :c])]), boolean()])

      # Leaves which cannot be fused are kept as is
      union =
        tuple([integer(), binary()])
        |> opt_union(tuple([atom(), float()]))
        |> opt_union(tuple([float(), binary()]))

      assert union == opt_union(tuple([atom(), float()]), tuple([number(), binary()]))
      assert equal?(union, bare_union(tuple([atom(), float()]), tuple([number(), binary()])))
    end

    test "optimizations (recursive lists)" do
      # Intersecting the elements of homogeneous lists leads back to the same lists
      nested = fn base -> recursive(:t, %{t: {:or, base, {:list, {:var, :t}}}}) end

      chardata =
        recursive(:t, %{
          t: {:or, binary(), {:list, {:or, integer(), {:or, binary(), {:var, :t}}}}}
        })

      for {left, right} <- [
            {nested.(atom()), nested.(integer())},
            {nested.(atom()), nested.(fun())},
            {chardata, nested.(atom())}
          ] do
        assert equal?(opt_intersection(left, right), bare_intersection(left, right))
      end
    end
  end

  describe "map fields" do
    test "map fields accept an explicit optional flag" do
      assert closed_map(key: {integer(), false}) == closed_map(key: {integer(), false})
      refute subtype?(closed_map(key: {integer(), true}), closed_map(key: {integer(), false}))
      assert subtype?(closed_map(key: {integer(), false}), closed_map(key: {integer(), true}))
      assert empty?(open_map(key: {none(), false}))
    end
  end

  describe "intersection" do
    test "bitmap" do
      assert opt_intersection(integer(), opt_union(integer(), float())) == integer()
      assert opt_intersection(integer(), float()) == none()
    end

    test "term" do
      assert opt_intersection(term(), term()) == term()
      assert opt_intersection(term(), float()) == float()
      assert opt_intersection(term(), binary()) == binary()
    end

    test "none" do
      assert opt_intersection(none(), float()) == none()
      assert opt_intersection(none(), binary()) == none()
    end

    test "atom" do
      assert opt_intersection(atom(), atom()) == atom()
      assert opt_intersection(atom(), atom([:a])) == atom([:a])
      assert opt_intersection(atom([:a]), atom([:b])) == none()
      assert opt_intersection(atom([:a]), opt_negation(atom([:b]))) == atom([:a])
    end

    test "dynamic" do
      assert equal?(opt_intersection(dynamic(), dynamic()), dynamic())
      assert equal?(opt_intersection(dynamic(), term()), dynamic())
      assert equal?(opt_intersection(term(), dynamic()), dynamic())
      assert empty?(opt_intersection(dynamic(), none()))
      assert empty?(opt_intersection(opt_intersection(dynamic(), atom()), integer()))
    end

    test "tuple" do
      assert empty?(opt_intersection(open_tuple([atom()]), open_tuple([integer()])))

      assert opt_intersection(open_tuple([atom()]), tuple([term(), integer()]))
             |> equal?(tuple([atom(), integer()]))

      assert opt_intersection(tuple([term(), integer()]), tuple([atom(), term()]))
             |> equal?(tuple([atom(), integer()]))

      empty_field =
        closed_map(key: {atom([:value]), false})
        |> bare_difference(open_map(key: {atom(), false}, optional: {atom(), true}))

      assert empty?(empty_field)
      refute empty_field == none()

      assert opt_intersection(open_tuple([integer()]), tuple([integer(), empty_field]))
             |> equal?(none())

      assert opt_intersection(tuple([integer(), empty_field]), open_tuple([integer()]))
             |> equal?(none())

      assert opt_intersection(tuple(), tuple([integer(), empty_field])) |> equal?(none())
    end

    test "map" do
      assert opt_intersection(open_map(), open_map()) == open_map()

      assert equal?(
               opt_intersection(closed_map(a: {integer(), false}), open_map()),
               closed_map(a: {integer(), false})
             )

      assert equal?(
               opt_intersection(
                 closed_map(a: {integer(), false}),
                 open_map(a: {integer(), false})
               ),
               closed_map(a: {integer(), false})
             )

      assert opt_intersection(closed_map(a: {integer(), false}), open_map(b: {none(), true}))
             |> equal?(closed_map(a: {integer(), false}))

      assert opt_intersection(closed_map(a: {integer(), false}), open_map(b: {integer(), true}))
             |> equal?(closed_map(a: {integer(), false}))

      assert equal?(
               opt_intersection(
                 closed_map(a: {integer(), false}),
                 closed_map(a: {integer(), true})
               ),
               closed_map(a: {integer(), false})
             )

      assert empty?(
               opt_intersection(closed_map(a: {integer(), false}), closed_map(a: {atom(), false}))
             )

      # Maps leaves are actually optimized, so some of the code branches
      # can only be tested through negations. This is the intersection between
      # open_map(a: integer()) and open_map(b: integer())
      a_and_b =
        opt_negation(
          opt_union(
            opt_negation(open_map(a: {integer(), false})),
            opt_negation(open_map(b: {integer(), false}))
          )
        )

      assert equal?(
               # The additional parts we are intersecting are empty
               opt_intersection(
                 opt_union(a_and_b, closed_map(c: {float(), false})),
                 opt_union(a_and_b, closed_map(d: {float(), false}))
               ),
               a_and_b
             )

      # This is a regression triggered by an optimization
      assert opt_intersection(
               closed_map(
                 tag: {atom([true]), false},
                 halted: {atom([true]), false},
                 assigns: {term(), false}
               ),
               opt_union(
                 closed_map(
                   tag: {atom([true]), false},
                   halted: {atom([true]), false},
                   assigns: {term(), false}
                 ),
                 closed_map(
                   tag: {atom([true]), false},
                   halted: {term(), false},
                   assigns: {open_map(), false}
                 )
               )
             )
             |> equal?(
               closed_map(
                 tag: {atom([true]), false},
                 halted: {atom([true]), false},
                 assigns: {term(), false}
               )
             )
    end

    test "tuple open with union of closed tuples" do
      x_term = tuple([atom([:x]), term()])
      term_y = tuple([term(), atom([:y])])
      x = tuple([atom([:x])])

      # Closed tuples which are subtypes of the open tuple are kept as is
      xz = open_tuple([atom([:x, :z])])

      assert opt_intersection(opt_union(x_term, term_y), xz) ==
               opt_union(x_term, bare_intersection(term_y, xz))

      # Closed tuples smaller than the open tuple are not subtypes
      xz_term = open_tuple([atom([:x, :z]), term()])

      assert opt_intersection(opt_union(x, term_y), xz_term) ==
               opt_union(bare_intersection(x, xz_term), bare_intersection(term_y, xz_term))

      # The bare intersection is lazy
      assert bare_intersection(opt_union(x_term, term_y), xz) !=
               opt_union(x_term, bare_intersection(term_y, xz))
    end

    test "map open with union of closed maps" do
      a_x = closed_map(a: {atom([:x]), false}, b: {term(), false})
      b_y = closed_map(a: {term(), false}, b: {atom([:y]), false})

      # Closed maps which are subtypes of the open map are kept as is
      a_xz = open_map(a: {atom([:x, :z]), false})

      assert opt_intersection(opt_union(a_x, b_y), a_xz) ==
               opt_union(a_x, bare_intersection(b_y, a_xz))

      # Including when the open map has optional fields not in the closed map
      a_xz_c = open_map(a: {atom([:x, :z]), false}, c: {term(), true})

      assert opt_intersection(opt_union(a_x, b_y), a_xz_c) ==
               opt_union(a_x, bare_intersection(b_y, a_xz_c))

      # The bare intersection is lazy
      assert bare_intersection(opt_union(a_x, b_y), a_xz) !=
               opt_union(a_x, bare_intersection(b_y, a_xz))
    end

    # Closed maps with not set keys should have no impact
    test "map closed with not set keys" do
      assert opt_intersection(
               closed_map(a: {integer(), false}),
               closed_map(a: {integer(), false}, b: {none(), true})
             ) ==
               closed_map(a: {integer(), false})

      assert opt_intersection(
               closed_map(a: {integer(), false}, b: {none(), true}),
               closed_map(a: {integer(), false})
             ) ==
               closed_map(a: {integer(), false})

      assert opt_intersection(closed_map(a: {integer(), false}), closed_map(a: {none(), true})) ==
               none()

      assert opt_intersection(
               closed_map(a: {integer(), false}, b: {none(), true}),
               closed_map(a: {integer(), false}, c: {none(), true})
             ) ==
               closed_map(a: {integer(), false})

      assert opt_intersection(empty_map(), closed_map(a: {integer(), true})) == empty_map()
      assert opt_intersection(closed_map(a: {integer(), true}), empty_map()) == empty_map()

      assert opt_difference(
               empty_map(),
               closed_map(a: {integer(), true}, b: {integer(), false})
             ) == empty_map()

      assert opt_difference(
               closed_map(a: {integer(), true}, b: {integer(), false}),
               empty_map()
             ) == closed_map(a: {integer(), true}, b: {integer(), false})

      assert opt_intersection(
               open_map(a: {integer(), true}),
               closed_map(a: {atom(), true})
             )
             |> equal?(empty_map())

      refute disjoint?(empty_map(), closed_map(a: {integer(), true}))
    end

    test "map with domain keys" do
      # %{..., int => t1, atom => t2} and %{int => t3}
      # intersection is %{int => t1 and t3, atom => none}
      map1 = open_map([{domain_key(:integer), integer()}, {domain_key(:atom), atom()}])
      map2 = closed_map([{domain_key(:integer), number()}])

      intersection = opt_intersection(map1, map2)

      expected =
        closed_map([{domain_key(:integer), integer()}, {domain_key(:atom), none()}])

      assert equal?(intersection, expected)

      # %{..., int => t1, atom => t2} and %{int => t3, pid => t4}
      # intersection is %{int =>t1 and t3, atom => none, pid => t4}
      map1 = open_map([{domain_key(:integer), integer()}, {domain_key(:atom), atom()}])
      map2 = closed_map([{domain_key(:integer), float()}, {domain_key(:pid), binary()}])

      intersection = opt_intersection(map1, map2)

      expected =
        closed_map([
          {domain_key(:integer), opt_intersection(integer(), float())},
          {domain_key(:atom), none()},
          {domain_key(:pid), binary()}
        ])

      assert equal?(intersection, expected)

      # %{..., int => t1, string => t3} and %{int => t4}
      # intersection is %{int => t1 and t4, string => none}
      map1 = open_map([{domain_key(:integer), integer()}, {domain_key(:binary), binary()}])
      map2 = closed_map([{domain_key(:integer), float()}])

      intersection = opt_intersection(map1, map2)

      assert equal?(
               intersection,
               closed_map([
                 {domain_key(:integer), opt_intersection(integer(), float())},
                 {domain_key(:binary), none()}
               ])
             )

      assert subtype?(empty_map(), closed_map([{domain_key(:integer), atom()}]))

      t1 = closed_map([{domain_key(:integer), atom()}])
      t2 = closed_map([{domain_key(:integer), binary()}])
      assert equal?(opt_intersection(t1, t2), empty_map())

      t1 = closed_map([{domain_key(:integer), atom()}])
      t2 = closed_map([{domain_key(:atom), term()}])
      refute empty?(opt_intersection(t1, t2))
      assert equal?(opt_intersection(t1, t2), empty_map())
    end

    test "list" do
      assert opt_intersection(list(term()), list(term())) == list(term())
      assert opt_intersection(list(integer()), list(integer())) == list(integer())
      assert opt_intersection(list(integer()), list(number())) == list(integer())
      assert opt_intersection(list(integer()), list(atom())) == empty_list()

      # Empty list intersections
      assert opt_intersection(empty_list(), list(term())) == empty_list()
      assert opt_intersection(empty_list(), list(integer())) == empty_list()
      assert opt_intersection(empty_list(), empty_list()) == empty_list()

      # List with any type
      assert opt_intersection(list(term()), list(integer())) == list(integer())
      assert opt_intersection(list(term()), list(integer())) == list(integer())

      # Intersection with more specific types
      assert opt_intersection(list(integer()), list(atom([:a, :b]))) == empty_list()

      # Intersection with union types
      assert opt_intersection(list(opt_union(integer(), atom())), list(number())) ==
               list(integer())

      # Intersection with dynamic
      assert equal?(
               opt_intersection(dynamic(list(term())), list(integer())),
               dynamic(list(integer()))
             )

      assert equal?(opt_intersection(dynamic(list(term())), list(term())), dynamic(list(term())))

      # Nested list intersections
      assert opt_intersection(list(list(integer())), list(list(number()))) ==
               list(list(integer()))

      assert opt_intersection(list(list(integer())), list(list(atom()))) == list(empty_list())

      # Intersection with non-list types
      assert opt_intersection(list(integer()), integer()) == none()

      # Tests for list with last element
      assert opt_intersection(list(float(), atom()), list(number(), term())) ==
               list(float(), atom())

      assert opt_intersection(list(number(), atom()), list(float(), boolean())) ==
               list(float(), boolean())

      assert opt_intersection(list(integer(), float()), list(number(), integer())) == empty_list()

      # Empty list with last element
      assert opt_intersection(empty_list(), list(integer(), atom())) == empty_list()
      assert opt_intersection(list(integer(), atom()), empty_list()) == empty_list()

      # List with any type and specific last element
      assert opt_intersection(list(term(), atom()), list(float(), boolean())) ==
               list(float(), boolean())

      assert opt_intersection(list(term(), term()), list(float(), atom())) ==
               list(float(), atom())

      # Nested lists with last element
      assert opt_intersection(list(list(integer()), atom()), list(list(number()), boolean())) ==
               list(list(integer()), boolean())

      assert list(list(integer(), atom()), float())
             |> opt_intersection(list(list(number(), boolean()), integer())) == empty_list()

      # Union types in last element
      assert opt_intersection(
               list(integer(), opt_union(atom(), binary())),
               list(number(), atom())
             ) ==
               list(integer(), atom())

      # Dynamic with last element
      assert opt_intersection(dynamic(list(term(), atom())), list(integer(), boolean()))
             |> equal?(dynamic(list(integer(), boolean())))

      # Intersection with proper list (should result in empty list)
      assert opt_intersection(list(integer(), atom()), list(integer())) == empty_list()
    end

    test "function" do
      assert not empty?(opt_intersection(opt_negation(none_fun(2)), opt_negation(none_fun(3))))
    end
  end

  describe "difference" do
    test "bitmap" do
      assert opt_difference(float(), integer()) == float()
      assert opt_difference(opt_union(float(), integer()), integer()) == float()

      assert opt_difference(opt_union(float(), integer()), binary()) ==
               opt_union(float(), integer())
    end

    test "term" do
      assert opt_difference(float(), term()) == none()
      assert opt_difference(integer(), term()) == none()
    end

    test "none" do
      assert opt_difference(none(), integer()) == none()
      assert opt_difference(none(), float()) == none()

      assert opt_difference(integer(), none()) == integer()
      assert opt_difference(float(), none()) == float()
    end

    test "atom" do
      assert opt_difference(atom([:a]), atom()) == none()
      assert opt_difference(atom([:a]), atom([:b])) == atom([:a])
    end

    test "dynamic" do
      assert equal?(dynamic(), opt_difference(dynamic(), dynamic()))
      assert equal?(dynamic(), opt_difference(term(), dynamic()))
      assert empty?(opt_difference(dynamic(), term()))
      assert empty?(opt_difference(none(), dynamic()))
      assert opt_difference(dynamic(integer()), integer()) == none()
    end

    test "tuple" do
      # Assert we unfold the difference of empty tuples as it is common
      assert opt_difference(tuple(), empty_tuple()) == open_tuple([term()])

      assert empty?(opt_difference(open_tuple([atom()]), open_tuple([term()])))
      refute tuple_of_size_at_least(2) |> opt_difference(tuple_of_size(2)) |> empty?()
      assert tuple_of_size_at_least(2) |> opt_difference(tuple_of_size_at_least(1)) |> empty?()
      assert tuple_of_size_at_least(3) |> opt_difference(tuple_of_size_at_least(3)) |> empty?()
      refute tuple_of_size_at_least(2) |> opt_difference(tuple_of_size_at_least(3)) |> empty?()
      refute tuple([term(), term()]) |> opt_difference(tuple([atom(), term()])) |> empty?()
      refute tuple([term(), term()]) |> opt_difference(tuple([atom()])) |> empty?()
      assert tuple([term(), term()]) |> opt_difference(tuple([term(), term()])) |> empty?()

      assert tuple_of_size_at_least(2)
             |> opt_difference(tuple_of_size(2))
             |> opt_difference(tuple_of_size_at_least(3))
             |> empty?()

      assert tuple([term(), term()])
             |> opt_difference(tuple([atom()]))
             |> opt_difference(open_tuple([term()]))
             |> opt_difference(empty_tuple())
             |> empty?()

      refute opt_difference(tuple(), empty_tuple())
             |> opt_difference(open_tuple([term(), term()]))
             |> empty?()

      assert opt_difference(open_tuple([term()]), open_tuple([term(), term()]))
             |> opt_difference(tuple([term()]))
             |> empty?()

      assert tuple([opt_union(atom(), integer()), term()])
             |> opt_difference(open_tuple([atom(), term()]))
             |> opt_difference(open_tuple([integer(), term()]))
             |> empty?()

      assert tuple([opt_union(atom(), integer()), term()])
             |> opt_difference(open_tuple([atom(), term()]))
             |> equal?(tuple([integer(), term()]))

      assert tuple([term(), opt_union(atom(), integer()), term()])
             |> opt_difference(open_tuple([term(), integer()]))
             |> equal?(tuple([term(), atom(), term()]))

      assert opt_difference(tuple(), open_tuple([term(), term()]))
             |> equal?(opt_union(tuple([term()]), tuple([])))
    end

    test "tuple optimizations" do
      # We do direct assertions because we want to check how it works underneath
      assert opt_difference(tuple([]), tuple([atom()])) == tuple([])
      assert opt_difference(tuple([]), open_tuple([atom()])) == tuple([])
      assert opt_difference(open_tuple([atom()]), tuple([])) == open_tuple([atom()])
      assert opt_difference(tuple([atom([:ok])]), tuple([atom([:error])])) == tuple([atom([:ok])])
      assert opt_difference(tuple([atom([:ok])]), tuple([integer()])) == tuple([atom([:ok])])
      assert opt_difference(tuple([integer()]), tuple([atom()])) == tuple([integer()])

      # Differences from the top tuple are negations
      %{tuple: bdd} = tuple([atom()])
      assert opt_difference(open_tuple([]), tuple([atom()])) == %{tuple: bdd_negation(bdd)}
    end

    test "map" do
      assert opt_difference(open_map(), open_map()) == none()
      assert opt_difference(open_map(), term()) == none()
      assert opt_difference(open_map(), none()) == open_map()

      assert empty?(opt_difference(closed_map(a: {integer(), false}), open_map()))

      assert opt_difference(
               closed_map(a: {integer(), false}, b: {atom(), true}),
               closed_map(a: {integer(), false})
             )
             |> opt_difference(closed_map(a: {integer(), false}, b: {atom(), false}))
             |> empty?()

      refute empty?(opt_difference(open_map(), empty_map()))

      # Difference with single field closed map on rhs
      assert opt_difference(closed_map(a: {integer(), false}), closed_map(a: {integer(), false})) ==
               none()

      assert opt_difference(open_map(a: {atom(), false}), closed_map(b: {integer(), false}))
             |> equal?(open_map(a: {atom(), false}))

      assert opt_difference(open_map(a: {integer(), false}), closed_map(b: {boolean(), false}))
             |> equal?(open_map(a: {integer(), false}))

      # Difference with single field open map on rhs (they are optimized)
      assert opt_difference(closed_map(a: {integer(), false}), open_map(a: {integer(), false})) ==
               none()

      assert opt_difference(closed_map(a: {integer(), false}), open_map(a: {integer(), true})) ==
               none()

      assert opt_difference(closed_map(a: {integer(), false}), open_map(b: {integer(), false})) ==
               closed_map(a: {integer(), false})

      assert opt_difference(closed_map(a: {integer(), false}), open_map(b: {integer(), true})) ==
               none()
    end

    test "map optimizations" do
      # We do direct assertions because we want to check how it works underneath
      # Differences from the top map against a single key open map are a single map
      assert opt_difference(open_map(), open_map(a: {atom(), false})) ==
               open_map(a: {opt_negation(atom()), true})

      assert opt_difference(open_map(), open_map(a: {atom(), true})) ==
               open_map(a: {opt_negation(atom()), false})

      assert opt_difference(open_map(), open_map(a: {term(), true})) == none()

      # Other differences from the top map are negations
      for map <- [
            closed_map(a: {atom(), false}),
            open_map(a: {atom(), false}, b: {atom(), false}),
            open_map([{domain_key(:integer), atom()}])
          ] do
        %{map: bdd} = map
        assert opt_difference(open_map(), map) == %{map: bdd_negation(bdd)}
      end
    end

    test "map difference of subtype" do
      for {k1, k2} <- [{:a, :b}, {:b, :a}, {:b, :c}, {:c, :a}, {:c, :b}, {:b, :d}] do
        a = closed_map([{k1, {atom([:x, :y]), false}}, {k2, {pid(), false}}])

        b =
          closed_map([
            {k1, {opt_union(atom([:y]), float()), true}},
            {k2, {opt_union(pid(), opt_union(binary(), integer())), false}}
          ])

        c = open_map([{k2, {opt_union(pid(), binary()), true}}])

        # a <= c, while b is unrelated to both a and c.
        # Therefore (a \ b) <= a <= c and (a \ b) \ c is empty.
        # The optimized difference should match the bare difference for this shape.
        ab = opt_difference(a, b)

        assert empty?(bare_difference(ab, c)),
               "bare difference failed for keys #{inspect({k1, k2})}"

        assert empty?(opt_difference(ab, c)),
               "opt difference failed for keys #{inspect({k1, k2})}"
      end
    end

    test "map difference of closed map without optional keys" do
      a_x = closed_map(a: {atom([:x]), false})

      # The closed map does not have the optional key
      a_xz_c = open_map(a: {atom([:x, :z]), false}, c: {term(), true})
      assert opt_difference(a_x, a_xz_c) == none()

      a_xz_c = closed_map(a: {atom([:x, :z]), false}, c: {term(), true})
      assert opt_difference(a_x, a_xz_c) == none()

      # The optional key is after all keys in the closed map
      a_xz_c = closed_map(a: {atom([:x, :z]), false}, z: {term(), true})
      assert opt_difference(a_x, a_xz_c) == none()

      # Optional keys do not make disjoint maps a subtype
      a_w_c = closed_map(a: {atom([:w]), false}, c: {term(), true})
      assert opt_difference(a_x, a_w_c) == a_x
    end

    test "map double negation with redundant empty map" do
      type =
        closed_map(a: {atom(), false})
        |> opt_union(open_map(a: {integer(), true}))
        |> opt_union(empty_map())

      assert opt_negation(opt_negation(type)) |> equal?(type)
    end

    test "map (struct optimizations)" do
      # We do direct assertions because we want to check how it works underneath
      atom_foo = atom([:foo])
      atom_bar = atom([:bar])

      assert opt_difference(
               open_map(__struct__: {atom_foo, false}),
               open_map(__struct__: {atom_bar, false})
             ) ==
               open_map(__struct__: {atom_foo, false})

      assert opt_difference(
               closed_map(__struct__: {atom_foo, false}),
               open_map(__struct__: {atom_bar, false})
             ) ==
               closed_map(__struct__: {atom_foo, false})

      assert opt_difference(
               open_map(__struct__: {atom_foo, false}),
               closed_map(__struct__: {atom_bar, false})
             ) ==
               open_map(__struct__: {atom_foo, false})

      assert opt_difference(
               closed_map(__struct__: {atom_foo, false}),
               closed_map(__struct__: {atom_bar, false})
             ) ==
               closed_map(__struct__: {atom_foo, false})

      assert opt_difference(
               closed_map(__struct__: {atom_foo, false}),
               closed_map(__struct__: {term(), false})
             ) ==
               none()

      assert opt_difference(
               closed_map(__struct__: {atom(), false}),
               closed_map(__struct__: {atom_bar, false})
             ) ==
               closed_map(__struct__: {opt_difference(atom(), atom_bar), false})

      # Explicitly assert we keep it as cascading differences
      assert %{map: {_, {_, :closed, _}, :bdd_bot, :bdd_bot, _}} =
               opt_difference(
                 opt_difference(
                   open_map(value: {term(), false}),
                   closed_map(__struct__: {atom_foo, false}, value: {term(), false})
                 ),
                 closed_map(__struct__: {atom_bar, false}, name: {term(), false})
               )
    end

    test "map with domain keys" do
      # Non-overlapping domain keys
      t1 = closed_map([{domain_key(:integer), atom()}])
      t2 = closed_map([{domain_key(:atom), binary()}])

      assert equal?(opt_difference(t1, t2) |> opt_union(empty_map()), t1)
      assert empty?(opt_difference(t1, t1))

      # %{atom() => t1} and not %{atom() => t2} is not %{atom() => t1 and not t2}
      t3 = closed_map([{domain_key(:integer), atom()}])
      t4 = closed_map([{domain_key(:integer), atom([:ok])}])
      assert subtype?(opt_difference(t3, t4), t3)

      refute opt_difference(t3, t4)
             |> equal?(closed_map([{domain_key(:integer), opt_difference(atom(), atom([:ok]))}]))

      # Difference with a non-domain key map
      t5 = closed_map([{domain_key(:integer), opt_union(atom(), integer())}])
      t6 = closed_map(a: {atom(), false})
      assert equal?(opt_difference(t5, t6), t5)

      # Removing atom keys from a map with defined atom keys
      a_number = closed_map(a: {number(), false})
      a_number_and_pids = closed_map([{:a, {number(), false}}, {domain_key(:atom), pid()}])
      atom_to_float = closed_map([{domain_key(:atom), float()}])
      atom_to_term = closed_map([{domain_key(:atom), term()}])
      atom_to_pid = closed_map([{domain_key(:atom), pid()}])
      t_diff = opt_difference(a_number, atom_to_float)

      # Removing atom keys that map to float, make the :a key point to integer only.
      assert map_fetch_key(t_diff, :a) == {false, integer()}
      # %{a => number, atom => pid} and not %{atom => float} gives numbers on :a
      assert map_fetch_key(opt_difference(a_number_and_pids, atom_to_float), :a) ==
               {false, number()}

      assert map_fetch_key(t_diff, :foo) == :badkey

      assert subtype?(a_number, atom_to_term)
      refute subtype?(a_number, atom_to_float)

      # Removing all atom keys from map %{:a => type} means there is nothing left.
      assert empty?(opt_difference(a_number, atom_to_term))
      refute empty?(opt_intersection(atom_to_term, a_number))
      assert empty?(opt_intersection(atom_to_pid, a_number))

      # (%{:a => number} and not %{:a => float}) is %{:a => integer}
      assert equal?(opt_difference(a_number, atom_to_float), closed_map(a: {integer(), false}))
    end

    test "list" do
      # Basic list type differences
      assert opt_difference(list(term()), empty_list()) == non_empty_list(term())
      assert opt_difference(list(integer()), list(term())) |> empty?()

      assert opt_difference(list(integer()), list(float()))
             |> equal?(non_empty_list(integer()))

      # All list of integers and floats, minus all lists of integers, is NOT all lists of floats
      refute opt_difference(list(opt_union(integer(), float())), list(integer()))
             |> equal?(non_empty_list(float()))

      # Interactions with empty_list()
      assert opt_difference(empty_list(), list(term())) == none()
      assert opt_difference(list(integer()), empty_list()) == non_empty_list(integer())

      # Nested list structures
      assert opt_difference(list(list(integer())), list(list(float())))
             |> equal?(opt_difference(list(list(integer())), list(empty_list())))

      # Lists with union types
      refute opt_difference(list(opt_union(integer(), float())), list(integer())) == list(float())
      refute opt_difference(list(opt_union(atom(), binary())), list(atom())) == list(binary())

      # Tests for list with last element
      assert opt_difference(list(integer(), atom()), list(number(), term())) |> empty?()

      assert opt_difference(
               list(atom(), term()),
               opt_difference(list(atom(), term()), list(atom()))
             )
             |> equal?(list(atom()))

      assert opt_difference(list(integer(), float()), list(number(), integer()))
             |> equal?(non_empty_list(integer(), opt_difference(float(), integer())))

      # Empty list with last element
      assert opt_difference(empty_list(), list(integer(), atom())) == none()

      assert opt_difference(list(integer(), atom()), empty_list()) ==
               non_empty_list(integer(), atom())

      # List with any type and specific last element
      assert opt_difference(list(term(), term()), list(term(), integer()))
             |> equal?(
               non_empty_list(
                 term(),
                 opt_negation(opt_union(integer(), non_empty_list(term(), term())))
               )
             )

      # Nested lists with last element
      # "lists of (lists of integers), ending with atom"
      # minus
      # "lists of (lists of numbers), ending with boolean"
      # gives:
      # "non empty lists of (lists of integers), ending with (atom and not boolean)"

      assert opt_difference(list(list(integer()), atom()), list(list(number()), boolean()))
             |> equal?(non_empty_list(list(integer()), opt_difference(atom(), boolean())))

      # Union types in last element
      assert opt_difference(list(integer(), opt_union(atom(), binary())), list(number(), atom()))
             |> equal?(
               opt_union(
                 non_empty_list(integer(), binary()),
                 non_empty_list(opt_difference(integer(), number()), opt_union(atom(), binary()))
               )
             )

      # Dynamic with last element
      assert equal?(
               opt_difference(dynamic(list(term(), atom())), list(integer(), term())),
               dynamic(opt_difference(list(term(), atom()), list(integer(), term())))
             )

      # Difference with proper list
      assert opt_difference(list(integer(), atom()), list(integer()))
             |> equal?(non_empty_list(integer(), atom()))
    end

    test "fun" do
      for arity <- [0, 1, 2, 3] do
        assert empty?(opt_difference(none_fun(arity), none_fun(arity)))
        assert empty?(opt_difference(fun(arity), fun(List.duplicate(none(), arity), term())))
      end

      assert empty?(opt_difference(fun(), fun()))
      assert empty?(opt_difference(none_fun(3), fun()))
      refute empty?(opt_difference(fun(), none_fun(1)))
      refute empty?(opt_difference(none_fun(2), none_fun(3)))
      assert empty?(opt_intersection(none_fun(2), none_fun(3)))

      f1f2 = opt_union(none_fun(1), none_fun(2))
      assert f1f2 |> opt_difference(none_fun(1)) |> opt_difference(none_fun(2)) |> empty?()
      assert none_fun(1) |> opt_difference(opt_difference(f1f2, none_fun(2))) |> empty?()
      assert f1f2 |> opt_difference(none_fun(1)) |> equal?(none_fun(2))

      assert fun([integer()], term()) |> opt_difference(fun([none()], term())) |> empty?()
    end
  end

  describe "creation" do
    test "map handles dynamic values" do
      assert dynamic(open_map(a: {integer(), false})) == open_map(a: {dynamic(integer()), false})

      assert opt_union(
               open_map(a: {binary(), false}),
               dynamic(open_map(a: {opt_union(integer(), binary()), false}))
             ) ==
               open_map(a: {dynamic(integer()) |> opt_union(binary()), false})

      # Domains are optional, so their static part must also be preserved
      t2 = open_map([{domain_key(:integer), dynamic(integer())}])

      assert t2 ==
               Map.put(
                 open_map([{domain_key(:integer), none()}]),
                 :dynamic,
                 open_map([{domain_key(:integer), integer()}])
               )

      # Optional dynamic fields also must work
      t1 = dynamic(open_map(a: {integer(), true}))
      t2 = open_map(a: {dynamic(integer()), true})
      assert opt_union(open_map(a: {none(), true}), t1) == t2
    end

    test "map domains with empty static values preserve the static map" do
      static = closed_map([{domain_key(:integer), none()}, {:b, {integer(), false}}])
      gradual = closed_map([{domain_key(:integer), dynamic()}, {:b, {integer(), false}}])

      assert lower_bound(gradual) == static
      assert upper_bound(fun([gradual], atom())) == fun([static], atom())

      static = open_map([{domain_key(:fun), none()}, {:a, {none(), true}}])
      gradual = open_map([{domain_key(:fun), none()}, {:a, {dynamic(), true}}])

      assert lower_bound(gradual) == static

      static = open_map([{domain_key(:tuple), none()}, {:b, {integer(), true}}])

      gradual =
        open_map([
          {domain_key(:tuple), none()},
          {:b, {opt_union(integer(), dynamic(float())), true}}
        ])

      assert lower_bound(gradual) == static

      assert lower_bound(open_map(a: {dynamic(), false})) == none()
    end

    test "structural types preserve static part of gradual elements" do
      static = atom([:ok])
      gradual = opt_union(static, dynamic(integer()))
      upper_bound = upper_bound(gradual)
      x = atom([:x])
      head = atom([:head])

      for {descr, static_descr, dynamic_descr} <- [
            {tuple([gradual, x]), tuple([static, x]), tuple([upper_bound, x])},
            {open_tuple([gradual]), open_tuple([static]), open_tuple([upper_bound])},
            {closed_map(a: {gradual, false}), closed_map(a: {static, false}),
             closed_map(a: {upper_bound, false})},
            {open_map(a: {gradual, false}), open_map(a: {static, false}),
             open_map(a: {upper_bound, false})},
            {closed_map([{domain_key(:integer), gradual}]),
             closed_map([{domain_key(:integer), static}]),
             closed_map([{domain_key(:integer), upper_bound}])},
            {list_cons(gradual, x), list_cons(static, x), list_cons(upper_bound, x)},
            {list(dynamic()), empty_list(), list(term())},
            {non_empty_list(gradual), non_empty_list(static), non_empty_list(upper_bound)},
            {non_empty_list(head, gradual), non_empty_list(head, static),
             non_empty_list(head, upper_bound)}
          ] do
        assert descr == Map.put(static_descr, :dynamic, dynamic_descr)
        assert subtype?(static_descr, descr)
      end
    end
  end

  describe "subtype" do
    test "bitmap" do
      assert subtype?(integer(), opt_union(integer(), float()))
      assert subtype?(integer(), integer())
      assert subtype?(integer(), term())
      assert subtype?(none(), integer())
      assert subtype?(integer(), opt_negation(float()))
    end

    test "atom" do
      assert subtype?(atom([:a]), atom())
      assert subtype?(atom([:a]), atom([:a]))
      assert subtype?(atom([:a]), term())
      assert subtype?(none(), atom([:a]))
      assert subtype?(atom([:a]), atom([:a, :b]))
      assert subtype?(atom([:a]), opt_negation(atom([:b])))
    end

    test "dynamic" do
      assert subtype?(dynamic(), term())
      assert subtype?(dynamic(), dynamic())
      refute subtype?(term(), dynamic())
      assert subtype?(opt_intersection(dynamic(), integer()), integer())
      assert subtype?(integer(), opt_union(dynamic(), integer()))
    end

    test "tuple" do
      assert subtype?(empty_tuple(), tuple())
      assert subtype?(tuple([integer(), atom()]), tuple())
      refute subtype?(empty_tuple(), open_tuple([term()]))
      assert subtype?(tuple([integer(), atom()]), tuple([term(), term()]))
      refute subtype?(tuple([integer(), atom()]), tuple([integer(), integer()]))
      refute subtype?(tuple([integer(), atom()]), tuple([atom(), atom()]))

      assert subtype?(tuple([integer(), atom()]), open_tuple([integer(), atom()]))
      refute subtype?(tuple([term()]), open_tuple([term(), term()]))
      refute subtype?(tuple([integer(), atom()]), open_tuple([integer(), integer()]))
      refute subtype?(open_tuple([integer(), atom()]), tuple([integer(), integer()]))
    end

    test "map" do
      assert subtype?(open_map(), term())
      assert subtype?(closed_map(a: {integer(), false}), open_map())
      assert subtype?(closed_map(a: {integer(), false}), closed_map(a: {integer(), false}))
      assert subtype?(closed_map(a: {integer(), false}), open_map(a: {integer(), false}))

      assert subtype?(
               closed_map(a: {integer(), false}, b: {atom(), false}),
               open_map(a: {integer(), false})
             )

      assert subtype?(
               closed_map(a: {integer(), false}),
               closed_map(a: {opt_union(integer(), atom()), false})
             )

      # optional
      refute subtype?(closed_map(a: {integer(), true}), closed_map(a: {integer(), false}))
      assert subtype?(closed_map(a: {integer(), false}), closed_map(a: {integer(), true}))
      refute subtype?(closed_map(a: {term(), true}), closed_map(a: {term(), false}))
      assert subtype?(closed_map(a: {term(), false}), closed_map(a: {term(), true}))

      # With domains
      t1 = closed_map([{domain_key(:integer), number()}])
      t2 = closed_map([{domain_key(:integer), integer()}])

      assert subtype?(t2, t1)

      # An open map is open in every domain key, including :bitstring_no_binary.
      open_pid = open_map([{domain_key(:pid), pid()}])

      for d <- [:bitstring_no_binary, :binary, :integer, :float, :atom, :tuple, :map, :list] do
        assert subtype?(closed_map([{[d], atom([:x])}]), open_pid)
      end

      t1_minus_t2 = opt_difference(t1, t2)
      refute empty?(t1_minus_t2)

      assert subtype?(map_with_default(number()), open_map())
      t = opt_difference(open_map(), map_with_default(number()))
      refute empty?(t)
      refute subtype?(open_map(), map_with_default(number()))
      assert subtype?(map_with_default(integer()), map_with_default(number()))
      refute subtype?(map_with_default(float()), map_with_default(atom()))

      assert equal?(
               opt_intersection(map_with_default(number()), map_with_default(float())),
               map_with_default(float())
             )
    end

    test "list" do
      refute subtype?(non_empty_list(integer()), opt_difference(list(number()), list(integer())))
      assert subtype?(list(term(), boolean()), list(term(), atom()))
      assert subtype?(list(integer()), list(term()))
      assert subtype?(list(term()), list(term(), term()))
    end

    test "fun arity tops" do
      for arity <- [0, 1, 2, 3] do
        top = fun(arity)
        arrow = fun(List.duplicate(none(), arity), term())

        assert equal?(top, arrow)
        assert subtype?(top, arrow)
        assert subtype?(arrow, top)
      end

      refute subtype?(fun(1), fun([integer()], term()))
      refute subtype?(fun(2), fun([none(), integer()], term()))
      refute subtype?(fun(2), fun([integer(), none()], term()))
      refute subtype?(fun(1), fun([none()], integer()))
    end

    test "fun" do
      assert equal?(fun([], term()), fun([], term()))
      refute equal?(fun([], integer()), fun([], atom()))
      refute subtype?(fun([none()], term()), fun([integer()], integer()))

      # Difference with argument/return type variations
      int_to_atom = fun([integer()], atom())
      num_to_atom = fun([number()], atom())
      int_to_bool = fun([integer()], boolean())

      # number->atom is a subtype of int->atom
      assert subtype?(num_to_atom, int_to_atom)
      refute subtype?(int_to_atom, num_to_atom)
      assert subtype?(int_to_bool, int_to_atom)
      refute subtype?(int_to_bool, num_to_atom)

      # Multi-arity
      f1 = fun([integer(), atom()], boolean())
      f2 = fun([number(), atom()], boolean())

      # (int,atom)->boolean is a subtype of (number,atom)->boolean
      # since number is a supertype of int
      assert subtype?(f2, f1)
      # f1 is not a subtype of f2
      refute subtype?(f1, f2)

      # Unary functions / Output covariance
      assert subtype?(fun([], float()), fun([], term()))
      refute subtype?(fun([], term()), fun([], float()))

      # Contravariance of domain
      refute subtype?(fun([integer()], boolean()), fun([number()], boolean()))
      assert subtype?(fun([number()], boolean()), fun([integer()], boolean()))

      # Nested function types
      higher_order = fun([fun([integer()], atom())], boolean())
      specific = fun([fun([number()], atom())], boolean())

      assert subtype?(higher_order, specific)
      refute subtype?(specific, higher_order)

      ## Multi-arity
      f = fun([none(), integer()], atom())
      assert subtype?(f, f)
      assert subtype?(f, fun([none(), integer()], term()))
      assert subtype?(fun([none(), number()], atom()), f)
      assert subtype?(fun([tuple(), number()], atom()), f)

      # (none, float -> atom) is not a subtype of (none, integer -> atom)
      # because float has an empty intersection with integer.
      # it's only possible to find this out by doing the
      # intersection one by one.
      refute subtype?(fun([none(), float()], atom()), f)
      refute subtype?(fun([pid(), float()], atom()), f)
      # A function with the wrong arity is refused
      refute subtype?(fun([none()], atom()), f)
    end
  end

  describe "compatible" do
    test "intersection" do
      assert compatible?(integer(), opt_intersection(dynamic(), integer()))
      refute compatible?(opt_intersection(dynamic(), integer()), atom())
      refute compatible?(atom(), opt_intersection(dynamic(), integer()))
      refute compatible?(atom(), opt_intersection(dynamic(), atom([:foo, :bar])))
      assert compatible?(opt_intersection(dynamic(), atom()), atom([:foo, :bar]))
      assert compatible?(atom([:foo, :bar]), opt_intersection(dynamic(), atom()))
    end

    test "static" do
      refute compatible?(atom(), atom([:foo, :bar]))
      refute compatible?(opt_union(integer(), atom()), integer())
      refute compatible?(none(), integer())
      refute compatible?(opt_union(atom(), dynamic()), integer())
    end

    test "dynamic" do
      assert compatible?(dynamic(), term())
      assert compatible?(term(), dynamic())
      assert compatible?(dynamic(), integer())
      assert compatible?(integer(), dynamic())
    end

    test "tuple" do
      assert compatible?(dynamic(tuple()), tuple([integer(), atom()]))
    end

    test "map" do
      assert compatible?(closed_map(a: {integer(), false}), open_map())

      assert compatible?(
               opt_intersection(dynamic(), open_map()),
               closed_map(a: {integer(), false})
             )
    end

    test "list" do
      assert compatible?(dynamic(), list(term()))
      assert compatible?(dynamic(list(term())), list(integer()))
      assert compatible?(dynamic(list(term(), term())), list(integer(), integer()))
    end
  end

  describe "compatible_intersection" do
    test "none" do
      refute compatible?(none(), term())
      assert compatible_intersection(none(), term()) == {:error, none()}

      refute compatible?(dynamic(none()), term())
      assert compatible_intersection(dynamic(none()), term()) == {:error, dynamic(none())}
    end

    test "dynamic" do
      assert compatible_intersection(integer(), term()) == {:ok, integer()}
      assert compatible_intersection(dynamic(integer()), term()) == {:ok, dynamic(integer())}
    end
  end

  describe "empty?" do
    test "recursive lists" do
      ungrounded = recursive(:x, %{x: {:list_cons, integer(), {:var, :x}}})

      grounded =
        recursive(:x, %{x: {:or, empty_list(), {:list_cons, integer(), {:var, :x}}}})

      assert empty?(ungrounded)
      assert equal?(grounded, list(integer()))
    end

    test "tuple" do
      assert tuple([none()]) |> empty?()
      assert open_tuple([integer(), none()]) |> empty?()

      assert opt_intersection(tuple([integer(), atom()]), open_tuple([atom()])) |> empty?()
      refute open_tuple([integer(), integer()]) |> opt_difference(empty_tuple()) |> empty?()

      refute open_tuple([integer(), integer()])
             |> opt_difference(open_tuple([atom()]))
             |> empty?()

      refute open_tuple([term()]) |> opt_difference(tuple([term()])) |> empty?()

      assert opt_difference(tuple(), empty_tuple())
             |> opt_difference(open_tuple([term()]))
             |> empty?()

      assert opt_difference(tuple(), open_tuple([term()]))
             |> opt_difference(empty_tuple())
             |> empty?()

      refute open_tuple([term()])
             |> opt_difference(tuple([term()]))
             |> opt_difference(tuple([term()]))
             |> empty?()

      assert tuple([integer(), opt_union(integer(), atom())])
             |> opt_difference(tuple([integer(), integer()]))
             |> opt_difference(tuple([integer(), atom()]))
             |> empty?()
    end

    test "map" do
      assert open_map(a: {none(), false}) |> empty?()
      assert closed_map(a: {integer(), false}, b: {none(), false}) |> empty?()

      assert opt_intersection(closed_map(b: {atom(), false}), open_map(a: {integer(), false}))
             |> empty?()
    end

    test "fun" do
      refute empty?(fun())
      refute empty?(none_fun(1))
      refute empty?(fun([integer()], atom()))

      assert empty?(opt_intersection(none_fun(1), none_fun(2)))
      refute empty?(opt_intersection(fun(), none_fun(1)))
      assert empty?(opt_difference(none_fun(1), opt_union(none_fun(1), none_fun(2))))
    end
  end

  describe "function creation" do
    test "fun_from_non_overlapping_clauses" do
      assert fun_from_non_overlapping_clauses([{[integer()], atom()}, {[float()], binary()}]) ==
               opt_intersection(fun([integer()], atom()), fun([float()], binary()))
    end

    test "fun_from_inferred_clauses" do
      # Empty domains
      assert fun_from_inferred_clauses([{[none()], atom()}]) == fun(1)

      assert fun_from_inferred_clauses([
               {[none(), integer()], atom()},
               {[binary(), none()], binary()}
             ]) == fun(2)

      # No overlap
      assert fun_from_inferred_clauses([{[integer()], atom()}, {[float()], binary()}])
             |> equal?(
               opt_intersection(
                 fun_from_non_overlapping_clauses([{[integer()], atom()}, {[float()], binary()}]),
                 fun([number()], dynamic())
               )
             )

      # Subsets
      assert fun_from_inferred_clauses([{[integer()], atom()}, {[number()], binary()}])
             |> equal?(
               fun_from_non_overlapping_clauses([
                 {[integer()], dynamic(opt_union(atom(), binary()))},
                 {[number()], dynamic(opt_union(atom(), binary()))}
               ])
             )

      assert fun_from_inferred_clauses([{[number()], binary()}, {[integer()], atom()}])
             |> equal?(
               fun_from_non_overlapping_clauses([
                 {[integer()], dynamic(opt_union(atom(), binary()))},
                 {[number()], dynamic(opt_union(atom(), binary()))}
               ])
             )

      # Partial
      assert fun_from_inferred_clauses([
               {[opt_union(integer(), pid())], atom()},
               {[opt_union(float(), pid())], binary()}
             ])
             |> equal?(
               fun_from_non_overlapping_clauses([
                 {[opt_union(integer(), pid())], dynamic(opt_union(atom(), binary()))},
                 {[opt_union(float(), pid())], dynamic(opt_union(atom(), binary()))}
               ])
             )

      # Difference
      assert fun_from_inferred_clauses([
               {[integer(), opt_union(pid(), atom())], atom()},
               {[number(), pid()], binary()}
             ])
             |> equal?(
               fun_from_non_overlapping_clauses([
                 {[integer(), opt_union(pid(), atom())], dynamic(opt_union(atom(), binary()))},
                 {[number(), pid()], dynamic(opt_union(atom(), binary()))}
               ])
             )
    end
  end

  describe "map callback application" do
    test "returns dynamic when one callback's return type is unknown for floats" do
      overloaded =
        opt_intersection(
          fun([integer()], atom([:integer_branch])),
          fun([float()], atom([:float_branch]))
        )

      callback = dynamic(opt_union(overloaded, fun([integer()], atom([:other_branch]))))

      assert fun_apply_or_none(callback, [dynamic(number())]) == {:ok, dynamic(), :ok}

      assert {:ok, result, :ok} = fun_apply_or_none(callback, [integer()])
      assert equal?(result, dynamic(atom([:integer_branch, :other_branch])))
    end

    test "allows gradual function unions with disjoint domains" do
      callback =
        dynamic(
          opt_union(
            fun([integer()], atom([:integer_branch])),
            fun([float()], atom([:float_branch]))
          )
        )

      assert fun_apply_or_none(callback, [dynamic(number())]) == {:ok, dynamic(), :ok}
    end

    test "keeps possible results separate from input diagnostics" do
      callback = fun([integer()], atom([:ok]))
      status = {:badarg, [integer()], false}

      # A weak arrow does not constrain results outside its input domain.
      assert fun_apply_or_none(callback, [float()]) == {:ok, term(), status}

      assert fun_apply_or_none(fun([integer()], dynamic(atom([:ok]))), [float()]) ==
               {:ok, term(), status}

      # A purely dynamic function has the same extended domain as in fun_apply/2.
      assert fun_apply_or_none(dynamic(callback), [float()]) == {:ok, dynamic(), :ok}
      assert fun_apply_or_none(dynamic(), [float()]) == {:ok, dynamic(), :ok}
    end

    test "preserves successful results after a function union absorbs a subtype" do
      callback = fun([atom([:good])], atom([:ok]))

      extended =
        opt_intersection(callback, fun([atom([:bad])], atom([:surprise])))

      union = opt_union(callback, extended)
      assert equal?(union, callback)

      for fun <- [callback, union] do
        assert fun_apply_or_none(dynamic(fun), [atom([:bad])]) == {:ok, dynamic(), :ok}
      end
    end

    test "preserves empty input, function, and arity diagnostics" do
      callback = fun([integer()], atom([:ok]))

      assert fun_apply_or_none(callback, [none()]) ==
               {:ok, none(), {:badarg, [integer()], true}}

      assert fun_apply_or_none(integer(), [integer()]) == :badfun
      assert fun_apply_or_none(term(), [integer()]) == :badfun
      assert fun_apply_or_none(none(), [integer()]) == :badfun

      assert fun_apply_or_none(fun([integer(), integer()], atom()), [integer()]) ==
               {:badarity, :positive, [2]}
    end
  end

  describe "function application" do
    defp none_fun(arity), do: %{fun: {:union, %{arity => :bdd_top}}}

    test "non funs" do
      assert fun_apply(term(), [integer()], false) == :badfun
      assert fun_apply(integer(), [integer()], false) == :badfun
      assert fun_apply(none(), [integer()], false) == :badfun
      assert fun_apply(opt_union(integer(), none_fun(1)), [integer()], false) == :badfun

      assert fun_apply(opt_union(integer(), fun([integer()], atom())), [integer()], false) ==
               :badfun

      assert fun_apply(opt_union(integer(), dynamic()), [integer()], false) == :badfun
    end

    test "static" do
      # Full static
      assert fun_apply(fun(), [integer()], false) == {:badarity, :negative, []}

      assert fun_apply(opt_difference(fun(), none_fun(2)), [integer()], false) ==
               {:badarity, :negative, [2]}

      # Negation forms hold every function of the arities they do not mention
      int_to_int = fun([integer()], integer())
      neg_fun = opt_difference(fun(), opt_difference(none_fun(1), int_to_int))
      assert subtype?(none_fun(2), neg_fun)
      assert fun_apply(neg_fun, [integer()], false) == {:badarity, :negative, []}

      # Negation forms without the applied arity are still functions
      no_arity_1 = opt_difference(fun(), none_fun(1))
      refute empty?(no_arity_1)
      assert fun_apply(no_arity_1, [integer()], false) == {:badarity, :negative, [1]}
      assert fun_apply(dynamic(no_arity_1), [integer()], false) == {:badarity, :negative, [1]}

      assert fun_apply(opt_union(no_arity_1, dynamic(int_to_int)), [integer()], false) ==
               {:badarity, :negative, [1]}

      no_arity_1_and_2 = opt_difference(no_arity_1, none_fun(2))
      assert fun_apply(no_arity_1_and_2, [integer()], false) == {:badarity, :negative, [1, 2]}

      # Basic function application scenarios
      assert fun_apply(fun([integer()], atom()), [integer()], false) == {:ok, atom()}

      assert fun_apply(fun([integer()], atom()), [float()], false) ==
               {:badarg, [integer()], false}

      assert fun_apply(fun([integer()], atom()), [term()], false) == {:badarg, [integer()], false}

      # Union argument type: domain is int | float
      assert fun_apply(fun([opt_union(integer(), float())], atom()), [integer()], false) ==
               {:ok, atom()}

      assert fun_apply(fun([opt_union(integer(), float())], atom()), [float()], false) ==
               {:ok, atom()}

      assert fun_apply(fun([opt_union(integer(), float())], atom()), [atom()], false) ==
               {:badarg, [opt_union(integer(), float())], false}

      # 2-arity function
      assert fun_apply(fun([integer(), atom()], binary()), [integer(), atom()], false) ==
               {:ok, binary()}

      assert fun_apply(fun([integer(), atom()], binary()), [boolean(), atom()], false) ==
               {:badarg, [integer(), atom()], false}

      # Return types
      assert fun_apply(fun([integer()], none()), [integer()], false) == {:ok, none()}
      assert fun_apply(fun([integer()], term()), [integer()], false) == {:ok, term()}

      # Dynamic args
      assert fun_apply(fun([term()], term()), [dynamic()], false) == {:ok, dynamic()}
      assert fun_apply(fun([term()], term()), [dynamic()], true) == {:ok, term()}

      assert fun_apply(fun([integer()], atom()), [dynamic(integer())], false) ==
               {:ok, dynamic(atom())}

      assert fun_apply(fun([integer()], atom()), [dynamic(integer())], true)
             |> elem(1)
             |> equal?(atom())

      assert fun_apply(fun([integer()], atom()), [dynamic(float())], false) ==
               {:badarg, [integer()], false}

      assert fun_apply(fun([integer()], atom()), [dynamic(term())], false) == {:ok, dynamic()}

      # Arity mismatches
      assert fun_apply(fun([integer()], integer()), [term(), term()], false) ==
               {:badarity, :positive, [1]}

      assert fun_apply(fun([integer(), atom()], boolean()), [integer()], false) ==
               {:badarity, :positive, [2]}

      # Union of two different arities: always badarity regardless of which arity is called
      fun_mixed = opt_union(fun([integer()], integer()), fun([integer(), atom()], boolean()))
      assert fun_apply(fun_mixed, [integer()], false) == {:badarity, :positive, [1, 2]}
      assert fun_apply(fun_mixed, [integer(), atom()], false) == {:badarity, :positive, [2, 1]}

      # A function that is empty at the called arity is :badfun, not a
      # self-contradictory {:badarity, :positive, [called_arity]}.
      empty_fun =
        opt_difference(fun([opt_union(integer(), float())], atom()), fun([integer()], atom()))

      assert empty?(empty_fun)
      assert fun_apply(empty_fun, [integer()], false) == :badfun

      # When the function is empty at the called arity but usable at another, the
      # badarity must list only the *other* arity, never the (empty) called one.
      # `empty_fun` keeps a structured empty arity-1 entry, which union preserves,
      # so `usable_at_2` is equal? to a plain 2-arity function yet carries it.
      usable_at_2 = opt_union(empty_fun, fun([integer(), atom()], boolean()))

      refute empty?(usable_at_2)
      assert equal?(usable_at_2, fun([integer(), atom()], boolean()))

      # Congruent with the normalized form, and excludes the empty arity 1.
      assert fun_apply(usable_at_2, [integer()], false) == {:badarity, :positive, [2]}
      assert fun_apply(usable_at_2, [integer(), atom()], false) == {:ok, boolean()}

      # A function that is empty at *every* arity is :badfun at any arity, even
      # when other (also empty) arity entries are structurally present. An empty
      # entry must never be reported as a supported arity.
      empty_at_1 = opt_difference(fun([integer()], atom()), fun([integer()], term()))

      empty_at_2 =
        opt_difference(fun([integer(), atom()], atom()), fun([integer(), atom()], term()))

      empty_both = opt_union(empty_at_1, empty_at_2)

      assert empty?(empty_both)
      assert fun_apply(empty_both, [integer()], false) == :badfun
      assert fun_apply(empty_both, [integer(), atom()], false) == :badfun

      # Same when the called arity has no entry at all and the only entries
      # present are empty ones.
      assert fun_apply(empty_at_2, [integer()], false) == :badfun
      assert fun_apply(dynamic(empty_at_2), [integer()], false) == :badfun

      # An empty static arity must not shadow a live dynamic one: `live_at_2` is
      # semantically equal to its dynamic arity-2 part, so applying it to two
      # arguments must succeed instead of reporting the dead arity 1.
      live_at_2 = opt_union(empty_at_1, dynamic(fun([integer(), atom()], boolean())))

      assert equal?(live_at_2, dynamic(fun([integer(), atom()], boolean())))
      assert fun_apply(live_at_2, [integer(), atom()], false) == {:ok, dynamic(boolean())}
      assert fun_apply(live_at_2, [integer()], false) == {:badarity, :positive, [2]}

      # Lines without positive arrows are applied as the top arrow of their arity,
      # which accepts the empty list of arguments but nothing at higher arities.
      not_int_0 = opt_difference(none_fun(0), fun([], integer()))
      assert fun_apply(not_int_0, [], false) == {:ok, term()}
      assert fun_apply(opt_union(fun([], atom()), not_int_0), [], false) == {:ok, term()}

      not_int_1 = opt_difference(none_fun(1), fun([integer()], integer()))
      assert {:badarg, _, false} = fun_apply(not_int_1, [integer()], false)

      # Function intersection tests (no overlap)
      fun0 = opt_intersection(fun([integer()], atom()), fun([float()], binary()))
      assert fun_apply(fun0, [integer()], false) == {:ok, atom()}
      assert fun_apply(fun0, [float()], false) == {:ok, binary()}
      assert fun_apply(fun0, [number()], false) == {:ok, opt_union(atom(), binary())}

      assert fun_apply(fun0, [dynamic(integer())], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun0, [dynamic(float())], false) == {:ok, dynamic(binary())}

      assert fun_apply(fun0, [dynamic(number())], false) ==
               {:ok, dynamic(opt_union(atom(), binary()))}

      assert fun_apply(fun0, [dynamic(integer())], true) |> elem(1) |> equal?(atom())
      assert fun_apply(fun0, [dynamic(float())], true) |> elem(1) |> equal?(binary())

      assert fun_apply(fun0, [dynamic(number())], true)
             |> elem(1)
             |> equal?(opt_union(atom(), binary()))

      assert fun_apply(fun0, [dynamic()], false) == {:ok, dynamic()}

      # Function intersection tests (overlap)
      fun1 = opt_intersection(fun([integer()], atom()), fun([number()], term()))
      assert fun_apply(fun1, [integer()], false) == {:ok, atom()}
      assert fun_apply(fun1, [float()], false) == {:ok, term()}

      # Function intersection with unions
      fun2 =
        opt_intersection(
          fun([opt_union(integer(), atom())], term()),
          fun([opt_union(integer(), pid())], atom())
        )

      assert fun_apply(fun2, [integer()], false) == {:ok, atom()}
      assert fun_apply(fun2, [atom()], false) == {:ok, term()}
      assert fun_apply(fun2, [pid()], false) == {:ok, atom()}

      # Function intersection with same domain, different codomains
      assert fun([integer()], term())
             |> opt_intersection(fun([integer()], atom()))
             |> fun_apply([integer()], false) == {:ok, atom()}

      # Function intersection with singleton atoms
      fun3 =
        opt_intersection(fun([atom([:ok])], atom([:success])), fun([atom([:ok])], atom([:done])))

      assert fun_apply(fun3, [atom([:ok])], false) == {:ok, none()}
    end

    test "static with many disjoint arrows" do
      # Arrows disjoint from the input must not double the paths explored
      fun =
        Enum.reduce(1..40, fun([integer()], atom([:int])), fn i, acc ->
          opt_intersection(acc, fun([atom([:"a#{i}"])], atom([:"r#{i}"])))
        end)

      assert fun_apply(fun, [integer()], false) == {:ok, atom([:int])}
      assert fun_apply(fun, [atom([:a1])], false) == {:ok, atom([:r1])}

      assert fun_apply(fun, [opt_union(integer(), atom([:a1, :a2]))], false) ==
               {:ok, atom([:int, :r1, :r2])}
    end

    test "static with many overlapping arrows" do
      # Refining returns already in the result must not explore more paths
      atoms = for i <- 1..40, do: :"a#{i}"

      fun =
        atoms
        |> Enum.map(&fun([atom([&1])], atom([:ok])))
        |> Enum.reduce(&opt_intersection/2)

      assert fun_apply(fun, [atom(atoms)], false) == {:ok, atom([:ok])}
      assert fun_apply(fun, [atom([:a1, :a2])], false) == {:ok, atom([:ok])}
    end

    test "static with overloaded arrows" do
      # Andrew Kent's overloaded plus over Typed Racket's numeric tower,
      # where each disjoint base type is encoded as an atom
      pos_byte = [:one, :byte_gt1]
      byte = [:zero | pos_byte]
      pos_index = pos_byte ++ [:pos_index_not_byte]
      index = [:zero | pos_index]
      nonneg_fixnum = index ++ [:pos_fixnum_not_index]
      neg_fixnum = [:neg_fixnum]
      nonpos_fixnum = [:zero | neg_fixnum]
      fixnum = nonneg_fixnum ++ neg_fixnum
      integer = fixnum ++ [:pos_bignum, :neg_bignum]
      rational = integer ++ [:pos_rat, :neg_rat]
      float = [:float_pos, :float_neg, :float_pzero, :float_nzero, :float_nan]
      single_float = [:sfloat_pos, :sfloat_neg, :sfloat_pzero, :sfloat_nzero, :sfloat_nan]
      real = rational ++ float ++ single_float

      pos_real =
        pos_index ++ [:pos_fixnum_not_index, :pos_bignum, :pos_rat, :float_pos, :sfloat_pos]

      neg_real = [:neg_fixnum, :neg_bignum, :neg_rat, :float_neg, :sfloat_neg]
      zeros = [:zero, :float_pzero, :float_nzero, :sfloat_pzero, :sfloat_nzero]
      nonneg_real = zeros ++ pos_real
      nonpos_real = zeros ++ neg_real
      exact_number = rational ++ [:exact_complex]
      float_complex = [:float_complex]
      single_float_complex = [:sfloat_complex]
      inexact_complex = float_complex ++ single_float_complex
      number = real ++ [:exact_complex] ++ inexact_complex
      rational_or_single_float = rational ++ single_float

      arrows = [
        {[byte, byte], index},
        {[index, index], nonneg_fixnum},
        {[neg_fixnum, [:one]], nonpos_fixnum},
        {[[:one], neg_fixnum], nonpos_fixnum},
        {[nonpos_fixnum, nonneg_fixnum], fixnum},
        {[nonneg_fixnum, nonpos_fixnum], fixnum},
        {[integer, integer], integer},
        {[float, real], float},
        {[real, float], float},
        {[single_float, rational_or_single_float], single_float},
        {[rational_or_single_float, single_float], single_float},
        {[pos_real, nonneg_real], pos_real},
        {[nonneg_real, pos_real], pos_real},
        {[neg_real, nonpos_real], neg_real},
        {[nonpos_real, neg_real], neg_real},
        {[nonneg_real, nonneg_real], nonneg_real},
        {[nonpos_real, nonpos_real], nonpos_real},
        {[real, real], real},
        {[exact_number, exact_number], exact_number},
        {[float_complex, number], float_complex},
        {[number, float_complex], float_complex},
        {[float, inexact_complex], float_complex},
        {[inexact_complex, float], float_complex},
        {[single_float_complex, rational_or_single_float ++ single_float_complex],
         single_float_complex},
        {[rational_or_single_float ++ single_float_complex, single_float_complex],
         single_float_complex},
        {[number, number], number}
      ]

      plus =
        arrows
        |> Enum.map(fn {args, return} -> fun(Enum.map(args, &atom/1), atom(return)) end)
        |> Enum.reduce(&opt_intersection/2)

      apply_plus = fn left, right ->
        {:ok, result} = fun_apply(plus, [atom(left), atom(right)], false)
        result
      end

      assert equal?(apply_plus.(pos_byte, pos_byte), atom(pos_index))
      assert equal?(apply_plus.(float, integer), atom(float))
      assert equal?(apply_plus.(integer, integer), atom(integer))
      assert equal?(apply_plus.(real, real), atom(real))

      assert subtype?(plus, fun([atom(pos_byte), atom(pos_byte)], atom(pos_index)))
      refute subtype?(plus, fun([atom(pos_byte), atom(pos_byte)], atom(pos_byte)))
    end

    test "static with dynamic signature" do
      assert fun_apply(fun([dynamic()], term()), [dynamic()], false) == {:ok, dynamic()}
      assert fun_apply(fun([dynamic()], term()), [dynamic()], true) == {:ok, term()}
      assert fun_apply(fun([integer()], dynamic()), [integer()], false) == {:ok, dynamic()}

      assert fun_apply(fun([dynamic()], integer()), [dynamic()], false) == {:ok, dynamic()}

      assert fun_apply(fun([dynamic()], integer()), [dynamic()], true) ==
               {:ok, opt_union(integer(), dynamic())}

      assert fun_apply(fun([dynamic(), atom()], float()), [dynamic(), atom()], false) ==
               {:ok, dynamic()}

      assert fun_apply(fun([dynamic(), atom()], float()), [dynamic(), atom()], true) ==
               {:ok, opt_union(float(), dynamic())}

      fun = fun([dynamic(integer())], atom())
      assert fun_apply(fun, [dynamic(integer())], false) == {:ok, dynamic()}
      assert fun_apply(fun, [dynamic(integer())], true) == {:ok, opt_union(atom(), dynamic())}
      assert fun_apply(fun, [dynamic(number())], false) == {:ok, dynamic()}
      assert fun_apply(fun, [integer()], false) == {:ok, opt_union(atom(), dynamic())}
      assert fun_apply(fun, [float()], false) == {:badarg, [dynamic(integer())], false}
    end

    # left is at least as precise as right if every materialization of
    # left is also a materialization of right
    defp precise?(left, right) do
      subtype?(lower_bound(right), lower_bound(left)) and
        subtype?(upper_bound(left), upper_bound(right))
    end

    test "empty arguments to the dynamic top function" do
      f = dynamic(fun())

      empty =
        bare_intersection(fun([integer()], integer()), opt_negation(fun([integer()], term())))

      assert fun_apply(f, [none()], false) == {:badarg, [none()], true}
      assert fun_apply(bare_union(empty, f), [none()], false) == {:badarg, [none()], true}

      assert fun_apply(dynamic(bare_difference(fun(), empty)), [none()], false) ==
               {:badarg, [none()], true}

      # Non-empty arguments still give dynamic()
      assert fun_apply(f, [integer()], false) == {:ok, dynamic()}
      assert fun_apply(bare_union(empty, f), [integer()], false) == {:ok, dynamic()}
    end

    test "is monotone in the precision of the function" do
      arg = opt_union(integer(), dynamic())
      precise = fun([integer()], integer())

      imprecise =
        opt_union(
          opt_intersection(fun([integer()], integer()), fun([term()], term())),
          dynamic(fun([integer()], integer()))
        )

      assert precise?(precise, imprecise)
      assert {:ok, precise_result} = fun_apply(precise, [arg], false)
      assert {:ok, imprecise_result} = fun_apply(imprecise, [arg], false)
      assert precise?(precise_result, imprecise_result)
      assert precise_result == opt_union(integer(), dynamic())
    end

    test "is monotone in the precision of the argument" do
      fun = fun([dynamic(integer())], atom())
      assert {:ok, precise} = fun_apply(fun, [integer()], false)
      assert {:ok, imprecise} = fun_apply(fun, [dynamic(integer())], false)
      assert precise?(precise, imprecise)

      fun = opt_union(fun([term()], atom([:a])), dynamic(fun([opt_negation(integer())], term())))
      assert {:ok, precise} = fun_apply(fun, [integer()], false)
      assert {:ok, imprecise} = fun_apply(fun, [dynamic(integer())], false)
      assert precise?(precise, imprecise)
      assert {:ok, imprecise} = fun_apply(fun, [dynamic()], false)
      assert precise?(precise, imprecise)

      fun = opt_intersection(fun([integer()], atom([:a])), fun([term()], atom([:a, :b])))
      assert {:ok, precise} = fun_apply(fun, [integer()], false)
      assert {:ok, imprecise} = fun_apply(fun, [dynamic(integer())], false)
      assert precise?(precise, imprecise)
      assert {:ok, imprecise} = fun_apply(fun, [dynamic()], false)
      assert precise?(precise, imprecise)
    end

    defp dynamic_fun(args, return), do: dynamic(fun(args, return))

    test "dynamic" do
      # Full dynamic
      assert fun_apply(dynamic(), [integer()], false) == {:ok, dynamic()}
      assert fun_apply(dynamic(none_fun(1)), [integer()], false) == {:ok, dynamic()}

      assert fun_apply(opt_difference(dynamic(), none_fun(2)), [integer()], false) ==
               {:ok, dynamic()}

      # Basic function application scenarios
      assert fun_apply(dynamic_fun([integer()], atom()), [integer()], false) ==
               {:ok, dynamic(atom())}

      assert fun_apply(dynamic_fun([integer()], atom()), [float()], false) == {:ok, dynamic()}
      assert fun_apply(dynamic_fun([integer()], atom()), [term()], false) == {:ok, dynamic()}

      assert fun_apply(dynamic_fun([integer()], none()), [integer()], false) ==
               {:ok, dynamic(none())}

      assert fun_apply(dynamic(fun([integer()], integer())), [none()], false) ==
               {:badarg, [none()], true}

      assert fun_apply(dynamic_fun([integer()], term()), [integer()], false) == {:ok, dynamic()}

      # Dynamic return and dynamic args
      assert fun_apply(dynamic_fun([term()], term()), [dynamic()], false) == {:ok, dynamic()}

      fun = dynamic_fun([integer()], binary())
      assert fun_apply(fun, [integer()], false) == {:ok, dynamic(binary())}
      assert fun_apply(fun, [dynamic(integer())], false) == {:ok, dynamic(binary())}
      assert fun_apply(fun, [dynamic(atom())], false) == {:ok, dynamic()}

      # Arity mismatches
      assert fun_apply(dynamic_fun([integer()], integer()), [term(), term()], false) ==
               {:badarity, :positive, [1]}

      assert fun_apply(dynamic_fun([integer(), atom()], boolean()), [integer()], false) ==
               {:badarity, :positive, [2]}

      # Union of two dynamic functions with different arities: the call may succeed,
      # so we pick the matching-arity arrows and wrap in dynamic().
      fun_dyn_mixed =
        opt_union(
          dynamic_fun([integer()], integer()),
          dynamic_fun([integer(), atom()], boolean())
        )

      # picks arity-1 arrows → dynamic(integer())
      assert fun_apply(fun_dyn_mixed, [integer()], false) == {:ok, dynamic(integer())}
      # picks arity-2 arrows → dynamic(boolean())
      assert fun_apply(fun_dyn_mixed, [integer(), atom()], false) == {:ok, dynamic(boolean())}
      # no matching arity → badarity (no dynamic escape here)
      assert fun_apply(fun_dyn_mixed, [integer(), atom(), float()], false) ==
               {:badarity, :positive, [1, 2]}

      # arg outside arity-1 domain but dynamic-compatible → dynamic()
      assert fun_apply(fun_dyn_mixed, [atom()], false) == {:ok, dynamic()}

      # Function intersection tests
      fun0 = opt_intersection(dynamic_fun([integer()], atom()), dynamic_fun([float()], binary()))
      assert fun_apply(fun0, [integer()], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun0, [float()], false) == {:ok, dynamic(binary())}
      assert fun_apply(fun0, [dynamic(integer())], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun0, [dynamic(float())], false) == {:ok, dynamic(binary())}

      assert fun_apply(fun0, [dynamic(number())], false) ==
               {:ok, dynamic(opt_union(binary(), atom()))}

      # Function intersection with subset domain
      fun1 = opt_intersection(dynamic_fun([integer()], atom()), dynamic_fun([number()], term()))
      assert fun_apply(fun1, [integer()], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun1, [float()], false) == {:ok, dynamic()}
      assert fun_apply(fun1, [dynamic(integer())], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun1, [dynamic(float())], false) == {:ok, dynamic()}

      # Function intersection with same domain, different codomains
      assert dynamic_fun([integer()], term())
             |> opt_intersection(dynamic_fun([integer()], atom()))
             |> fun_apply([integer()], false) == {:ok, dynamic(atom())}

      # Function intersection with overlapping domains
      fun2 =
        opt_intersection(
          dynamic_fun([opt_union(integer(), atom())], term()),
          dynamic_fun([opt_union(integer(), pid())], atom())
        )

      assert fun_apply(fun2, [integer()], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun2, [atom()], false) == {:ok, dynamic()}
      assert fun_apply(fun2, [pid()], false) |> elem(1) |> equal?(dynamic(atom()))

      assert fun_apply(fun2, [dynamic(integer())], false) == {:ok, dynamic(atom())}
      assert fun_apply(fun2, [dynamic(atom())], false) == {:ok, dynamic()}
      assert fun_apply(fun2, [dynamic(pid())], false) |> elem(1) |> equal?(dynamic(atom()))

      # Function intersection with singleton atoms
      fun3 =
        opt_intersection(
          dynamic_fun([atom([:ok])], atom([:success])),
          dynamic_fun([atom([:ok])], atom([:done]))
        )

      assert fun_apply(fun3, [atom([:ok])], false) == {:ok, dynamic(none())}

      # Testing the special case of uplifiting both the function and argument
      # when the function is purely dynamic
      fun4 =
        opt_intersection(
          dynamic_fun([integer()], integer()),
          dynamic_fun([boolean()], boolean())
        )

      # dynamic(int->int and bool->bool) applied to dynamic(int)
      assert fun_apply(fun4, [dynamic(integer())], false) == {:ok, dynamic(integer())}

      # float escapes the domain so the result is dynamic()
      arg = dynamic(opt_union(integer(), float()))
      assert fun_apply(fun4, [arg], false) == {:ok, dynamic()}

      assert fun_apply(dynamic(), [integer()], false) == {:ok, dynamic()}
    end

    test "static and dynamic" do
      # Bad arity
      fun_arities =
        opt_union(
          fun([atom()], integer()),
          dynamic_fun([integer(), float()], binary())
        )

      assert fun_arities
             |> fun_apply([atom()], false)
             |> elem(1)
             |> equal?(integer())

      assert fun_arities |> fun_apply([integer(), float()], false) == {:badarity, :positive, [1]}

      # Bad argument
      fun_args =
        opt_union(
          fun([atom()], integer()),
          dynamic_fun([integer()], binary())
        )

      assert fun_args |> fun_apply([atom()], false) == {:ok, opt_union(integer(), dynamic())}
      assert fun_args |> fun_apply([integer()], false) == {:badarg, [dynamic(atom())], false}

      # ((bool->bool) or dyn(int->int))
      # booleans work, but not integers
      fun_mixed_gdom = opt_union(fun([boolean()], boolean()), dynamic_fun([integer()], integer()))

      assert fun_apply(fun_mixed_gdom, [boolean()], false) ==
               {:ok, opt_union(dynamic(), boolean())}

      assert fun_apply(fun_mixed_gdom, [dynamic(boolean())], false) == {:ok, dynamic()}

      assert fun_apply(fun_mixed_gdom, [dynamic(boolean())], true) ==
               {:ok, opt_union(dynamic(), boolean())}

      assert fun_apply(fun_mixed_gdom, [integer()], false) ==
               {:badarg, [dynamic(boolean())], false}

      assert fun_apply(fun_mixed_gdom, [dynamic(integer())], false) ==
               {:badarg, [dynamic(boolean())], false}

      # Badfun
      assert opt_union(
               fun([atom()], integer()),
               dynamic_fun([integer()], binary()) |> opt_intersection(none_fun(2))
             )
             |> fun_apply([atom()], false)
             |> elem(1)
             |> equal?(integer())

      assert opt_union(
               fun([atom()], integer()) |> opt_intersection(none_fun(2)),
               dynamic_fun([integer()], binary())
             )
             |> fun_apply([integer()], false) == {:ok, dynamic(binary())}

      # Applying (dynamic or int) -> bool to (dynamic and float).
      # The domain is
      #   gdom((dynamic or int) -> bool) = dom(int -> bool) or dynamic and dom(term -> bool)
      #                                  = int or dynamic and term = int or dynamic

      # The domain check dynamic and float <= int or dynamic succeeds.
      # The static application (term -> bool) o none = none, as the argument
      # is purely dynamic. Using its upper bound in static mode, the static
      # application (term -> bool) o float = bool is well-defined.
      # The dynamic application (int -> bool) o float is not well-defined (float not <: int),
      # but since it is dynamic it returns term wrapped in dynamic, which is dynamic.
      # Result: dynamic, or bool or dynamic in static mode.
      fun_type = fun([opt_union(dynamic(), integer())], boolean())
      arg = dynamic(float())

      assert fun_apply(fun_type, [arg], false) == {:ok, dynamic()}
      assert {:ok, result} = fun_apply(fun_type, [arg], true)
      assert equal?(opt_union(boolean(), dynamic()), result)
    end
  end

  describe "singleton?" do
    test "non-singleton?" do
      refute singleton?(term())
      refute singleton?(none())
      refute singleton?(dynamic())
      refute singleton?(integer())
      refute singleton?(float())
      refute singleton?(pid())
      refute singleton?(reference())
      refute singleton?(fun(1))
      refute singleton?(non_empty_list(atom([:foo])))
    end

    test "recursive" do
      x = recursive(:x, %{x: {:or, atom([nil]), {:tuple, [integer(), {:var, :x}]}}})
      refute singleton?(tuple([atom([:file]), x]))
      refute singleton?(closed_map(key: {x, false}))
    end

    @disguised_empty_map closed_map(key: {atom([:value]), false})
                         |> bare_difference(
                           open_map(key: {atom(), false}, optional: {atom(), true})
                         )

    test "atoms" do
      assert singleton?(atom([:foo]))
      refute singleton?(atom([:foo, :bar]))
      assert singleton?(atom([:foo]) |> opt_union(@disguised_empty_map))
      refute singleton?(atom() |> opt_difference(atom([:foo])))
    end

    test "empty list" do
      assert singleton?(empty_list())
      refute singleton?(non_empty_list(term()))
      refute singleton?(opt_union(empty_list(), atom([:foo])))
      assert singleton?(opt_union(empty_list(), @disguised_empty_map))
    end

    test "exact list cells" do
      proper = list_cons(atom([:foo]), empty_list())
      improper = list_cons(atom([:foo]), atom([:stop]))

      assert singleton?(proper)
      assert singleton?(improper)
      assert singleton?(list_cons(proper, list_cons(improper, empty_list())))
      assert singleton?(tuple([proper]))
      assert singleton?(closed_map(key: {proper, false}))
      assert singleton?(dynamic(proper))

      refute singleton?(list_cons(atom([:foo, :bar]), empty_list()))
      refute singleton?(list_cons(atom([:foo]), term()))
      refute singleton?(list_cons(none(), empty_list()))
      refute singleton?(list_cons(atom([:foo]), none()))
      refute singleton?(opt_union(proper, empty_list()))
      refute singleton?(opt_union(proper, improper))
      refute singleton?(opt_union(proper, atom([:other])))

      empty = list_cons(atom([:foo]), none())
      assert singleton?(opt_union(atom([:value]), empty))
      assert singleton?(opt_union(empty_list(), empty))
    end

    test "list exclusions" do
      a = atom([:a])
      one_or_more = non_empty_list(a)
      two_or_more = non_empty_list(a, one_or_more)
      assert singleton?(opt_difference(one_or_more, two_or_more))

      # Both BDD lines produce the same singleton improper list.
      a = list_cons(opt_union(integer(), atom([:ok])), atom([:x]))
      b = list_cons(integer(), atom([:x, :y]))
      c = list_cons(integer(), opt_union(atom([:x]), binary()))
      assert singleton?(opt_union(opt_difference(a, b), opt_difference(a, c)))
    end

    test "recursive list tails are conservatively rejected" do
      refute singleton?(non_empty_list(atom([:foo])))
      refute singleton?(list_cons(atom([:foo]), list(atom([:bar]))))

      recursive = recursive(:x, %{x: {:list_cons, atom([:foo]), {:var, :x}}})
      refute singleton?(recursive)
      refute singleton?(list_cons(atom([:foo]), recursive))
    end

    test "maps" do
      assert singleton?(empty_map())
      assert singleton?(closed_map(key: {atom([:value]), false}))

      assert singleton?(
               closed_map(key: {atom([:value]), false})
               |> opt_union(@disguised_empty_map)
             )

      refute singleton?(closed_map(key: {binary(), false}))
      refute singleton?(closed_map(key: {atom([:value]), true}))
      refute singleton?(closed_map(__struct__: {:term, false}))
      refute singleton?(open_map())
      refute singleton?(open_map(key: {atom([:value]), false}))

      refute singleton?(
               opt_union(
                 closed_map(key: {atom([:value]), false}),
                 closed_map(other: {atom([:value]), false})
               )
             )
    end

    test "tuples" do
      assert singleton?(tuple([]))
      assert singleton?(tuple([atom([:foo])]))
      refute singleton?(tuple([binary()]))
      refute singleton?(open_tuple([]))
      refute singleton?(opt_union(tuple([atom([:value])]), tuple([atom([:other_value])])))

      refute singleton?(
               opt_union(tuple([atom([:value])]), closed_map(other: {atom([:value]), false}))
             )

      # Both BDD lines produce the same singleton tuple, so the tuple DNF must not duplicate it.
      a = tuple([opt_union(integer(), atom([:ok])), atom([:x])])
      b = tuple([integer(), atom([:x, :y])])
      c = tuple([integer(), opt_union(atom([:x]), binary())])

      t = opt_union(opt_difference(a, b), opt_difference(a, c))
      # Semantically t ~= {:ok, :x}, confirmed by equal?
      assert equal?(t, tuple([atom([:ok]), atom([:x])]))
      assert singleton?(t)
    end
  end

  describe "float_type?" do
    test "checks if the type may be a float" do
      assert float_type?(term())
      assert float_type?(dynamic())
      assert float_type?(float())
      assert float_type?(opt_union(integer(), float()))
      assert float_type?(dynamic(opt_union(atom(), float())))
      refute float_type?(integer())
      refute float_type?(dynamic(integer()))
      refute float_type?(opt_union(integer(), atom()))
      refute float_type?(none())
    end
  end

  describe "projections" do
    test "booleaness" do
      for type <- [none(), open_map(), opt_negation(boolean()), opt_difference(atom(), boolean())] do
        assert booleaness(type) == :none
        assert booleaness(dynamic(type)) == :none
      end

      for type <- [term(), dynamic(), atom(), boolean()] do
        assert booleaness(type) == :maybe_both
        assert booleaness(dynamic(type)) == :maybe_both
      end

      assert booleaness(atom([false])) == {false, :always}
      assert booleaness(dynamic(atom([false]))) == {false, :always}
      assert booleaness(dynamic(atom([false, :other]))) == {false, :maybe}
      assert booleaness(opt_negation(atom([false]))) == {true, :maybe}

      assert booleaness(atom([true])) == {true, :always}
      assert booleaness(dynamic(atom([true]))) == {true, :always}
      assert booleaness(dynamic(atom([true, :other]))) == {true, :maybe}
      assert booleaness(opt_negation(atom([true]))) == {false, :maybe}
    end

    test "truthiness" do
      for type <- [term(), none(), atom(), boolean(), opt_union(atom([false]), integer())] do
        assert truthiness(type) == :undefined
        assert truthiness(dynamic(type)) == :undefined
      end

      for type <- [atom([false]), atom([nil]), atom([nil, false]), atom([false, nil])] do
        assert truthiness(type) == :always_false
        assert truthiness(dynamic(type)) == :always_false
      end

      assert equal?(
               opt_intersection(opt_union(atom(), dynamic()), opt_union(atom(), dynamic())),
               opt_union(atom(), dynamic())
             )

      for type <-
            [
              opt_negation(atom()),
              atom([true]),
              opt_negation(atom([false, nil])),
              atom([:ok]),
              integer()
            ] do
        assert truthiness(type) == :always_true
        assert truthiness(dynamic(type)) == :always_true
      end

      assert truthiness(opt_union(atom([true]), integer())) == :always_true

      empty_descr =
        opt_difference(tuple([number(), integer()]), open_tuple([float(), term()]))
        |> opt_difference(tuple([integer(), integer()]))

      assert empty?(empty_descr)

      assert truthiness(empty_descr) == :undefined
      assert truthiness(dynamic(empty_descr)) == :undefined
      assert truthiness(opt_union(atom([nil]), empty_descr)) == :always_false

      assert truthiness(opt_union(atom([false]), empty_descr)) == :always_false
    end

    test "atom_fetch" do
      assert atom_fetch(term()) == :error
      assert atom_fetch(opt_union(term(), dynamic(atom([:foo, :bar])))) == :error

      assert atom_fetch(atom()) == {:infinite, []}
      assert atom_fetch(dynamic()) == {:infinite, []}

      assert atom_fetch(atom([:foo, :bar])) ==
               {:finite, [:foo, :bar] |> :sets.from_list(version: 2) |> :sets.to_list()}

      assert atom_fetch(opt_union(atom([:foo, :bar]), dynamic(atom()))) == {:infinite, []}
      assert atom_fetch(opt_union(atom([:foo, :bar]), dynamic(term()))) == {:infinite, []}
    end

    test "list_hd" do
      assert list_hd(none()) == :badnonemptylist
      assert list_hd(term()) == :badnonemptylist
      assert list_hd(list(term())) == :badnonemptylist
      assert list_hd(empty_list()) == :badnonemptylist
      assert list_hd(non_empty_list(term())) == {:ok, term()}
      assert list_hd(non_empty_list(integer())) == {:ok, integer()}
      assert list_hd(opt_difference(list(number()), list(integer()))) == {:ok, number()}
      assert list_hd(non_empty_list(atom(), float())) == {:ok, atom()}

      assert list_hd(dynamic()) == {:ok, dynamic()}
      assert list_hd(dynamic(list(integer()))) == {:ok, dynamic(integer())}
      assert list_hd(opt_union(dynamic(), atom())) == :badnonemptylist
      assert list_hd(opt_union(dynamic(), list(term()))) == :badnonemptylist

      assert list_hd(opt_difference(list(number()), list(number()))) == :badnonemptylist
      assert list_hd(dynamic(opt_difference(list(number()), list(number())))) == :badnonemptylist

      assert list_hd(opt_union(dynamic(list(float())), non_empty_list(atom()))) ==
               {:ok, opt_union(dynamic(float()), atom())}

      assert list_hd(non_empty_list(atom(), term())) == {:ok, atom()}
      assert list_hd(non_empty_list(atom(), opt_negation(list(term(), term())))) == {:ok, atom()}
    end

    test "list_of" do
      assert list_of(term()) == :badproperlist
      assert list_of(none()) == :badproperlist
      assert list_of(empty_list()) == {true, nil}
      assert list_of(opt_union(empty_list(), integer())) == :badproperlist
      assert list_of(non_empty_list(integer())) == {false, integer()}
      assert list_of(non_empty_list(integer(), atom())) == :badproperlist
      assert list_of(non_empty_list(integer(), term())) == :badproperlist
      assert list_of(non_empty_list(integer(), list(term()))) == {false, term()}
      assert list_of(list(integer()) |> opt_union(list(integer(), integer()))) == :badproperlist
      assert list_of(list(integer()) |> opt_union(integer())) == :badproperlist
      assert list_of(dynamic()) == {true, dynamic()}
      assert list_of(dynamic(list(integer()))) == {true, dynamic(integer())}
      assert list_of(dynamic(list(integer(), atom()))) == {true, nil}
      assert list_of(dynamic(list(integer(), term()))) == {true, dynamic()}
      assert list_of(dynamic(non_empty_list(integer(), atom()))) == :badproperlist
      assert list_of(dynamic(non_empty_list(integer(), term()))) == {false, dynamic()}
      assert list_of(dynamic(opt_union(empty_list(), integer()))) == {true, nil}

      # A list that the difference resolves to nothing
      list_with_tail =
        non_empty_list(atom(), opt_union(integer(), empty_list()))
        |> opt_difference(non_empty_list(atom([:ok]), integer()))
        |> opt_difference(non_empty_list(atom(), term()))

      assert list_of(list_with_tail) == :badproperlist
    end

    test "list_tl" do
      assert list_tl(none()) == :badnonemptylist
      assert list_tl(term()) == :badnonemptylist
      assert list_tl(empty_list()) == :badnonemptylist
      assert list_tl(list(integer())) == :badnonemptylist
      assert list_tl(opt_difference(list(number()), list(number()))) == :badnonemptylist

      assert list_tl(non_empty_list(integer())) == {:ok, list(integer())}

      assert list_tl(non_empty_list(integer(), atom())) ==
               {:ok, opt_union(atom(), non_empty_list(integer(), atom()))}

      # The tail of either a (non empty) list of integers with an atom tail or a (non empty) list
      # of tuples with a float tail is either an atom, or a float, or a (possibly empty) list of
      # integers with an atom tail, or a (possibly empty) list of tuples with a float tail.
      assert list_tl(
               opt_union(non_empty_list(integer(), atom()), non_empty_list(tuple(), float()))
             ) ==
               {:ok,
                opt_union(atom(), float())
                |> opt_union(non_empty_list(integer(), atom()))
                |> opt_union(non_empty_list(tuple(), float()))}

      assert list_tl(dynamic()) == {:ok, dynamic()}
      assert list_tl(dynamic(list(integer()))) == {:ok, dynamic(list(integer()))}

      assert list_tl(dynamic(list(integer(), atom()))) ==
               {:ok, dynamic(opt_union(atom(), non_empty_list(integer(), atom())))}
    end

    test "exact list cells" do
      tail = list_cons(integer(), empty_list())
      proper = list_cons(atom([:ok]), tail)
      improper = list_cons(atom([:ok]), list_cons(integer(), atom([:stop])))

      assert list_hd(proper) == {:ok, atom([:ok])}
      assert list_tl(proper) == {:ok, tail}
      assert list_of(proper) == {false, opt_union(atom([:ok]), integer())}
      assert list_of(improper) == :badproperlist
      assert empty?(opt_intersection(proper, tuple([atom([:ok]), tail])))

      numeric = list_cons(integer(), atom())
      assert opt_intersection(list_cons(number(), term()), numeric) |> equal?(numeric)
      assert opt_difference(numeric, list_cons(number(), term())) |> empty?()

      alternative = list_cons(float(), binary())
      correlated = opt_union(numeric, alternative)
      refute subtype?(list_cons(integer(), binary()), correlated)

      negative = opt_difference(list_cons(term(), term()), list_cons(integer(), atom()))
      refute empty?(negative)
      assert empty?(opt_intersection(negative, list_cons(integer(), atom())))
    end

    test "list projections reject empty cells" do
      for empty <- [none(), tuple([none()]), list_cons(none(), empty_list())],
          type <- [
            list_cons(atom([:a]), empty),
            list_cons(empty, atom([:stop])),
            non_empty_list(atom([:a]), empty),
            non_empty_list(empty, atom([:stop]))
          ] do
        assert empty?(type)
        assert list_hd(type) == :badnonemptylist
        assert list_tl(type) == :badnonemptylist
        assert list_hd(dynamic(type)) == :badnonemptylist
        assert list_tl(dynamic(type)) == :badnonemptylist
      end
    end

    test "empty static cells do not affect gradual list projections" do
      proper = list_cons(atom([:b]), empty_list())
      improper = list_cons(atom([:c]), atom([:stop]))

      for empty <- [
            list_cons(atom([:a]), none()),
            list_cons(none(), atom([:a])),
            list_cons(atom([:a]), tuple([none()])),
            non_empty_list(atom([:a]), none())
          ],
          type <- [proper, dynamic(proper), opt_union(proper, dynamic(improper))] do
        with_empty = opt_union(type, empty)
        assert equal?(type, with_empty)

        assert {:ok, expected_head} = list_hd(type)
        assert {:ok, actual_head} = list_hd(with_empty)
        assert equal?(expected_head, actual_head)

        assert {:ok, expected_tail} = list_tl(type)
        assert {:ok, actual_tail} = list_tl(with_empty)
        assert equal?(expected_tail, actual_tail)
      end
    end

    test "tuple_fetch" do
      assert tuple_fetch(term(), 0) == :badtuple
      assert tuple_fetch(integer(), 0) == :badtuple
      assert tuple_fetch(tuple([none(), atom()]), 1) == :badtuple
      assert tuple_fetch(tuple([none()]), 0) == :badtuple

      assert tuple_fetch(tuple([integer(), atom()]), 0) == {false, integer()}
      assert tuple_fetch(tuple([integer(), atom()]), 1) == {false, atom()}
      assert tuple_fetch(tuple([integer(), atom()]), 2) == :badindex

      assert tuple_fetch(open_tuple([integer(), atom()]), 0) == {false, integer()}
      assert tuple_fetch(open_tuple([integer(), atom()]), 1) == {false, atom()}
      assert tuple_fetch(open_tuple([integer(), atom()]), 2) == :badindex

      assert tuple_fetch(tuple([integer(), atom()]), -1) == :badindex
      assert tuple_fetch(empty_tuple(), 0) == :badindex
      assert opt_difference(tuple(), tuple()) |> tuple_fetch(0) == :badtuple

      assert tuple([atom()]) |> opt_difference(empty_tuple()) |> tuple_fetch(0) ==
               {false, atom()}

      assert opt_difference(tuple([opt_union(integer(), atom())]), open_tuple([atom()]))
             |> tuple_fetch(0) == {false, integer()}

      assert tuple_fetch(opt_union(tuple([integer(), atom()]), dynamic(open_tuple([atom()]))), 1)
             |> Kernel.then(fn {opt, ty} -> opt and equal?(ty, opt_union(atom(), dynamic())) end)

      assert tuple_fetch(opt_union(tuple([integer()]), tuple([atom()])), 0) ==
               {false, opt_union(integer(), atom())}

      assert tuple([integer(), atom(), opt_union(atom(), integer())])
             |> opt_difference(tuple([integer(), term(), atom()]))
             |> tuple_fetch(2) == {false, integer()}

      assert tuple([integer(), atom(), opt_union(opt_union(atom(), integer()), list(term()))])
             |> opt_difference(tuple([integer(), term(), atom()]))
             |> opt_difference(open_tuple([term(), atom(), list(term())]))
             |> tuple_fetch(2) == {false, integer()}

      assert tuple([integer(), atom(), integer()])
             |> opt_difference(tuple([integer(), term(), integer()]))
             |> tuple_fetch(1) == :badtuple

      assert tuple([integer(), atom(), integer()])
             |> opt_difference(tuple([integer(), term(), atom()]))
             |> tuple_fetch(2) == {false, integer()}

      assert tuple_fetch(tuple(), 0) == :badindex

      assert tuple_fetch(projected_negative_tuple(200), 1) == {false, term()}

      for minimum_size <- 1..4 do
        by_negation =
          Enum.reduce(0..(minimum_size - 1), open_tuple([]), fn arity, acc ->
            opt_difference(acc, tuple(List.duplicate(term(), arity)))
          end)

        for index <- 0..(minimum_size - 1) do
          assert tuple_fetch(by_negation, index) == {false, term()}
        end
      end

      # Optionality is not representation-dependent.
      with_optional = opt_union(tuple([list(term()), empty_map()]), tuple([term()]))
      rewritten = opt_difference(term(), opt_difference(term(), with_optional))
      assert equal?(with_optional, rewritten)
      assert tuple_fetch(with_optional, 1) == :badindex
      assert tuple_fetch(rewritten, 1) == :badindex
    end

    test "tuple_fetch with dynamic" do
      assert tuple_fetch(dynamic(), 0) == {true, dynamic()}
      assert tuple_fetch(dynamic(empty_tuple()), 0) == :badindex
      assert tuple_fetch(dynamic(tuple([integer(), atom()])), 2) == :badindex
      assert tuple_fetch(opt_union(dynamic(), integer()), 0) == :badtuple
      assert tuple_fetch(tuple([none()]), 0) == :badtuple

      assert tuple_fetch(dynamic(tuple()), 0)
             |> Kernel.then(fn {opt, type} -> opt and equal?(type, dynamic()) end)

      assert tuple_fetch(opt_union(dynamic(), open_tuple([atom()])), 0) ==
               {true, opt_union(atom(), dynamic())}

      # Empty static literals are ignored
      d = dynamic(open_tuple([term(), term(), term(), term()]))
      assert tuple_fetch(opt_union(d, tuple([none(), integer()])), 3) == tuple_fetch(d, 3)
      assert tuple_fetch(opt_union(d, tuple([none(), integer()])), 1) == tuple_fetch(d, 1)
    end

    test "tuple_delete_at" do
      assert tuple_delete_at(tuple([integer(), atom()]), 3) == :badindex
      assert tuple_delete_at(tuple([integer(), atom()]), -1) == :badindex
      assert tuple_delete_at(empty_tuple(), 0) == :badindex
      assert tuple_delete_at(integer(), 0) == :badtuple
      assert tuple_delete_at(term(), 0) == :badtuple
      assert tuple_delete_at(tuple([none()]), 0) == :badtuple

      # Test deleting an element from a closed tuple
      assert tuple_delete_at(tuple([integer(), atom(), boolean()]), 1) ==
               tuple([integer(), boolean()])

      # Test deleting the last element from a closed tuple
      assert tuple_delete_at(tuple([integer(), atom()]), 1) ==
               tuple([integer()])

      # Test deleting from an open tuple
      assert tuple_delete_at(open_tuple([integer(), atom(), boolean()]), 1) ==
               open_tuple([integer(), boolean()])

      # Test deleting from a dynamic tuple
      assert tuple_delete_at(dynamic(tuple([integer(), atom()])), 1) ==
               dynamic(tuple([integer()]))

      assert tuple_delete_at(dynamic(tuple([integer(), atom()])), 2) == :badindex

      # Test deleting from a union of tuples
      assert tuple_delete_at(opt_union(tuple([integer(), atom()]), tuple([float(), binary()])), 1)
             |> equal?(tuple([opt_union(integer(), float())]))

      # Test deleting from an intersection of tuples
      assert opt_intersection(tuple([integer(), atom()]), tuple([term(), boolean()]))
             |> tuple_delete_at(1) == tuple([integer()])

      # Test deleting from a difference of tuples
      assert opt_difference(tuple([integer(), atom(), boolean()]), tuple([term(), term()]))
             |> tuple_delete_at(1)
             |> equal?(tuple([integer(), boolean()]))

      assert opt_difference(
               open_tuple([open_tuple([]), term()]),
               open_tuple([open_tuple([atom([:value])]), integer()])
             )
             |> tuple_delete_at(1)
             |> equal?(open_tuple([open_tuple([])]))

      # Test deleting from a complex union involving dynamic
      assert opt_union(tuple([integer(), atom()]), dynamic(tuple([float(), binary()])))
             |> tuple_delete_at(1)
             |> equal?(opt_union(tuple([integer()]), dynamic(tuple([float()]))))

      # Successfully deleting at position `index` in a tuple means that the dynamic
      # values that succeed are intersected with tuples of size at least `index`
      assert dynamic(tuple()) |> tuple_delete_at(0) == dynamic(tuple())
      assert dynamic(term()) |> tuple_delete_at(0) == dynamic(tuple())

      assert dynamic(opt_union(tuple(), integer()))
             |> tuple_delete_at(1)
             |> equal?(dynamic(tuple_of_size_at_least(1)))

      # Deletion must be independent of representation.
      # Size lower bounds carried only by closed negations must project exactly,
      # at every valid index and independently of their BDD representation.
      for minimum_size <- 1..6 do
        canonical = open_tuple(List.duplicate(term(), minimum_size))

        by_negation =
          Enum.reduce(0..(minimum_size - 1), open_tuple([]), fn arity, acc ->
            opt_difference(acc, tuple(List.duplicate(term(), arity)))
          end)

        assert equal?(canonical, by_negation)

        expected = open_tuple(List.duplicate(term(), minimum_size - 1))

        for index <- 0..(minimum_size - 1) do
          assert by_negation
                 |> tuple_delete_at(index)
                 |> equal?(expected)
        end
      end

      # An open negative whose explicit prefix stops before the deleted index
      # must still have an exact insertion inverse image.
      assert open_tuple([term(), term()])
             |> opt_difference(open_tuple([atom()]))
             |> tuple_delete_at(1)
             |> equal?(opt_difference(open_tuple([term()]), open_tuple([atom()])))
    end

    test "tuple_insert_at" do
      assert tuple_insert_at(tuple([integer(), atom()]), 3, boolean()) == :badindex
      assert tuple_insert_at(tuple([integer(), atom()]), -1, boolean()) == :badindex
      assert tuple_insert_at(integer(), 0, boolean()) == :badtuple
      assert tuple_insert_at(term(), 0, boolean()) == :badtuple
      assert tuple_insert_at(tuple([none()]), 0, boolean()) == :badtuple

      # Out-of-bounds in a union
      assert opt_union(tuple([integer(), atom()]), tuple([float()]))
             |> tuple_insert_at(2, boolean()) == :badindex

      # Test inserting into a closed tuple
      assert tuple_insert_at(tuple([integer(), atom()]), 1, boolean()) ==
               tuple([integer(), boolean(), atom()])

      # Test inserting at the beginning of a tuple
      assert tuple_insert_at(tuple([integer(), atom()]), 0, boolean()) ==
               tuple([boolean(), integer(), atom()])

      # Test inserting at the end of a tuple
      assert tuple_insert_at(tuple([integer(), atom()]), 2, boolean()) ==
               tuple([integer(), atom(), boolean()])

      # Test inserting into an empty tuple
      assert tuple_insert_at(empty_tuple(), 0, integer()) == tuple([integer()])

      # Test inserting into an open tuple
      assert tuple_insert_at(open_tuple([integer(), atom()]), 1, boolean()) ==
               open_tuple([integer(), boolean(), atom()])

      # Test inserting a dynamic type
      assert tuple_insert_at(tuple([integer(), atom()]), 1, dynamic()) ==
               dynamic(tuple([integer(), term(), atom()]))

      assert tuple_insert_at(
               tuple([boolean()]),
               1,
               opt_union(dynamic(integer()), atom([:inserted]))
             )
             |> equal?(
               opt_union(
                 tuple([boolean(), atom([:inserted])]),
                 dynamic(tuple([boolean(), integer()]))
               )
             )

      # Test inserting into a dynamic tuple
      assert tuple_insert_at(dynamic(tuple([integer(), atom()])), 1, boolean())
             |> equal?(dynamic(tuple([integer(), boolean(), atom()])))

      assert tuple_insert_at(dynamic(tuple([integer(), atom()])), 3, boolean()) == :badindex

      # Test inserting into a union of tuples
      assert tuple_insert_at(opt_union(tuple([integer()]), tuple([atom()])), 0, boolean()) ==
               opt_union(tuple([boolean(), integer()]), tuple([boolean(), atom()]))

      assert opt_difference(tuple(), empty_tuple())
             |> tuple_insert_at(1, boolean())
             |> equal?(open_tuple([term(), boolean()]))

      inserted = tuple_insert_at(projected_negative_tuple(200), 1, atom([:inserted]))
      assert tuple_fetch(inserted, 1) == {false, atom([:inserted])}

      # Test inserting into a difference of tuples
      assert opt_difference(tuple([integer(), atom(), boolean()]), tuple([term(), term()]))
             |> tuple_insert_at(1, float())
             |> equal?(tuple([integer(), float(), atom(), boolean()]))

      # Inserting must be a congruence wrt equal?, even when the positive side is
      # the implicit top (a negation with :bdd_top branches) rather than an
      # explicit open leaf. Here t2 == open_tuple([term(), term()]).
      t2 = opt_difference(open_tuple([]), opt_union(tuple([]), tuple([term()])))
      assert equal?(t2, open_tuple([term(), term()]))

      assert tuple_insert_at(t2, 2, float())
             |> equal?(tuple_insert_at(open_tuple([term(), term()]), 2, float()))

      # The inserted index is actually constrained to float().
      refute subtype?(tuple([integer(), integer(), atom()]), tuple_insert_at(t2, 2, float()))

      # Test inserting into a complex union involving dynamic
      assert opt_union(tuple([integer(), atom()]), dynamic(tuple([float(), binary()])))
             |> tuple_insert_at(1, boolean())
             |> equal?(
               opt_union(
                 tuple([integer(), boolean(), atom()]),
                 dynamic(tuple([float(), boolean(), binary()]))
               )
             )

      # If you successfully intersect at position index in a type, then the dynamic values
      # that succeed are intersected with tuples of size at least index
      assert dynamic(opt_union(tuple(), integer()))
             |> tuple_insert_at(1, boolean())
             |> equal?(dynamic(open_tuple([term(), boolean()])))

      # Errors must propagate even when the inserted value is dynamic
      assert tuple_insert_at(integer(), 0, dynamic()) == :badtuple
      assert tuple_insert_at(tuple([atom([:ok])]), 2, dynamic()) == :badindex

      # Must not crash when a gradual descr's static part is a non-normalized
      # empty (semantically empty but syntactically present) non-tuple component.
      a1 = opt_union(dynamic(), non_empty_list(integer(), none()))
      assert equal?(a1, dynamic())

      assert tuple_insert_at(a1, 1, atom([:x]))
             |> equal?(tuple_insert_at(dynamic(), 1, atom([:x])))

      a2 = opt_union(tuple([dynamic()]), non_empty_list(none()))
      assert equal?(a2, tuple([dynamic()]))

      assert tuple_insert_at(a2, 1, atom([:x]))
             |> equal?(tuple_insert_at(tuple([dynamic()]), 1, atom([:x])))
    end

    test "tuple_insert_at with empty literals" do
      t = opt_union(tuple([none()]), tuple([atom(), atom()]))
      assert equal?(tuple_insert_at(t, 2, integer()), tuple([atom(), atom(), integer()]))
    end

    test "tuple_replace_at" do
      assert tuple_replace_at(tuple([integer(), atom()]), 2, boolean()) == :badindex
      assert tuple_replace_at(tuple([integer(), atom()]), -1, boolean()) == :badindex
      assert tuple_replace_at(empty_tuple(), 0, boolean()) == :badindex
      assert tuple_replace_at(integer(), 0, boolean()) == :badtuple
      assert tuple_replace_at(term(), 0, boolean()) == :badtuple
      assert tuple_replace_at(tuple([none()]), 0, boolean()) == :badtuple

      # Out-of-bounds in a union
      assert opt_union(tuple([integer(), atom()]), tuple([float()]))
             |> tuple_replace_at(1, boolean()) == :badindex

      # Test replacing an element in a closed tuple
      assert tuple_replace_at(tuple([integer(), atom(), boolean()]), 1, float()) ==
               tuple([integer(), float(), boolean()])

      # Test replacing the first element of a closed tuple
      assert tuple_replace_at(tuple([integer(), atom()]), 0, boolean()) ==
               tuple([boolean(), atom()])

      # Test replacing the last element of a closed tuple
      assert tuple_replace_at(tuple([integer(), atom()]), 1, boolean()) ==
               tuple([integer(), boolean()])

      # Test replacing in an open tuple
      assert tuple_replace_at(open_tuple([integer(), atom(), boolean()]), 1, float()) ==
               open_tuple([integer(), float(), boolean()])

      # Test replacing with a dynamic type
      assert tuple_replace_at(tuple([integer(), atom()]), 1, dynamic()) ==
               dynamic(tuple([integer(), term()]))

      # Test replacing in a dynamic tuple
      assert tuple_replace_at(dynamic(tuple([integer(), atom()])), 1, boolean())
             |> equal?(dynamic(tuple([integer(), boolean()])))

      # Test replacing in a union of tuples
      assert tuple_replace_at(opt_union(tuple([integer()]), tuple([atom()])), 0, boolean()) ==
               tuple([boolean()])

      # Test replacing in an intersection of tuples
      assert opt_intersection(tuple([integer(), atom()]), tuple([term(), boolean()]))
             |> tuple_replace_at(1, float()) == tuple([integer(), float()])

      # Replacing in a difference where the negation actually constrains the
      # positive (not just by arity). The replaced position drops its negative
      # constraint, the other positions keep theirs.
      assert opt_difference(tuple([atom(), atom()]), tuple([atom([:a]), term()]))
             |> tuple_replace_at(0, boolean())
             |> equal?(tuple([boolean(), atom()]))

      assert opt_difference(tuple([atom(), atom()]), tuple([atom([:a]), term()]))
             |> tuple_replace_at(1, boolean())
             |> equal?(opt_difference(tuple([atom(), boolean()]), tuple([atom([:a]), boolean()])))

      # Errors must propagate even when the replacement value is dynamic
      assert tuple_replace_at(integer(), 0, dynamic()) == :badtuple
      assert tuple_replace_at(term(), 0, dynamic()) == :badtuple
      assert tuple_replace_at(tuple([atom([:ok])]), 1, dynamic()) == :badindex
      assert tuple_replace_at(empty_tuple(), 0, dynamic()) == :badindex

      # Out-of-bounds writes to a dynamic fixed-size tuple must fail with :badindex
      assert tuple_replace_at(dynamic(tuple([atom([:ok]), term()])), 2, binary()) ==
               :badindex

      assert tuple_replace_at(dynamic(tuple([atom([:ok])])), 1, binary()) == :badindex

      # Test replacing in a complex union involving dynamic
      assert opt_union(tuple([integer(), atom()]), dynamic(tuple([float(), binary()])))
             |> tuple_replace_at(1, boolean())
             |> equal?(
               opt_union(
                 tuple([integer(), boolean()]),
                 dynamic(tuple([float(), boolean()]))
               )
             )

      # Successfully replacing at position `index` in a tuple means that the dynamic
      # values that succeed are intersected with tuples of size at least `index + 1`
      assert dynamic(tuple())
             |> tuple_replace_at(0, boolean())
             |> equal?(dynamic(open_tuple([boolean()])))

      assert dynamic(term())
             |> tuple_replace_at(0, boolean())
             |> equal?(dynamic(open_tuple([boolean()])))

      assert dynamic(opt_union(tuple(), integer()))
             |> tuple_replace_at(1, boolean())
             |> equal?(dynamic(open_tuple([term(), boolean()])))
    end

    test "tuple_values" do
      assert tuple_values(term()) == :badtuple
      assert tuple_values(dynamic()) == dynamic()
      assert tuple_values(none()) == :badtuple
      assert tuple_values(integer()) == :badtuple
      assert tuple_values(tuple([none()])) == :badtuple
      assert tuple_values(tuple([])) == none()
      assert tuple_values(dynamic(tuple([none()]))) == :badtuple
      assert tuple_values(dynamic(tuple([]))) == dynamic(none())
      assert tuple_values(tuple()) == term()
      assert tuple_values(open_tuple([integer()])) == term()
      assert tuple_values(tuple([integer(), atom()])) == opt_union(integer(), atom())

      assert tuple_values(opt_union(tuple([float(), pid()]), tuple([reference()]))) ==
               opt_union(float(), opt_union(pid(), reference()))

      assert tuple_values(opt_difference(tuple([number(), atom()]), tuple([float(), term()]))) ==
               opt_union(integer(), atom())

      assert opt_union(tuple([atom([:ok])]), open_tuple([integer()]))
             |> opt_difference(open_tuple([term(), term()]))
             |> tuple_values() == opt_union(atom([:ok]), integer())

      assert tuple_values(
               opt_difference(tuple([number(), atom()]), tuple([float(), atom([:ok])]))
             ) ==
               opt_union(number(), atom())

      assert tuple_values(dynamic(tuple())) == dynamic()
      assert tuple_values(dynamic(tuple([integer()]))) == dynamic(integer())

      assert tuple_values(opt_union(dynamic(tuple([integer()])), tuple([atom()]))) ==
               opt_union(dynamic(integer()), atom())

      assert tuple_values(opt_union(dynamic(tuple()), integer())) == :badtuple
      assert tuple_values(dynamic(opt_union(integer(), tuple([atom()])))) == dynamic(atom())

      assert tuple_values(opt_union(dynamic(tuple([integer()])), tuple([integer()])))
             |> equal?(integer())

      assert tuple_values(opt_union(tuple([]), tuple([integer()]))) == integer()
    end

    test "map_to_list" do
      assert map_to_list(:term) == :badmap
      assert map_to_list(integer()) == :badmap
      assert map_to_list(opt_union(open_map(), integer())) == :badmap
      assert map_to_list(none()) == :badmap
      assert map_to_list(dynamic()) == {:ok, dynamic(list(tuple([term(), term()])))}

      # An empty static map is ignored in gradual types
      empty =
        opt_union(closed_map(b: {atom(), false}), empty_map())
        |> opt_intersection(open_map(a: {integer(), false}))

      assert empty?(empty)
      assert {:ok, list} = map_to_list(opt_union(dynamic(), empty))
      assert equal?(list, dynamic(list(tuple([term(), term()]))))

      # A non existent map type is refused
      assert open_map()
             |> opt_difference(open_map(a: {term(), true}, c: {term(), true}))
             |> map_to_list() == :badmap

      assert map_to_list(empty_map()) == {:ok, empty_list()}
      assert map_to_list(open_map()) == {:ok, list(tuple([term(), term()]))}

      assert map_to_list(closed_map(a: {integer(), false})) ==
               {:ok, non_empty_list(tuple([atom([:a]), integer()]))}

      assert map_to_list(closed_map(a: {term(), false})) ==
               {:ok, non_empty_list(tuple([atom([:a]), term()]))}

      assert map_to_list(closed_map(a: {integer(), false}, b: {atom(), false})) ==
               {:ok,
                non_empty_list(
                  tuple([atom([:a]), integer()])
                  |> opt_union(tuple([atom([:b]), atom()]))
                )}

      assert map_to_list(
               opt_union(closed_map(a: {float(), false}), closed_map(b: {pid(), false}))
             ) ==
               {:ok,
                non_empty_list(
                  tuple([atom([:a]), float()])
                  |> opt_union(tuple([atom([:b]), pid()]))
                )}

      # Test with struct-like descrs
      assert map_to_list(closed_map(__struct__: {term(), false})) ==
               {:ok, non_empty_list(tuple([atom([:__struct__]), term()]))}

      # Test with domain keys
      assert map_to_list(closed_map([{domain_key(:integer), binary()}])) ==
               {:ok, list(tuple([integer(), binary()]))}

      assert map_to_list(closed_map([{domain_key(:tuple), binary()}])) ==
               {:ok, list(tuple([tuple(), binary()]))}

      # Test with both atom keys and domain keys
      map_with_both =
        closed_map([
          {:a, {atom([:ok]), false}},
          {:b, {float(), false}},
          {domain_key(:integer), binary()},
          {domain_key(:tuple), pid()}
        ])

      assert map_to_list(map_with_both) ==
               {:ok,
                non_empty_list(
                  tuple([atom([:a]), atom([:ok])])
                  |> opt_union(tuple([atom([:b]), float()]))
                  |> opt_union(tuple([integer(), binary()]))
                  |> opt_union(tuple([tuple(), pid()]))
                )}

      # Test open maps - should return list of key-value tuples
      assert map_to_list(open_map()) == {:ok, list(tuple([term(), term()]))}

      assert map_to_list(open_map(a: {integer(), false})) ==
               {:ok, non_empty_list(tuple([term(), term()]))}

      {:ok, list} = map_to_list(open_map([{domain_key(:integer), binary()}]))

      assert list(
               Enum.reduce(
                 [binary(), bitstring_no_binary(), float(), pid(), port(), reference()] ++
                   [fun(), atom(), tuple(), open_map(), list(term(), term())],
                 tuple([integer(), binary()]),
                 fn domain, acc -> opt_union(acc, tuple([domain, term()])) end
               )
             )
             |> equal?(list)

      # Test with multiple domain keys
      multiple_domains =
        closed_map([
          {domain_key(:integer), atom([:int])},
          {domain_key(:float), atom([:float])},
          {domain_key(:atom), binary()},
          {domain_key(:binary), integer()},
          {domain_key(:tuple), float()}
        ])

      assert map_to_list(multiple_domains) ==
               {:ok,
                list(
                  tuple([integer(), atom([:int])])
                  |> opt_union(tuple([float(), atom([:float])]))
                  |> opt_union(tuple([atom(), binary()]))
                  |> opt_union(tuple([binary(), integer()]))
                  |> opt_union(tuple([tuple(), float()]))
                )}

      # Test dynamic maps
      assert map_to_list(dynamic(open_map())) ==
               {:ok, dynamic(list(tuple([term(), term()])))}

      assert map_to_list(dynamic(closed_map(a: {integer(), false}))) ==
               {:ok, dynamic(non_empty_list(tuple([atom([:a]), integer()])))}

      assert map_to_list(
               opt_union(
                 dynamic(closed_map(a: {integer(), false})),
                 closed_map(b: {atom(), false})
               )
             ) ==
               {:ok,
                opt_union(
                  non_empty_list(tuple([atom([:b]), atom()])),
                  dynamic(
                    non_empty_list(
                      opt_union(
                        tuple([atom([:a]), integer()]),
                        tuple([atom([:b]), atom()])
                      )
                    )
                  )
                )}

      # A static integer is refused
      assert map_to_list(opt_union(dynamic(open_map()), integer())) == :badmap

      # Test with negations
      assert map_to_list(
               opt_difference(
                 closed_map(a: {integer(), false}, b: {atom(), false}),
                 closed_map(a: {integer(), false})
               )
             ) ==
               {:ok,
                non_empty_list(
                  tuple([atom([:a]), integer()])
                  |> opt_union(tuple([atom([:b]), atom()]))
                )}

      # If a key is removed entirely by a negation, it should not appear in the result
      assert closed_map(a: {integer(), true}, b: {atom(), false})
             |> opt_difference(closed_map(a: {integer(), false}, b: {term(), false}))
             |> map_to_list() ==
               {:ok, non_empty_list(tuple([atom([:b]), atom()]))}
    end

    test "domain_to_args" do
      # take complex tuples, normalize them, and check if they are still equal
      complex_tuples = [
        tuple([term(), atom(), number()])
        |> opt_difference(tuple([atom(), atom(), float()])),
        # overlapping union and difference producing multiple variants
        opt_difference(
          tuple([opt_union(atom(), pid()), opt_union(integer(), float())]),
          tuple([opt_union(atom(), pid()), float()])
        )
      ]

      Enum.each(complex_tuples, fn domain ->
        args = domain_to_args(domain)

        assert Enum.reduce(args, none(), &opt_union(args_to_domain(&1), &2))
               |> equal?(domain)
      end)
    end

    test "map_fetch_key" do
      assert map_fetch_key(term(), :a) == :badmap
      assert map_fetch_key(opt_union(open_map(), integer()), :a) == :badmap
      assert map_fetch_key(opt_difference(open_map(), open_map()), :a) == :badmap

      assert map_fetch_key(
               opt_difference(closed_map(a: {integer(), false}), closed_map(a: {term(), false})),
               :a
             ) ==
               :badmap

      assert map_fetch_key(open_map(), :a) == :badkey
      assert map_fetch_key(open_map(a: {none(), true}), :a) == :badkey

      assert map_fetch_key(
               opt_union(closed_map(a: {integer(), false}), closed_map(b: {atom(), false})),
               :a
             ) ==
               :badkey

      assert map_fetch_key(closed_map(a: {integer(), false}), :a) == {false, integer()}

      assert map_fetch_key(
               opt_union(closed_map(a: {integer(), false}), closed_map(a: {atom(), false})),
               :a
             ) ==
               {false, opt_union(integer(), atom())}

      {false, value_type} =
        open_map(my_map: {open_map(foo: {integer(), false}), false})
        |> opt_intersection(open_map(my_map: {open_map(bar: {boolean(), false}), false}))
        |> map_fetch_key(:my_map)

      assert equal?(value_type, open_map(foo: {integer(), false}, bar: {boolean(), false}))

      {false, value_type} =
        closed_map(a: {opt_union(integer(), atom()), false})
        |> opt_difference(open_map(a: {integer(), false}))
        |> map_fetch_key(:a)

      assert equal?(value_type, atom())

      {false, value_type} =
        closed_map(a: {integer(), false}, b: {atom(), false})
        |> opt_difference(closed_map(a: {integer(), false}, b: {atom([:foo]), false}))
        |> map_fetch_key(:a)

      assert equal?(value_type, integer())

      {false, value_type} =
        closed_map(a: {integer(), false})
        |> opt_difference(closed_map(a: {atom(), false}))
        |> map_fetch_key(:a)

      assert equal?(value_type, integer())

      {false, value_type} =
        open_map(a: {integer(), false}, b: {atom(), false})
        |> opt_union(closed_map(a: {tuple(), false}))
        |> map_fetch_key(:a)

      assert equal?(value_type, opt_union(integer(), tuple()))

      {false, value_type} =
        closed_map(a: {atom(), false})
        |> opt_difference(closed_map(a: {atom([:foo, :bar]), false}))
        |> opt_difference(closed_map(a: {atom([:bar]), false}))
        |> map_fetch_key(:a)

      assert equal?(value_type, opt_intersection(atom(), opt_negation(atom([:foo, :bar]))))

      assert closed_map(
               a: {opt_union(atom([:ok]), pid()), false},
               b: {integer(), false},
               c: {tuple(), false}
             )
             |> opt_difference(open_map(a: {atom([:ok]), false}, b: {integer(), false}))
             |> opt_difference(open_map(a: {atom(), false}, c: {tuple(), false}))
             |> map_fetch_key(:a) == {false, pid()}

      assert closed_map(
               a: {opt_union(atom([:foo]), pid()), false},
               b: {integer(), false},
               c: {tuple(), false}
             )
             |> opt_difference(open_map(a: {atom([:foo]), false}, b: {integer(), false}))
             |> opt_difference(open_map(a: {atom(), false}, c: {tuple(), false}))
             |> map_fetch_key(:a) == {false, pid()}

      assert closed_map(a: {opt_union(atom([:foo, :bar, :baz]), integer()), false})
             |> opt_difference(open_map(a: {atom([:foo, :bar]), false}))
             |> opt_difference(open_map(a: {atom([:foo, :baz]), false}))
             |> map_fetch_key(:a) == {false, integer()}
    end

    test "map_fetch_key is independent from empty map literals" do
      map =
        opt_union(
          closed_map(b: {term(), false}),
          closed_map(a: {none(), false})
        )

      assert equal?(map, closed_map(b: {term(), false}))
      assert map_fetch_key(map, :b) == {false, term()}

      # An empty positive product with negatives must not contribute its field.
      map = closed_map(a: {atom(), false})

      empty =
        open_map(
          a: {opt_union(atom(), integer()), false},
          c: {none(), false}
        )
        |> opt_difference(
          open_map(
            a: {atom(), false},
            b: {term(), false}
          )
        )

      equivalent = opt_union(map, empty)

      assert empty?(empty)
      assert equal?(map, equivalent)
      assert map_fetch_key(equivalent, :a) == map_fetch_key(map, :a)

      # Original issue reproduction.
      map = closed_map(a: {term(), false})
      empty = open_map(c: {none(), false})
      cover = opt_union(map, empty)
      equivalent = opt_difference(cover, opt_difference(cover, map))

      assert equal?(map, equivalent)
      assert map_fetch_key(equivalent, :a) == map_fetch_key(map, :a)
    end

    # Times out without a projection-only map_fetch_key path
    test "map_fetch_key with projected negative maps" do
      assert map_fetch_key(projected_negative_map(100), :k) == {false, open_map()}
    end

    test "map_fetch_key with dynamic" do
      assert map_fetch_key(dynamic(), :a) == {true, dynamic()}
      assert map_fetch_key(opt_union(dynamic(), integer()), :a) == :badmap

      assert map_fetch_key(opt_union(dynamic(open_map(a: {integer(), false})), integer()), :a) ==
               :badmap

      assert map_fetch_key(opt_union(dynamic(integer()), integer()), :a) == :badmap

      assert opt_intersection(dynamic(), open_map(a: {integer(), false}))
             |> map_fetch_key(:a) == {false, opt_intersection(integer(), dynamic())}

      {false, type} =
        opt_union(dynamic(integer()), open_map(a: {integer(), false})) |> map_fetch_key(:a)

      assert equal?(type, integer())

      assert opt_union(dynamic(integer()), open_map(a: {integer(), true}))
             |> map_fetch_key(:a) ==
               :badkey

      assert opt_union(dynamic(open_map(a: {atom(), false})), open_map(a: {integer(), false}))
             |> map_fetch_key(:a) == {false, opt_union(dynamic(atom()), integer())}
    end

    test "map_fetch_key with domain keys" do
      integer_to_atom = open_map([{domain_key(:integer), atom()}])
      assert map_fetch_key(integer_to_atom, :foo) == :badkey

      # the key :a is for sure of type pid and exists in type
      # %{atom() => pid()} and not %{:a => not_set()}
      t1 = closed_map([{domain_key(:atom), pid()}])
      t2 = closed_map(a: {none(), true})
      t3 = open_map(a: {none(), true})

      # Indeed, t2 is equivalent to the empty map
      assert map_fetch_key(opt_difference(t1, t2), :a) == :badkey
      assert map_fetch_key(opt_difference(t1, t3), :a) == {false, pid()}

      t4 = closed_map([{domain_key(:pid), atom()}])
      assert map_fetch_key(opt_difference(t1, t4) |> opt_difference(t3), :a) == {false, pid()}

      assert map_fetch_key(closed_map([{domain_key(:atom), pid()}]), :a) == :badkey

      assert map_fetch_key(dynamic(closed_map([{domain_key(:atom), pid()}])), :a) ==
               {true, dynamic(pid())}

      assert closed_map([{domain_key(:atom), number()}])
             |> opt_difference(open_map(a: {integer(), true}))
             |> map_fetch_key(:a) == {false, float()}

      assert closed_map([{domain_key(:atom), number()}])
             |> opt_difference(closed_map(b: {integer(), true}))
             |> map_fetch_key(:a) == :badkey
    end
  end

  describe "numberize" do
    test "with static" do
      assert numberize_unions_or_term(term()) == term()

      assert open_map(
               list: {list(integer(), atom()), false},
               tuple: {tuple([float(), binary(), integer()]), false}
             )
             |> numberize_unions_or_term() ==
               open_map(
                 list: {list(number(), atom()), false},
                 tuple: {tuple([number(), binary(), number()]), false}
               )
    end

    test "with dynamic" do
      assert numberize_unions_or_term(dynamic()) == dynamic()

      assert dynamic(list(binary(), float())) |> numberize_unions_or_term() ==
               dynamic(list(binary(), number()))
    end

    test "with domain keys" do
      assert closed_map([{domain_key(:integer), integer()}]) |> numberize_unions_or_term() ==
               closed_map([{domain_key(:integer), number()}])

      assert open_map([{domain_key(:tuple), tuple([float()])}, {:a, {integer(), false}}])
             |> numberize_unions_or_term() ==
               open_map([{domain_key(:tuple), tuple([number()])}, {:a, {number(), false}}])
    end

    test "with unions" do
      assert opt_union(tuple([integer()]), tuple([binary(), float()]))
             |> numberize_unions_or_term() ==
               opt_union(tuple([number()]), tuple([binary(), number()]))
    end

    test "with negations or intersections" do
      assert opt_difference(term(), tuple([float()])) |> numberize_unions_or_term() == term()

      assert opt_difference(open_map(a: {integer(), false}), closed_map(a: {integer(), false}))
             |> numberize_unions_or_term() == term()

      assert tuple([opt_difference(tuple(), tuple([float()]))]) |> numberize_unions_or_term() ==
               term()

      assert dynamic(opt_difference(non_empty_list(term()), non_empty_list(integer())))
             |> numberize_unions_or_term() == term()
    end

    test "with recursive types" do
      node =
        recursive(:x, %{x: {:or, atom([nil]), {:tuple, [integer(), {:var, :x}]}}})

      assert numberize_unions_or_term(node) == term()
      assert numberize_unions_or_term(tuple([node])) == term()
      assert numberize_unions_or_term(dynamic(open_map(a: {node, false}))) == term()
    end
  end

  describe "map_get" do
    test "with domain keys" do
      assert map_get(term(), term()) == :badmap

      map_type = closed_map([{domain_key(:tuple), binary()}])
      assert map_get(map_type, tuple()) == {:ok, binary()}

      # Type with all domain types
      # %{:bar => :ok, integer() => :int, float() => :float, atom() => binary(), binary() => integer(), tuple() => float(), map() => pid(), reference() => port(), pid() => boolean()}
      all_domains =
        closed_map([
          {:bar, {atom([:ok]), false}},
          {domain_key(:integer), atom([:int])},
          {domain_key(:float), atom([:float])},
          {domain_key(:atom), binary()},
          {domain_key(:binary), integer()},
          {domain_key(:tuple), float()},
          {domain_key(:map), pid()},
          {domain_key(:reference), port()},
          {domain_key(:pid), reference()},
          {domain_key(:port), boolean()}
        ])

      assert map_get(all_domains, atom([:bar])) == {:ok, atom([:ok])}

      assert map_get(all_domains, integer()) == {:ok, atom([:int])}
      assert map_get(all_domains, number()) == {:ok, atom([:int, :float])}

      assert map_get(all_domains, empty_list()) == :error
      assert map_get(all_domains, atom([:foo])) == {:ok, binary()}
      assert map_get(all_domains, binary()) == {:ok, integer()}
      assert map_get(all_domains, tuple([integer(), atom()])) == {:ok, float()}
      assert map_get(all_domains, empty_map()) == {:ok, pid()}

      # Union
      assert map_get(all_domains, opt_union(tuple(), empty_map())) ==
               {:ok, opt_union(float(), pid())}

      # Removing all maps with tuple keys
      t_no_tuple = opt_difference(all_domains, closed_map([{domain_key(:tuple), float()}]))

      maps_with_tuple_keys =
        opt_difference(open_map(), open_map([{domain_key(:tuple), none()}]))

      t_really_no_tuple = opt_difference(all_domains, maps_with_tuple_keys)
      assert subtype?(all_domains, open_map())
      # It's only closed maps, so it should not change
      assert map_get(t_no_tuple, tuple()) == {:ok, float()}
      # Exclude maps with at least one tuple key, retaining the other domains.
      refute empty?(t_really_no_tuple)
      assert map_get(t_really_no_tuple, tuple()) == :error
      assert map_get(t_really_no_tuple, atom([:bar])) == {:ok, atom([:ok])}
      assert map_get(t_really_no_tuple, integer()) == {:ok, atom([:int])}

      t1 = closed_map([{domain_key(:tuple), integer()}])
      t2 = closed_map([{domain_key(:tuple), float()}])
      t3 = opt_union(t1, t2)
      assert map_get(t3, tuple()) == {:ok, number()}
    end

    test "with dynamic" do
      assert map_get(dynamic(), term()) == {:ok, dynamic()}
      assert map_get(dynamic(), atom([:a])) == {:ok, dynamic()}

      # Equal dynamic types select no values at no keys
      all = opt_union(opt_negation(open_map()), open_map())

      for type <- [dynamic(), dynamic(all), dynamic(open_map())] do
        assert map_get(type, none()) == :error
      end
    end

    test "with atom fall back" do
      map =
        closed_map([
          {:a, {atom([:a]), false}},
          {:b, {atom([:b]), false}},
          {domain_key(:atom), pid()}
        ])

      assert map_get(map, atom([:a, :b])) ==
               {:ok, atom([:a, :b])}

      assert map_get(map, atom([:a, :c])) ==
               {:ok, opt_union(atom([:a]), pid())}

      assert map_get(map, atom() |> opt_difference(atom([:a, :b]))) ==
               {:ok, pid()}

      assert map_get(map, atom() |> opt_difference(atom([:a]))) ==
               {:ok, opt_union(atom([:b]), pid())}

      assert map_get(closed_map(a: {atom([:a]), false}, b: {atom([:b]), false}), atom()) ==
               {:ok, atom([:a, :b])}

      assert map_get(closed_map([{domain_key(:atom), integer()}]), atom([:a, :b])) ==
               {:ok, integer()}

      # Have one of the keys be a __struct__
      map =
        closed_map([
          {:a, {atom([:a]), false}},
          {:__struct__, {term(), false}},
          {domain_key(:atom), pid()}
        ])

      {:ok, term} = map_get(map, atom() |> opt_difference(atom([:a])))
      assert equal?(term, term())

      base = open_map([{domain_key(:atom), term()}])
      bad = open_map(a: {opt_negation(integer()), true})
      map = opt_negation(opt_union(opt_negation(base), bad))

      assert equal?(map, open_map(a: {integer(), false}))

      {:ok, type} = map_get(map, atom())
      assert equal?(type, term())

      {:ok, type} = map_get(map, atom([:a]))
      assert equal?(type, integer())

      map = closed_map([{:a, {term(), false}}, {domain_key(:atom), integer()}])

      {:ok, type} = map_get(map, atom())
      assert equal?(type, term())

      {:ok, type} = map_get(map, atom([:a]))
      assert equal?(type, term())

      {:ok, type} = map_get(map, opt_difference(atom(), atom([:a])))
      assert equal?(type, integer())

      map =
        closed_map([{:a, {term(), false}}, {domain_key(:atom), integer()}])
        |> opt_difference(open_map(a: {opt_negation(pid()), false}))

      {:ok, type} = map_get(map, atom())
      assert equal?(type, opt_union(integer(), pid()))

      {:ok, type} = map_get(map, atom([:a]))
      assert equal?(type, pid())

      {:ok, type} = map_get(map, opt_difference(atom(), atom([:a])))
      assert equal?(type, integer())

      map =
        closed_map([
          {:a, {term(), false}},
          {:b, {binary(), false}},
          {domain_key(:atom), integer()}
        ])
        |> opt_difference(open_map(a: {opt_negation(pid()), false}))

      {:ok, type} = map_get(map, atom())
      assert equal?(type, opt_union(opt_union(integer(), pid()), binary()))

      {:ok, type} = map_get(map, atom([:a, :b]))
      assert equal?(type, opt_union(pid(), binary()))

      {:ok, type} = map_get(map, opt_difference(atom(), atom([:a, :b])))
      assert equal?(type, integer())
    end

    test "with lists" do
      # Verify that empty_list() bitmap type maps to :list domain (not :empty_list domain)
      map_with_list_domain = closed_map([{domain_key(:list), atom([:empty])}])

      # empty_list() should access the :list domain
      assert map_get(map_with_list_domain, empty_list()) == {:ok, atom([:empty])}

      # non_empty_list() should also access the :list domain
      assert map_get(map_with_list_domain, non_empty_list(integer())) ==
               {:ok, atom([:empty])}

      # list() should also access the :list domain
      assert map_get(map_with_list_domain, list(integer())) ==
               {:ok, atom([:empty])}

      # If I create a map and instantiate both empty_list() and non_empty_list(integer()), it should return the union of the two types
      map =
        closed_map([{domain_key(:list), atom([:empty])}, {domain_key(:list), atom([:non_empty])}])

      assert map_get(map, empty_list()) == {:ok, atom([:empty, :non_empty])}

      assert map_get(map, non_empty_list(integer())) ==
               {:ok, atom([:empty, :non_empty])}

      assert map_get(map, list(integer())) == {:ok, atom([:empty, :non_empty])}
    end

    # Times out without a projection-only map_get path
    test "with projected negative maps" do
      assert map_get(projected_negative_map(100), atom([:k])) == {:ok, open_map()}
    end
  end

  describe "map_update" do
    test "with static atom keys" do
      assert map_update(open_map(key: {binary(), false}), atom([:key]), integer(), :reject, true) ==
               {binary(), open_map(key: {integer(), false}), []}

      assert map_update(
               dynamic(open_map(key: {binary(), false})),
               atom([:key]),
               integer(),
               :reject,
               true
             ) ==
               {dynamic(binary()), dynamic(open_map(key: {integer(), false})), []}

      # Optional fail for static maps
      assert map_update(
               open_map(key: {atom([:value]), true}),
               atom([:key]),
               integer(),
               :reject,
               true
             ) ==
               {:error, [badkey: :key]}

      # ...unless forcing
      assert map_update(
               open_map(key: {atom([:value]), true}),
               atom([:key]),
               integer(),
               :force,
               true
             ) ==
               {atom([:value]), open_map(key: {integer(), false}), []}

      # But optional does not fail for dynamic ones
      assert map_update(
               dynamic(open_map(key: {atom([:value]), true})),
               atom([:key]),
               integer(),
               :reject,
               true
             ) ==
               {dynamic(atom([:value])), dynamic(open_map(key: {integer(), false})), []}

      assert map_update(dynamic(), atom([:key]), integer(), :reject, true) ==
               {dynamic(), dynamic(open_map(key: {integer(), false})), []}

      # Empty value fails for static maps
      assert map_update(closed_map(key: {none(), true}), atom([:key]), integer(), :reject, true) ==
               {:error, [badkey: :key]}

      # ...unless forcing
      assert map_update(
               closed_map(key: {none(), true}),
               atom([:key]),
               integer(),
               :force,
               true
             ) ==
               {none(), closed_map(key: {integer(), false}), []}

      # When putting multiple keys, we don't know which one will be set
      assert map_update(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               atom([:key1, :key2]),
               integer(),
               :reject,
               true
             ) ==
               {opt_union(atom(), binary()),
                opt_union(
                  open_map(key1: {atom(), false}, key2: {integer(), false}),
                  open_map(key1: {integer(), false}, key2: {binary(), false})
                ), []}

      # When putting multiple keys, all have to be set
      assert map_update(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               atom([:key1, :key3]),
               integer(),
               :reject,
               true
             ) ==
               {term(),
                opt_union(
                  open_map(key1: {integer(), false}, key2: {binary(), false}),
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  )
                ), [badkey: :key3]}

      # ...unless forcing
      assert map_update(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               atom([:key1, :key3]),
               integer(),
               :force,
               true
             ) ==
               {term(),
                opt_union(
                  open_map(key1: {integer(), false}, key2: {binary(), false}),
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  )
                ), []}

      # ...unless dynamic
      assert map_update(dynamic(open_map()), atom([:key1, :key2]), integer(), :reject, true) ==
               {dynamic(),
                dynamic(
                  opt_union(
                    open_map(key1: {integer(), false}),
                    open_map(key2: {integer(), false})
                  )
                ), []}

      # A semantically empty map reports an invalid operand, not a missing key.
      assert open_map()
             |> opt_difference(open_map(a: {term(), true}, c: {term(), true}))
             |> map_update(atom([:b]), integer(), :reject, true) == :badmap

      # ... even when forcing.
      assert open_map()
             |> opt_difference(open_map(a: {term(), true}, c: {term(), true}))
             |> map_update(atom([:b]), integer(), :force, true) == :badmap
    end

    # Times out without a projection-aware map_update path
    test "with projected negative maps" do
      assert map_update(projected_negative_map(100), atom([:k]), binary(), :reject, true) ==
               {open_map(), open_map(k: {binary(), false}, x: {term(), false}), []}
    end

    test "with non-empty open maps does not call the callback with none from absent branches" do
      # This is a test of the map_update_fun/5 with forced?: false parameter.
      # We check that it does not call its typed_fun argument with `none()`
      # due to the key being absent in the map.
      static_type = opt_difference(open_map(), empty_map())
      type = dynamic(static_type)

      fun = fn value, _optional? ->
        if empty?(value), do: send(self(), :callback_invoked_with_none)
        {value, false}
      end

      assert {value, result, []} = map_update_fun(type, binary(), fun, :reject, false)
      assert equal?(value, dynamic(none()))
      assert equal?(result, type)
      refute_received :callback_invoked_with_none
    end

    test "popping a binary key drops invalidated negative map constraints" do
      non_empty_map = opt_difference(open_map(), empty_map())

      assert {value, rest, []} = map_update(non_empty_map, binary(), :delete, :reject, true)
      assert value == term()
      assert equal?(rest, open_map())
    end

    test "popping a binary key preserves constraints on disjoint key domains" do
      no_integer_keys = open_map([{domain_key(:integer), none()}])
      has_integer_key = opt_difference(open_map(), no_integer_keys)

      assert {value, rest, []} = map_update(has_integer_key, binary(), :delete, :reject, true)
      assert value == term()
      assert equal?(rest, has_integer_key)
    end

    test "domain callbacks distinguish absence from an empty required field" do
      type = opt_difference(open_map(), empty_map())

      for {optional?, expected} <- [{true, open_map()}, {false, none()}] do
        fun = fn _value, _optional? -> {none(), optional?} end
        assert {:term, rest, []} = map_update_fun(type, binary(), fun, :reject, true)
        assert equal?(rest, expected)
      end
    end

    test "required-empty callback output does not drop unrelated negative domains" do
      type =
        opt_difference(
          open_map([{domain_key(:float), binary()}, {domain_key(:integer), atom()}]),
          open_map([{domain_key(:integer), atom([:excluded])}])
        )

      # A partial relation: binary values return a PID; atom values do not return.
      fun = fn value, _optional? ->
        {if(disjoint?(value, binary()), do: none(), else: pid()), false}
      end

      assert {_value, only_float, []} = map_update_fun(type, float(), fun, :reject, true)

      assert {_value, both, []} =
               map_update_fun(type, opt_union(integer(), float()), fun, :reject, true)

      assert equal?(only_float, both)

      int_pid = open_map([{domain_key(:integer), pid()}, {domain_key(:float), pid()}])
      assert empty?(opt_intersection(both, int_pid))
    end

    test "non-forced domain updates on a union do not write missing domains" do
      int_map = closed_map([{domain_key(:integer), atom([:a])}])
      float_map = closed_map([{domain_key(:float), atom([:b])}])
      type = opt_union(int_map, float_map)

      fun = fn value, optional? ->
        refute empty?(value)
        {pid(), optional?}
      end

      int_result =
        closed_map([{domain_key(:integer), opt_union(atom([:a]), pid())}])
        |> opt_difference(empty_map())

      float_result =
        closed_map([{domain_key(:float), opt_union(atom([:b]), pid())}])
        |> opt_difference(empty_map())

      assert {_value, rest, []} = map_update_fun(type, integer(), fun, :reject, true)
      assert equal?(rest, int_result)
      refute subtype?(float_map, rest)

      required = fn value, _optional? -> fun.(value, false) end

      assert {_value, rest, []} =
               map_update_fun(type, opt_union(integer(), float()), required, :reject, true)

      assert equal?(rest, opt_union(int_result, float_result))
    end

    test "with dynamic atom keys" do
      assert {type, descr, errors} =
               map_update(
                 closed_map(key: {atom([:value]), false}),
                 dynamic(),
                 atom([:new_value]),
                 :reject,
                 true
               )

      assert equal?(type, atom([:value]))
      assert equal?(descr, closed_map(key: {atom([:new_value]), false}))
      assert errors == []

      assert {type, descr, errors} =
               map_update(
                 dynamic(closed_map(key: {atom([:value]), false})),
                 dynamic(),
                 atom([:new_value]),
                 :reject,
                 true
               )

      assert equal?(type, dynamic(atom([:value])))
      assert equal?(descr, dynamic(closed_map(key: {atom([:new_value]), false})))
      assert errors == []

      # Check struct fields
      assert {type, descr, errors} =
               map_update(
                 open_map(__struct__: {term(), false}),
                 dynamic(atom()),
                 integer(),
                 :reject,
                 true
               )

      assert type == term()

      # Some atom key holds the new value
      not_integer = opt_negation(integer())

      assert equal?(
               descr,
               opt_difference(
                 open_map(__struct__: {term(), false}),
                 open_map([{domain_key(:atom), not_integer}, __struct__: {not_integer, true}])
               )
             )

      assert errors == []

      # When precise dynamic keys are given, at least one must succeed
      assert map_update(
               closed_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key1, :key3])),
               integer(),
               :reject,
               true
             ) ==
               {atom(), closed_map(key1: {integer(), false}, key2: {binary(), false}), []}

      assert map_update(
               closed_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key3, :key4])),
               integer(),
               :reject,
               true
             ) == {:error, []}

      # ...unless forcing
      assert map_update(
               closed_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key3, :key4])),
               integer(),
               :force,
               true
             ) ==
               {none(),
                opt_union(
                  closed_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  ),
                  closed_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key4: {integer(), false}
                  )
                ), []}

      # ...unless open
      assert map_update(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key1, :key3])),
               integer(),
               :reject,
               true
             ) ==
               {term(),
                opt_union(
                  open_map(key1: {integer(), false}, key2: {binary(), false}),
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  )
                ), []}

      assert map_update(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key3, :key4])),
               integer(),
               :reject,
               true
             ) == {:error, []}
    end

    test "with domain keys" do
      fields = [
        {domain_key(:integer), binary()},
        {domain_key(:pid), binary()},
        {domain_key(:port), binary()}
      ]

      map = closed_map(fields)

      integer_result =
        closed_map([
          {domain_key(:integer), opt_union(integer(), binary())},
          {domain_key(:pid), binary()},
          {domain_key(:port), binary()}
        ])
        |> opt_difference(empty_map())

      pid_result =
        closed_map([
          {domain_key(:integer), binary()},
          {domain_key(:pid), opt_union(integer(), binary())},
          {domain_key(:port), binary()}
        ])
        |> opt_difference(empty_map())

      # Keys in several domains update all of them at once
      pid_integer_result =
        closed_map([
          {domain_key(:integer), opt_union(integer(), binary())},
          {domain_key(:pid), opt_union(integer(), binary())},
          {domain_key(:port), binary()}
        ])
        |> opt_difference(empty_map())

      reference_binary_result =
        closed_map([
          {domain_key(:binary), integer()},
          {domain_key(:reference), integer()} | fields
        ])
        |> opt_difference(empty_map())

      assert map_update(map, none(), integer(), :reject, true) == {:error, []}

      assert map_update(map, integer(), integer(), :reject, true) ==
               {binary(), integer_result, []}

      assert map_update(map, opt_union(pid(), integer()), integer(), :reject, true) ==
               {binary(), pid_integer_result, []}

      assert map_update(map, opt_union(pid(), reference()), integer(), :reject, true) ==
               {binary(), pid_result, [baddomain: reference()]}

      assert map_update(
               map,
               opt_union(pid(), dynamic(opt_union(reference(), integer()))),
               integer(),
               :reject,
               true
             ) ==
               {binary(), pid_integer_result, []}

      assert map_update(
               map,
               opt_union(pid(), dynamic(opt_union(reference(), binary()))),
               integer(),
               :reject,
               true
             ) ==
               {binary(), pid_result, []}

      assert map_update(map, dynamic(opt_union(reference(), binary())), integer(), :reject, true) ==
               {:error, []}

      # Forcing admits absent domains
      assert map_update(
               map,
               dynamic(opt_union(reference(), binary())),
               integer(),
               :force,
               true
             ) ==
               {none(), reference_binary_result, []}

      # Putting dynamic atom over record keys
      assert {type, descr, errors} =
               map_update(
                 closed_map(key1: {binary(), false}, key2: {pid(), false}),
                 atom(),
                 integer(),
                 :reject,
                 true
               )

      assert equal?(type, opt_union(binary(), pid()))

      # Keys that may be any atom update all named keys at once,
      # and some of them holds the new value
      not_integer = opt_negation(integer())

      assert equal?(
               descr,
               opt_difference(
                 closed_map(
                   key1: {opt_union(binary(), integer()), false},
                   key2: {opt_union(pid(), integer()), false}
                 ),
                 open_map([
                   {domain_key(:atom), not_integer},
                   key1: {not_integer, true},
                   key2: {not_integer, true}
                 ])
               )
             )

      assert errors == [baddomain: atom()]

      # ... unless forcing
      map = closed_map(key1: {binary(), false}, key2: {pid(), false})

      assert {type, descr, errors} = map_update(map, atom(), integer(), :force, true)
      assert equal?(type, opt_union(binary(), pid()))

      expected =
        opt_difference(
          closed_map([
            {domain_key(:atom), integer()},
            key1: {opt_union(binary(), integer()), false},
            key2: {opt_union(pid(), integer()), false}
          ]),
          open_map([
            {domain_key(:atom), not_integer},
            key1: {not_integer, true},
            key2: {not_integer, true}
          ])
        )

      assert equal?(descr, expected)
      assert errors == [baddomain: atom()]

      assert {type, descr, errors} =
               map_update(
                 closed_map(key1: {binary(), false}, key2: {pid(), false}),
                 dynamic(atom()),
                 integer(),
                 :reject,
                 true
               )

      assert equal?(type, opt_union(binary(), pid()))

      assert equal?(
               descr,
               opt_difference(
                 closed_map(
                   key1: {opt_union(binary(), integer()), false},
                   key2: {opt_union(pid(), integer()), false}
                 ),
                 open_map([
                   {domain_key(:atom), not_integer},
                   key1: {not_integer, true},
                   key2: {not_integer, true}
                 ])
               )
             )

      assert errors == []

      # A non-empty map with no binary keys reports a missing domain.
      map = closed_map(a: {integer(), false})
      refute empty?(map)

      assert map_update(map, binary(), integer(), :reject, true) ==
               {:error, [baddomain: binary()]}

      # Forcing a required none() value has no old value and no possible result,
      # but must still report the missing domain.
      assert {type, descr, errors} = map_update(map, binary(), none(), :force, true)
      assert empty?(type)
      assert empty?(descr)
      assert errors == [baddomain: binary()]
    end

    test "with mixed keys" do
      expected = opt_difference(open_map(), empty_map())

      assert {value, result, []} =
               map_update(dynamic(), opt_union(atom([:key]), binary()), integer(), :reject, true)

      assert equal?(value, dynamic())
      assert equal?(result, dynamic(expected))

      # When precise dynamic keys are given, at least one must succeed
      map = closed_map([{:key, {atom(), false}}, {domain_key(:integer), binary()}])

      assert map_update(
               map,
               dynamic(opt_union(atom([:key]), integer())),
               integer(),
               :reject,
               true
             ) ==
               {opt_union(atom(), binary()),
                opt_union(
                  closed_map([{:key, {integer(), false}}, {domain_key(:integer), binary()}]),
                  closed_map([
                    {:key, {atom(), false}},
                    {domain_key(:integer), opt_union(binary(), integer())}
                  ])
                ), []}

      # Negated keys
      assert {type, descr, errors} =
               map_update(
                 closed_map(key1: {binary(), false}, key2: {binary(), false}),
                 opt_difference(atom(), atom([:key1])),
                 integer(),
                 :reject,
                 true
               )

      assert equal?(type, binary())

      assert equal?(
               descr,
               closed_map(key1: {binary(), false}, key2: {integer(), false})
             )

      assert errors == [baddomain: atom()]

      map_with_atom_domain =
        closed_map(
          [key1: {binary(), false}, key2: {binary(), false}] ++
            [{domain_key(:atom), pid()}]
        )

      assert {type, descr, []} =
               map_update(
                 map_with_atom_domain,
                 opt_difference(atom(), atom([:key1])),
                 integer(),
                 :reject,
                 true
               )

      assert equal?(type, opt_union(binary(), pid()))

      # Some atom key other than key1 holds the new value
      not_integer = opt_negation(integer())

      assert equal?(
               descr,
               opt_difference(
                 closed_map([
                   {domain_key(:atom), opt_union(pid(), integer())},
                   key1: {binary(), false},
                   key2: {opt_union(binary(), integer()), false}
                 ]),
                 open_map([
                   {domain_key(:atom), not_integer},
                   key1: {term(), true},
                   key2: {not_integer, true}
                 ])
               )
             )

      # Missing keys
      assert map_update(
               closed_map([{:key, {atom(), false}}, {domain_key(:integer), binary()}]),
               dynamic(opt_union(atom([:other_key]), pid())),
               integer(),
               :reject,
               true
             ) == {:error, []}

      # ...unless forcing
      assert map_update(
               closed_map([{:key, {atom(), false}}, {domain_key(:integer), binary()}]),
               dynamic(opt_union(atom([:other_key]), pid())),
               integer(),
               :force,
               true
             ) ==
               {none(),
                opt_union(
                  closed_map([
                    {:key, {atom(), false}},
                    {domain_key(:integer), binary()},
                    {domain_key(:pid), integer()}
                  ]),
                  closed_map([
                    {:key, {atom(), false}},
                    {:other_key, {integer(), false}},
                    {domain_key(:integer), binary()}
                  ])
                ), []}

      # Popping dynamic keys
      non_struct_map = opt_difference(open_map(), open_map(__struct__: {atom(), false}))
      {type, descr, []} = map_update(non_struct_map, dynamic(), :delete, :force, true)
      assert type == term()
      assert equal?(descr, open_map(__struct__: {opt_negation(atom()), true}))
    end
  end

  describe "map update witnesses" do
    test "does not call a non-forced callback for an absent explicit key" do
      input =
        dynamic(
          opt_union(
            closed_map(a: {integer(), false}, tag: {atom([:left]), false}),
            closed_map(tag: {atom([:right]), false})
          )
        )

      fun = fn value, optional? ->
        refute empty?(value)
        refute optional?
        {value, false}
      end

      assert {_, _, []} = map_update_fun(input, atom([:a]), fun, :reject, true)
    end

    test "keeping absence preserves its remainder without invoking the callback" do
      input =
        dynamic(opt_union(closed_map(a: {integer(), false}), closed_map(b: {binary(), false})))

      fun = fn value, optional? ->
        refute empty?(value)
        refute optional?
        {pid(), false}
      end

      assert {_, result, []} = map_update_fun(input, atom([:a]), fun, :keep, false)

      expected =
        dynamic(opt_union(closed_map(a: {pid(), false}), closed_map(b: {binary(), false})))

      assert equal?(result, expected)

      assert {_, kept, []} = map_update(input, atom([:a]), :delete, :keep, true)
      assert {_, rejected, []} = map_update(input, atom([:a]), :delete, :reject, true)
      assert equal?(kept, dynamic(opt_union(empty_map(), closed_map(b: {binary(), false}))))
      assert equal?(rejected, dynamic(empty_map()))
    end

    test "excluded atoms are not counted as old values or successful keys" do
      key = opt_difference(atom(), atom([:a]))
      input = closed_map(a: {integer(), false}, b: {binary(), false})
      assert {value, result, _errors} = map_update(input, key, pid(), :reject, true)
      assert value == binary()
      assert equal?(result, closed_map(a: {integer(), false}, b: {pid(), false}))

      assert {:error, _} =
               map_update(closed_map(a: {integer(), false}), key, pid(), :reject, true)
    end

    test "atom-domain updates include redundant named fields" do
      input = closed_map([{domain_key(:atom), integer()}, a: {integer(), true}])
      expected = closed_map(a: {pid(), false})

      assert {:ok, put} = map_put(input, atom(), pid())
      assert subtype?(expected, put)

      assert {_, updated, []} = map_update(input, atom(), pid(), :reject, true)
      assert subtype?(expected, updated)
    end

    test "domain overwrites preserve unrelated exclusions and equivalent inputs" do
      input =
        closed_map([{domain_key(:integer), atom()}, tag: {atom([:old, :new]), false}])
        |> opt_difference(
          closed_map([{domain_key(:integer), atom()}, tag: {atom([:old]), false}])
        )

      simplified = closed_map([{domain_key(:integer), atom()}, tag: {atom([:new]), false}])
      assert equal?(input, simplified)

      assert {:ok, put} = map_put(input, integer(), pid())
      assert {:ok, simple_put} = map_put(simplified, integer(), pid())
      assert map_fetch_key(put, :tag) == {false, atom([:new])}
      assert equal?(put, simple_put)

      assert {_, update, []} = map_update(input, integer(), pid(), :reject, true)
      assert {_, simple_update, []} = map_update(simplified, integer(), pid(), :reject, true)
      assert equal?(update, simple_update)
      assert map_fetch_key(update, :tag) == {false, atom([:new])}
    end

    test "named atoms in negative leaves are protected during residual writes" do
      input =
        closed_map([{domain_key(:atom), atom([:old])}])
        |> opt_difference(closed_map(a: {atom([:old]), false}))

      partition = closed_map(a: {atom([:old]), false})
      equivalent = opt_union(opt_intersection(input, partition), opt_difference(input, partition))
      assert equal?(input, equivalent)
      key = opt_difference(atom(), atom([:a]))
      assert {:ok, left} = map_put(input, key, pid())
      assert {:ok, right} = map_put(equivalent, key, pid())
      assert equal?(left, right)
      refute subtype?(closed_map(a: {pid(), false}), left)
    end

    test "domain updates discard existence implied by several negative literals" do
      positive = closed_map([{domain_key(:binary), opt_union(atom(), pid())}])

      # Some binary key holds an atom and some binary key holds a pid
      input =
        positive
        |> opt_difference(closed_map([{domain_key(:binary), atom()}]))
        |> opt_difference(closed_map([{domain_key(:binary), pid()}]))

      # So there is still a key after popping one, but this is not tracked
      assert {_, result, []} = map_update(input, binary(), :delete, :reject, true)
      assert equal?(result, positive)

      # Updating other domains keeps them
      assert {:ok, result} = map_put(input, integer(), pid())

      assert equal?(
               result,
               closed_map([
                 {domain_key(:binary), opt_union(atom(), pid())},
                 {domain_key(:integer), pid()}
               ])
               |> opt_difference(
                 closed_map([{domain_key(:binary), atom()}, {domain_key(:integer), pid()}])
               )
               |> opt_difference(
                 closed_map([{domain_key(:binary), pid()}, {domain_key(:integer), pid()}])
               )
             )
    end

    test "domain updates keeping absent keys preserve non-empty maps" do
      input =
        closed_map([
          {domain_key(:atom), atom([:x])},
          {domain_key(:integer), atom([:x])},
          {domain_key(:binary), atom([:x])},
          a: {atom([:x]), true}
        ])

      non_empty = opt_difference(input, empty_map())

      for key <- [
            integer(),
            opt_union(integer(), binary()),
            atom(),
            opt_difference(atom(), atom([:a])),
            opt_union(atom(), integer())
          ] do
        assert {_, result, []} = map_update(input, key, atom([:y]), :keep, true)
        assert subtype?(empty_map(), result)

        assert {_, result, []} = map_update(non_empty, key, atom([:y]), :keep, true)
        refute subtype?(empty_map(), result)
        assert subtype?(non_empty, result)
      end
    end

    test "domain updates keeping absent keys are monotone on keys" do
      input =
        opt_union(
          closed_map(a: {integer(), false}),
          opt_difference(closed_map([{domain_key(:integer), integer()}]), empty_map())
        )

      small_key = opt_union(opt_difference(atom(), atom([:a])), integer())
      assert {_, small, _} = map_update(input, small_key, binary(), :keep, true)
      assert {_, large, _} = map_update(input, term(), binary(), :keep, true)
      assert subtype?(small, large)
      refute subtype?(empty_map(), small)

      # No atom key is present, so only integer keys are updated
      assert {_, integer, _} = map_update(input, integer(), binary(), :keep, true)
      assert equal?(small, integer)

      # Deleting keys may give empty maps
      for key <- [small_key, term()] do
        assert {_, deleted, _} = map_update(input, key, :delete, :keep, true)
        assert subtype?(empty_map(), deleted)
      end
    end
  end

  describe "map domain updates with negated BDDs" do
    test "map_put and map_update with a negated closed leaf" do
      type = opt_difference(open_map(), empty_map())
      target = closed_map(a: {atom([:x]), false})

      for {type, target} <- [{type, target}, {dynamic(type), dynamic(target)}] do
        assert {:ok, put} = map_put(type, atom(), atom([:x]))
        assert {_, update, []} = map_update(type, atom(), atom([:x]), :reject, true)
        assert subtype?(target, put)
        assert subtype?(target, update)
      end
    end

    test "map_put with a negated domain or empty map" do
      only_y = closed_map([{domain_key(:integer), atom([:y])}])
      target = opt_difference(only_y, empty_map())

      for type <- [
            opt_difference(open_map([{domain_key(:integer), atom()}]), only_y),
            opt_difference(closed_map([{domain_key(:integer), atom([:z])}]), empty_map())
          ] do
        assert {:ok, result} = map_put(type, integer(), atom([:y]))
        refute empty?(opt_intersection(result, target))
      end
    end

    test "map_put_key and map_update with a negation without key" do
      type = opt_difference(open_map(b: {atom(), false}), open_map(a: {integer(), false}))
      target = opt_difference(open_map(b: {binary(), false}), open_map(a: {integer(), false}))

      assert {:ok, put} = map_put_key(type, :b, binary())
      assert equal?(put, target)

      for mode <- [:keep, :reject, :force] do
        assert {_, update, []} = map_update(type, atom([:b]), binary(), mode, true)
        assert equal?(update, target)
      end
    end

    test "map_put_key and map_update with only negations" do
      # bare_difference keeps the line without a positive map
      type = bare_difference(open_map(), open_map(c: {tuple([atom([:b])]), true}))
      value = tuple([term()])

      put_a =
        opt_difference(
          open_map(a: {value, false}),
          open_map(a: {value, false}, c: {tuple([atom([:b])]), true})
        )

      put_c = open_map(c: {value, false})
      keep_a = opt_intersection(type, open_map(a: {none(), true}))

      assert {:ok, put} = map_put_key(type, :a, value)
      assert equal?(put, put_a)

      assert {_, update, []} = map_update(type, atom([:a, :c]), value, :force, true)
      assert equal?(update, opt_union(put_a, put_c))

      assert {_, update, [badkey: :a]} = map_update(type, atom([:a, :c]), value, :keep, true)
      assert equal?(update, opt_union(opt_union(put_a, put_c), keep_a))
    end

    test "map_put and map_update with atom keys and negations on named keys" do
      type = open_map(a: {none(), true})
      cover = opt_union(type, closed_map([{domain_key(:atom), term()}]))

      # The same type with a line where `a` is only unset because of a negative
      negated = opt_intersection(cover, opt_negation(opt_difference(cover, type)))
      assert equal?(type, negated)

      assert {:ok, put} = map_put(type, atom(), atom([:new]))
      assert {:ok, negated_put} = map_put(negated, atom(), atom([:new]))
      assert equal?(put, negated_put)

      assert {_, delete, []} = map_update(type, atom(), :delete, :keep, true)
      assert {_, negated_delete, []} = map_update(negated, atom(), :delete, :keep, true)
      assert equal?(delete, negated_delete)
      refute subtype?(closed_map(a: {atom([:old]), false}), negated_delete)
    end

    test "map_put with atom keys and negations relating named keys" do
      xy = atom([:x, :y])

      # The same type with negations relating `a` and `b`, and as a union
      negated =
        open_map(a: {xy, false}, b: {xy, false})
        |> opt_difference(open_map(a: {atom([:x]), false}, b: {atom([:x]), false}))
        |> opt_difference(open_map(a: {atom([:y]), false}, b: {atom([:y]), false}))

      union =
        opt_union(
          open_map(a: {atom([:x]), false}, b: {atom([:y]), false}),
          open_map(a: {atom([:y]), false}, b: {atom([:x]), false})
        )

      assert equal?(negated, union)

      for key <- [atom(), opt_difference(atom(), atom([:c]))] do
        assert {:ok, negated_put} = map_put(negated, key, binary())
        assert {:ok, union_put} = map_put(union, key, binary())
        assert equal?(negated_put, union_put)
      end

      # Keys outside of the key type keep their values
      negated =
        open_map(a: {xy, false}, b: {xy, false})
        |> opt_difference(open_map(a: {atom([:x]), false}, b: {atom([:x]), false}))
        |> opt_difference(open_map(a: {atom([:y]), false}, b: {atom([:x]), false}))

      assert {:ok, put} = map_put(negated, opt_difference(atom(), atom([:b])), binary())
      assert map_get(put, atom([:b])) == {:ok, atom([:y])}
    end

    test "map_put with atom and other keys updates them separately" do
      type =
        opt_union(
          closed_map([{domain_key(:integer), atom([:a])}, x: {integer(), false}]),
          closed_map([{domain_key(:integer), atom([:b])}, y: {binary(), false}])
        )

      # The integer domain keeps its relation to the named keys
      assert {:ok, integer_put} = map_put(type, integer(), pid())
      assert {:ok, put} = map_put(type, opt_union(atom(), integer()), pid())
      assert subtype?(integer_put, put)

      refute subtype?(
               closed_map([
                 {domain_key(:integer), opt_union(atom([:a]), pid())},
                 y: {binary(), false}
               ]),
               put
             )
    end

    test "map_put with atom keys puts the value in some key" do
      assert {:ok, put} = map_put(open_map(), atom(), binary())
      assert subtype?(closed_map(a: {binary(), false}), put)
      refute subtype?(closed_map(a: {integer(), false}), put)
      refute subtype?(empty_map(), put)
    end
  end

  describe "map_put" do
    test "with static atom keys" do
      # with a domain key produces non-empty maps"
      assert {:ok, result} = map_put(empty_map(), integer(), integer())
      assert subtype?(result, opt_difference(open_map(), empty_map()))

      assert map_put(open_map(key: {binary(), false}), atom([:key]), integer()) ==
               {:ok, open_map(key: {integer(), false})}

      assert map_put(dynamic(open_map(key: {binary(), false})), atom([:key]), integer()) ==
               {:ok, dynamic(open_map(key: {integer(), false}))}

      # Optional does not fail on put keys
      assert map_put(open_map(key: {atom([:value]), true}), atom([:key]), integer()) ==
               {:ok, open_map(key: {integer(), false})}

      # But optional does not fail for dynamic ones
      assert map_put(dynamic(open_map(key: {atom([:value]), true})), atom([:key]), integer()) ==
               {:ok, dynamic(open_map(key: {integer(), false}))}

      assert map_put(dynamic(), atom([:key]), integer()) ==
               {:ok, dynamic(open_map(key: {integer(), false}))}

      # Empty value does not fail for put
      assert map_put(closed_map(key: {none(), true}), atom([:key]), integer()) ==
               {:ok, closed_map(key: {integer(), false})}

      # When putting multiple keys, we don't know which one will be set
      assert map_put(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               atom([:key1, :key2]),
               integer()
             ) ==
               {:ok,
                opt_union(
                  open_map(key1: {atom(), false}, key2: {integer(), false}),
                  open_map(key1: {integer(), false}, key2: {binary(), false})
                )}

      # When putting multiple keys, set even missing keys
      assert map_put(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               atom([:key1, :key3]),
               integer()
             ) ==
               {:ok,
                opt_union(
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  ),
                  open_map(key1: {integer(), false}, key2: {binary(), false})
                )}

      assert map_put(dynamic(open_map()), atom([:key1, :key2]), integer()) ==
               {:ok,
                dynamic(
                  opt_union(
                    open_map(key1: {integer(), false}),
                    open_map(key2: {integer(), false})
                  )
                )}
    end

    test "with dynamic/term as key-value" do
      map = closed_map(key: {atom([:value]), false})

      # The result does not depend on how term() is written
      assert {:ok, expected} = map_put(map, unfold(term()), unfold(term()))
      assert {:ok, result} = map_put(map, term(), term())
      assert equal?(result, expected)

      # The existing key is either updated or kept
      assert subtype?(expected, open_map(key: {term(), false}))

      for {map, key, value, expected} <- [
            {map, dynamic(), dynamic(), dynamic(expected)},
            {map, dynamic(), term(), expected},
            {map, term(), dynamic(), dynamic(expected)},
            {dynamic(map), term(), term(), dynamic(expected)}
          ] do
        assert {:ok, result} = map_put(map, key, value)
        assert equal?(result, expected)
      end
    end

    test "with keys in any domain update all domains at once" do
      domains = [
        :atom,
        :binary,
        :bitstring_no_binary,
        :float,
        :fun,
        :integer,
        :list,
        :map,
        :pid,
        :port,
        :reference,
        :tuple
      ]

      map = closed_map(a: {integer(), false})
      assert {:ok, result} = map_put(map, term(), atom([:y]))

      expected =
        closed_map(
          for(domain <- domains, do: {[domain], atom([:y])}) ++
            [a: {opt_union(atom([:y]), integer()), false}]
        )

      assert equal?(result, expected)

      # Results do not grow on chained puts
      values = [atom([:y]), binary(), pid()]
      put_all = fn map -> Enum.reduce(values, map, &elem(map_put(&2, term(), &1), 1)) end
      once = put_all.(map)
      assert equal?(put_all.(once), once)

      # Smaller keys give smaller results
      map = closed_map([{domain_key(:integer), atom([:x])}])
      assert {:ok, small} = map_put(map, opt_union(atom(), integer()), atom([:y]))
      assert {:ok, large} = map_put(map, term(), atom([:y]))
      assert subtype?(small, large)
    end

    test "with term key can update an explicit atom key" do
      map = closed_map(a: {integer(), false})

      assert {:ok, result} = map_put(map, term(), binary())
      assert {:ok, expected} = map_put(map, unfold(term()), binary())
      assert equal?(result, expected)
      assert subtype?(closed_map(a: {binary(), false}), result)
      assert subtype?(closed_map(a: {integer(), false}, b: {binary(), false}), result)
    end

    test "with dynamic atom keys" do
      assert map_put(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key1, :key3])),
               integer()
             ) ==
               {:ok,
                opt_union(
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  ),
                  open_map(key1: {integer(), false}, key2: {binary(), false})
                )}

      assert map_put(
               open_map(key1: {atom(), false}, key2: {binary(), false}),
               dynamic(atom([:key3, :key4])),
               integer()
             ) ==
               {:ok,
                opt_union(
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key3: {integer(), false}
                  ),
                  open_map(
                    key1: {atom(), false},
                    key2: {binary(), false},
                    key4: {integer(), false}
                  )
                )}
    end

    test "with gradual keys of negated atoms" do
      key = opt_union(bare_difference(atom(), atom([:c])), dynamic(atom()))

      {:ok, result} = map_put(empty_map(), key, integer())
      assert subtype?(closed_map(c: {integer(), false}), upper_bound(result))

      {_, result, _} = map_update(closed_map(c: {atom(), false}), key, integer(), :force, true)

      assert equal?(
               map_get(result, atom([:c])) |> elem(1),
               opt_union(atom(), integer())
             )
    end

    test "with domain keys" do
      fields = [
        {domain_key(:integer), binary()},
        {domain_key(:pid), binary()},
        {domain_key(:port), binary()}
      ]

      map = closed_map(fields)

      integer_result =
        closed_map([
          {domain_key(:integer), opt_union(integer(), binary())},
          {domain_key(:pid), binary()},
          {domain_key(:port), binary()}
        ])
        |> opt_difference(empty_map())

      # Keys in several domains update all of them at once
      pid_integer_result =
        closed_map([
          {domain_key(:integer), opt_union(integer(), binary())},
          {domain_key(:pid), opt_union(integer(), binary())},
          {domain_key(:port), binary()}
        ])
        |> opt_difference(empty_map())

      reference_binary_result =
        closed_map([
          {domain_key(:binary), integer()},
          {domain_key(:reference), integer()} | fields
        ])
        |> opt_difference(empty_map())

      pid_reference_result =
        closed_map([
          {domain_key(:integer), binary()},
          {domain_key(:pid), opt_union(integer(), binary())},
          {domain_key(:port), binary()},
          {domain_key(:reference), integer()}
        ])
        |> opt_difference(empty_map())

      pid_reference_integer_result =
        closed_map([
          {domain_key(:integer), opt_union(integer(), binary())},
          {domain_key(:pid), opt_union(integer(), binary())},
          {domain_key(:port), binary()},
          {domain_key(:reference), integer()}
        ])
        |> opt_difference(empty_map())

      assert map_put(map, integer(), integer()) == {:ok, integer_result}

      assert map_put(map, opt_union(pid(), integer()), integer()) ==
               {:ok, pid_integer_result}

      assert map_put(map, opt_union(pid(), reference()), integer()) ==
               {:ok, pid_reference_result}

      assert map_put(map, opt_union(pid(), dynamic(opt_union(reference(), integer()))), integer()) ==
               {:ok, pid_reference_integer_result}

      assert map_put(map, dynamic(opt_union(reference(), binary())), integer()) ==
               {:ok, reference_binary_result}

      # Putting dynamic atom over record keys
      record_map = closed_map(key1: {binary(), false}, key2: {binary(), false})

      assert {:ok, result} = map_put(record_map, atom(), integer())

      # Keys that may be any atom update all named keys at once,
      # and some of them holds the new value
      not_integer = opt_negation(integer())

      expected =
        opt_difference(
          closed_map([
            {domain_key(:atom), integer()},
            key1: {opt_union(binary(), integer()), false},
            key2: {opt_union(binary(), integer()), false}
          ]),
          open_map([
            {domain_key(:atom), not_integer},
            key1: {not_integer, true},
            key2: {not_integer, true}
          ])
        )

      assert equal?(result, expected)
    end

    test "with mixed keys" do
      expected = opt_difference(open_map(), empty_map())

      assert {:ok, result} = map_put(dynamic(), opt_union(atom([:key]), binary()), integer())
      assert equal?(result, dynamic(expected))

      # When precise dynamic keys are given, at least one must succeed
      map = closed_map([{:key, {atom(), false}}, {domain_key(:integer), binary()}])

      assert map_put(
               map,
               dynamic(opt_union(atom([:key]), integer())),
               integer()
             ) ==
               {:ok,
                opt_union(
                  closed_map([{:key, {integer(), false}}, {domain_key(:integer), binary()}]),
                  closed_map([
                    {:key, {atom(), false}},
                    {domain_key(:integer), opt_union(binary(), integer())}
                  ])
                )}

      assert map_put(
               map,
               dynamic(opt_union(atom([:other_key]), pid())),
               integer()
             ) ==
               {:ok,
                opt_union(
                  closed_map([
                    {:key, {atom(), false}},
                    {:other_key, {integer(), false}},
                    {domain_key(:integer), binary()}
                  ]),
                  closed_map([
                    {:key, {atom(), false}},
                    {domain_key(:integer), binary()},
                    {domain_key(:pid), integer()}
                  ])
                )}

      # Negated keys
      record_map = closed_map(key1: {binary(), false}, key2: {binary(), false})

      assert {:ok, result} =
               map_put(record_map, opt_difference(atom(), atom([:key1])), integer())

      # Some atom key other than key1 holds the new value
      not_integer = opt_negation(integer())

      expected =
        opt_difference(
          closed_map([
            {domain_key(:atom), integer()},
            key1: {binary(), false},
            key2: {opt_union(binary(), integer()), false}
          ]),
          open_map([
            {domain_key(:atom), not_integer},
            key1: {term(), true},
            key2: {not_integer, true}
          ])
        )

      assert equal?(result, expected)

      map_with_atom_domain =
        closed_map(
          [key1: {binary(), false}, key2: {binary(), false}] ++
            [{domain_key(:atom), pid()}]
        )

      assert {:ok, result} =
               map_put(map_with_atom_domain, opt_difference(atom(), atom([:key1])), integer())

      expected =
        opt_difference(
          closed_map([
            {domain_key(:atom), opt_union(integer(), pid())},
            key1: {binary(), false},
            key2: {opt_union(binary(), integer()), false}
          ]),
          open_map([
            {domain_key(:atom), not_integer},
            key1: {term(), true},
            key2: {not_integer, true}
          ])
        )

      assert equal?(result, expected)
    end

    # Times out without proper map_put
    test "with projected negative maps" do
      map = projected_negative_map(100)

      assert map_put(map, atom([:k]), binary()) ==
               {:ok, open_map(k: {binary(), false}, x: {term(), false})}

      for {module, name} <- [{Map, :replace}, {Map, :replace!}, {Map, :put_new}, {:maps, :update}] do
        args =
          if module == Map, do: [map, atom([:k]), binary()], else: [atom([:k]), binary(), map]

        assert {result, _context} =
                 Module.Types.Apply.remote_apply(
                   nil,
                   module,
                   name,
                   args,
                   {{:., [], [module, name]}, [], []},
                   %{mode: :static},
                   %{}
                 )

        expected =
          if name == :put_new, do: map, else: open_map(k: {binary(), false}, x: {term(), false})

        assert equal?(result, expected)
      end

      map =
        opt_difference(
          open_map(k: {integer(), false}, x: {term(), false}),
          open_map(k: {integer(), false}, a: {integer(), false})
        )

      {:ok, type} = map_put(map, atom([:k]), binary())

      assert equal?(
               type,
               opt_difference(
                 open_map(k: {binary(), false}, x: {term(), false}),
                 open_map(k: {binary(), false}, a: {integer(), false})
               )
             )
    end

    test "with projected negative maps and no popped value projection" do
      # map_put/3 passes nil as the popped value accumulator because it only needs the map side.
      map =
        projected_negative_map(100)
        |> opt_difference(open_map(k: {atom(), false}, x: {term(), false}))

      assert map_put(map, atom([:k]), binary()) ==
               {:ok, open_map(k: {binary(), false}, x: {term(), false})}
    end

    test "is consistent across equivalent representations" do
      a =
        closed_map(
          a:
            {opt_negation(
               open_map([
                 {domain_key(:port), float()},
                 {:a,
                  {closed_map([
                     {domain_key(:reference), boolean()},
                     b: {boolean(), false},
                     a: {boolean(), false}
                   ]), false}},
                 b: {opt_difference(fun(1), tuple()), false}
               ])
             ), false}
        )

      knife = closed_map([{domain_key(:map), opt_negation(open_tuple([fun(1)]))}])
      a2 = opt_union(opt_intersection(a, knife), opt_difference(a, knife))
      assert equal?(a, a2)

      assert {:ok, r1} = map_put(a, atom(), knife)
      assert {:ok, r2} = map_put(a2, atom(), knife)
      assert equal?(r1, r2)
    end

    test "is consistent across representations of an empty type" do
      # An empty map component that survives syntactically (open_map(c: none())
      # is a non-normalized empty, equal to none()) must report :badmap like
      # none(), not {:ok, <inhabited>}.
      a2 = open_map(c: {none(), false})
      assert equal?(none(), a2)
      assert map_put(none(), atom([:a]), integer()) == :badmap
      assert map_put(a2, atom([:a]), integer()) == :badmap
    end
  end

  describe "map operations with empty record lines" do
    test "map_update ignores an empty static component beside a required key" do
      canonical = closed_map(b: {term(), false})
      polluted = opt_union(canonical, closed_map(a: {none(), false}))

      assert equal?(polluted, canonical)

      assert map_update(canonical, atom([:b]), atom([:x]), :reject, true) ==
               {term(), closed_map(b: {atom([:x]), false}), []}

      assert map_update(polluted, atom([:b]), atom([:x]), :reject, true) ==
               map_update(canonical, atom([:b]), atom([:x]), :reject, true)
    end

    test "an empty open component does not provide a missing key domain" do
      polluted = opt_union(empty_map(), open_map(a: {none(), false}))

      assert equal?(polluted, empty_map())

      assert map_update(empty_map(), integer(), atom([:x]), :reject, true) ==
               {:error, [baddomain: integer()]}

      assert map_update(polluted, integer(), atom([:x]), :reject, true) ==
               map_update(empty_map(), integer(), atom([:x]), :reject, true)
    end

    test "map_update ignores an empty static component beside a gradual map" do
      canonical = dynamic(open_map(key: {binary(), false}))
      polluted = opt_union(canonical, closed_map(a: {none(), false}))

      assert map_update(polluted, atom([:key]), integer(), :reject, true) ==
               map_update(canonical, atom([:key]), integer(), :reject, true)
    end

    test "map operations reject an empty map component" do
      empty_map_component = closed_map(a: {none(), false})
      gradual_empty_map_component = dynamic(empty_map_component)

      assert empty?(empty_map_component)
      assert empty?(closed_map(a: {empty_map_component, false}))

      excluded_maps =
        opt_union(
          closed_map(y: {integer(), false}),
          closed_map(z: {integer(), false})
        )

      negative_map = opt_difference(open_map(), excluded_maps)
      assert {:ok, empty_put} = map_put(negative_map, atom([:a]), none())
      assert empty?(empty_put)

      assert equal?(empty_map_component, none())
      assert map_get(empty_map_component, atom([:a])) == map_get(none(), atom([:a]))
      assert map_get(gradual_empty_map_component, atom([:a])) == :badmap

      assert map_put(empty_map_component, atom([:a]), atom([:x])) == :badmap
      assert map_put(none(), atom([:a]), atom([:x])) == :badmap
      assert map_update(empty_map_component, atom([:a]), atom([:x]), :reject, true) == :badmap
      assert map_update(none(), atom([:a]), atom([:x]), :reject, true) == :badmap

      assert map_update(gradual_empty_map_component, atom([:a]), atom([:x]), :reject, true) ==
               :badmap

      assert map_fetch_key(empty_map_component, :a) == :badmap
      assert map_fetch_key(gradual_empty_map_component, :a) == :badmap
      assert map_fetch_key(none(), :a) == :badmap

      # map_put
      assert map_put(empty_map_component, atom(), dynamic()) == :badmap
      assert map_put(dynamic(empty_map_component), atom(), dynamic()) == :badmap
      assert map_put(none(), atom(), dynamic()) == :badmap
      assert map_put(none(), term(), term()) == :badmap
    end

    test "map_put rejects an empty open component with static or gradual values" do
      empty = open_map(a: {none(), false})
      assert equal?(empty, none())

      for value <- [integer(), dynamic()] do
        assert map_put(none(), atom(), value) == :badmap
        assert map_put(empty, atom(), value) == :badmap
      end
    end

    test "map_put and map_update with gradual values on types that may not be maps" do
      all = opt_union(opt_negation(open_map()), open_map())
      assert equal?(all, term())

      for map <- [opt_union(integer(), open_map()), term(), all],
          value <- [atom(), dynamic()] do
        assert map_put(map, atom([:a]), value) == :badmap
        assert map_update(map, atom([:a]), value, :force, true) == :badmap
      end

      # A gradual map type remains accepted
      map = opt_union(dynamic(integer()), open_map())
      assert {:ok, _} = map_put(map, atom([:a]), dynamic())
    end
  end

  describe "disjoint" do
    test "map" do
      refute disjoint?(open_map(), open_map(a: {integer(), false}))
    end

    test "map unions and negations" do
      a_int = open_map(a: {integer(), false})
      a_atom = open_map(a: {atom(), false})
      b_int = open_map(b: {integer(), false})
      struct = closed_map(__struct__: {atom([Foo]), false}, a: {term(), false})

      types = [
        a_int,
        a_atom,
        b_int,
        struct,
        bare_union(a_int, b_int),
        bare_union(a_atom, struct),
        bare_difference(open_map(), a_int),
        bare_difference(bare_union(a_int, b_int), a_atom),
        bare_difference(struct, a_int),
        # Nested maps are checked when computing field disjointness
        open_map(c: {bare_union(a_int, b_int), false}),
        open_map(c: {bare_difference(open_map(), a_int), false}),
        closed_map(c: {bare_union(a_atom, struct), false})
      ]

      for left <- types, right <- types do
        assert disjoint?(left, right) == empty?(bare_intersection(left, right)),
               "expected disjoint?(#{to_quoted_string(left)}, #{to_quoted_string(right)}) " <>
                 "to match emptiness of their intersection"
      end

      assert disjoint?(a_int, a_atom)
      assert disjoint?(struct, b_int)
      assert disjoint?(bare_union(struct, a_atom), bare_difference(b_int, a_atom))
      refute disjoint?(bare_union(a_int, struct), a_atom)
      refute disjoint?(bare_union(a_int, b_int), a_atom)
      assert disjoint?(bare_difference(bare_union(a_int, b_int), b_int), a_atom)
    end

    test "tuple unions and negations" do
      int_atom = tuple([integer(), atom()])
      atom_int = tuple([atom(), integer()])
      open_int = open_tuple([integer()])
      open_atom = open_tuple([atom()])

      types = [
        int_atom,
        atom_int,
        open_int,
        open_atom,
        bare_union(int_atom, atom_int),
        bare_difference(open_int, int_atom),
        bare_difference(bare_union(open_int, open_atom), atom_int),
        tuple([bare_union(int_atom, open_atom)]),
        tuple([bare_difference(open_int, int_atom)])
      ]

      for left <- types, right <- types do
        assert disjoint?(left, right) == empty?(bare_intersection(left, right)),
               "expected disjoint?(#{to_quoted_string(left)}, #{to_quoted_string(right)}) " <>
                 "to match emptiness of their intersection"
      end

      assert disjoint?(int_atom, atom_int)
      assert disjoint?(bare_difference(open_int, int_atom), int_atom)
      refute disjoint?(bare_difference(open_int, int_atom), open_int)
    end

    test "list unions and negations" do
      ints = non_empty_list(integer())
      atoms = non_empty_list(atom())
      improper = non_empty_list(integer(), atom())

      types = [
        ints,
        atoms,
        improper,
        list(term()),
        bare_union(ints, atoms),
        bare_union(ints, improper),
        bare_difference(non_empty_list(term()), ints),
        bare_difference(bare_union(ints, improper), ints),
        non_empty_list(bare_union(ints, atoms)),
        non_empty_list(bare_difference(non_empty_list(term()), ints))
      ]

      for left <- types, right <- types do
        assert disjoint?(left, right) == empty?(bare_intersection(left, right)),
               "expected disjoint?(#{to_quoted_string(left)}, #{to_quoted_string(right)}) " <>
                 "to match emptiness of their intersection"
      end

      assert disjoint?(bare_difference(bare_union(ints, improper), ints), ints)
      refute disjoint?(bare_difference(non_empty_list(term()), ints), atoms)
    end
  end

  describe "to_quoted" do
    test "none" do
      assert none() |> to_quoted_string() == "none()"
      assert dynamic(none()) |> to_quoted_string() == "none()"
    end

    test "bitmap" do
      assert opt_union(pid(), bitstring()) |> to_quoted_string() ==
               "bitstring() or pid()"

      assert opt_union(integer(), opt_union(float(), binary())) |> to_quoted_string() ==
               "binary() or float() or integer()"

      assert opt_difference(bitstring(), binary()) |> opt_union(integer()) |> to_quoted_string() ==
               "(bitstring() and not binary()) or integer()"
    end

    test "bitmap (negation)" do
      assert opt_union(pid(), bitstring()) |> opt_negation() |> to_quoted_string() ==
               "not bitstring() and not pid()"

      assert opt_difference(bitstring(), binary())
             |> opt_union(integer())
             |> opt_negation()
             |> to_quoted_string() ==
               "not (bitstring() and not binary()) and not integer()"
    end

    test "atom" do
      assert atom() |> to_quoted_string() == "atom()"
      assert atom([:a]) |> to_quoted_string() == ":a"
      assert atom([:a, :b]) |> to_quoted_string() == ":a or :b"
      assert opt_difference(atom(), atom([:a])) |> to_quoted_string() == "atom() and not :a"

      assert opt_difference(atom(), atom([:a, :b])) |> to_quoted_string() ==
               "atom() and not (:a or :b)"

      assert opt_difference(atom(), atom([true, false, :a])) |> to_quoted_string() ==
               "atom() and not (:a or boolean())"

      assert atom([Elixir]) |> to_quoted_string() == "Elixir"
      assert atom([Foo.Bar]) |> to_quoted_string() == "Foo.Bar"
    end

    test "boolean" do
      assert boolean() |> to_quoted_string() == "boolean()"
      assert atom([true, false, :a]) |> to_quoted_string() == ":a or boolean()"
      assert atom([true, :a]) |> to_quoted_string() == ":a or true"
      assert opt_difference(atom(), boolean()) |> to_quoted_string() == "atom() and not boolean()"
    end

    test "atom/boolean (negation)" do
      assert atom() |> opt_negation() |> to_quoted_string() == "not atom()"
      assert atom([:a, :b]) |> opt_negation() |> to_quoted_string() == "not :a and not :b"
      assert boolean() |> opt_negation() |> to_quoted_string() == "not boolean()"

      assert atom([true, false, :a]) |> opt_negation() |> to_quoted_string() ==
               "not :a and not boolean()"
    end

    test "dynamic" do
      assert dynamic() |> to_quoted_string() == "dynamic()"

      assert opt_intersection(atom(), dynamic()) |> to_quoted_string() == "dynamic(atom())"

      assert dynamic(opt_union(atom(), integer())) |> opt_union(integer()) |> to_quoted_string() ==
               "dynamic(atom()) or integer()"

      assert opt_intersection(binary(), dynamic()) |> to_quoted_string() ==
               "binary()"

      assert opt_intersection(bitstring(), dynamic()) |> to_quoted_string() ==
               "dynamic(bitstring())"

      assert opt_intersection(bitstring_no_binary(), dynamic()) |> to_quoted_string() ==
               "bitstring() and not binary()"

      assert opt_intersection(opt_union(binary(), pid()), dynamic()) |> to_quoted_string() ==
               "dynamic(binary() or pid())"

      assert opt_union(atom([:foo, :bar]), dynamic()) |> to_quoted_string() ==
               "dynamic() or :bar or :foo"

      assert opt_intersection(dynamic(), closed_map(a: {integer(), false})) |> to_quoted_string() ==
               "dynamic(%{a: integer()})"
    end

    test "dynamic (negation)" do
      assert dynamic(opt_negation(integer())) |> to_quoted_string() == "dynamic(not integer())"
      assert opt_negation(dynamic(none())) == term()

      assert opt_negation(dynamic(integer())) |> to_quoted_string() ==
               "dynamic() or not integer()"

      assert opt_union(atom(), dynamic(integer())) |> opt_negation() |> to_quoted_string() ==
               "dynamic(not atom()) or (not atom() and not integer())"

      assert dynamic(opt_union(atom(), integer()))
             |> opt_negation()
             |> opt_union(integer())
             |> to_quoted_string() ==
               "dynamic() or not atom()"
    end

    test "list" do
      assert non_empty_list(none()) |> to_quoted_string() == "none()"
      assert list(term()) |> to_quoted_string() == "list(term())"
      assert list(integer()) |> to_quoted_string() == "list(integer())"

      assert list(term()) |> opt_difference(empty_list()) |> to_quoted_string() ==
               "non_empty_list(term())"

      assert list(term()) |> opt_difference(list(integer())) |> to_quoted_string() ==
               "non_empty_list(term()) and not non_empty_list(integer())"

      assert opt_difference(list(term()), non_empty_list(integer())) |> to_quoted_string() ==
               "list(term()) and not non_empty_list(integer())"

      assert list(term())
             |> opt_difference(list(integer()))
             |> opt_difference(list(atom()))
             |> to_quoted_string() ==
               "non_empty_list(term()) and not non_empty_list(atom()) and not non_empty_list(integer())"

      assert list(term(), integer()) |> to_quoted_string() ==
               "empty_list() or non_empty_list(term(), integer())"

      assert opt_difference(list(term(), atom()), list(term(), boolean())) |> to_quoted_string() ==
               "non_empty_list(term(), atom() and not boolean())"

      assert list(term(), term()) |> to_quoted_string() ==
               "empty_list() or non_empty_list(term(), term())"

      # The last type cannot be printed as term() unless the list type is also term(),
      # as lists in the last type are folded into the list type
      not_non_empty_list = opt_negation(non_empty_list(term(), term()))

      assert non_empty_list(term(), not_non_empty_list) |> to_quoted_string() ==
               "non_empty_list(term(), term())"

      assert non_empty_list(integer(), not_non_empty_list) |> to_quoted_string() ==
               "non_empty_list(integer(), not non_empty_list(term(), term()))"

      assert non_empty_list(integer(), opt_union(atom(), empty_list())) |> to_quoted_string() ==
               "non_empty_list(integer(), atom() or empty_list())"

      # Subtracting proper lists leaves exactly the non-empty improper lists.
      assert opt_difference(non_empty_list(term(), term()), non_empty_list(term()))
             |> to_quoted_string() ==
               "non_empty_list(term(), term()) and not non_empty_list(term())"

      # Test normalization

      # Remove duplicates
      assert opt_union(list(integer()), list(integer())) |> to_quoted_string() ==
               "list(integer())"

      # Merge subtypes
      assert opt_union(list(float(), pid()), list(number(), pid())) |> to_quoted_string() ==
               "empty_list() or non_empty_list(float() or integer(), pid())"

      # Merge last element types
      assert opt_union(list(atom([:ok]), integer()), list(atom([:ok]), float()))
             |> to_quoted_string() ==
               "empty_list() or non_empty_list(:ok, float() or integer())"

      assert opt_union(dynamic(list(integer(), float())), dynamic(list(integer(), pid())))
             |> to_quoted_string() ==
               "dynamic(empty_list() or non_empty_list(integer(), float() or pid()))"

      list_with_tail =
        non_empty_list(atom(), opt_union(integer(), empty_list()))
        |> opt_difference(non_empty_list(atom([:ok]), integer()))
        |> opt_difference(non_empty_list(atom(), integer()))

      # Check that simplifications occur.
      assert to_quoted_string(list_with_tail) == "non_empty_list(atom())"
    end

    test "list unions with branch exclusions" do
      assert list(atom([:a, :b, :c]))
             |> opt_difference(bare_intersection(list(atom([:a, :b])), list(atom([:b, :d]))))
             |> opt_union(bare_intersection(list(atom([:b, :d])), list(atom([:b, :c, :d]))))
             |> to_quoted_string() ==
               """
               (list(:a or :b) and not non_empty_list(:b or :d)) or
                 (list(:a or :b or :c) and not non_empty_list(:a or :b)) or list(:b or :d)\
               """
    end

    test "list (negation)" do
      assert list(term()) |> opt_negation() |> to_quoted_string() == "not list(term())"
      assert list(opt_negation(integer())) |> to_quoted_string() == "list(not integer())"

      assert list(term()) |> opt_difference(empty_list()) |> opt_negation() |> to_quoted_string() ==
               "not non_empty_list(term())"

      assert non_empty_list(integer(), integer()) |> opt_negation() |> to_quoted_string() ==
               "not non_empty_list(integer(), integer())"
    end

    test "tuple" do
      assert tuple([integer(), atom()]) |> to_quoted_string() == "{integer(), atom()}"

      assert tuple([integer(), dynamic(atom())]) |> to_quoted_string() ==
               "dynamic({integer(), atom()})"

      assert open_tuple([integer(), atom()]) |> to_quoted_string() == "{integer(), atom(), ...}"

      assert opt_union(tuple([integer(), atom()]), open_tuple([atom()])) |> to_quoted_string() ==
               "{atom(), ...} or {integer(), atom()}"

      assert opt_difference(tuple([integer(), atom()]), open_tuple([atom()]))
             |> to_quoted_string() ==
               "{integer(), atom()}"

      assert tuple([closed_map(a: {integer(), false}), open_map()]) |> to_quoted_string() ==
               "{%{a: integer()}, map()}"

      assert opt_union(tuple([integer(), atom()]), tuple([integer(), atom()]))
             |> to_quoted_string() ==
               "{integer(), atom()}"

      assert opt_union(tuple([integer(), atom()]), tuple([float(), atom()])) |> to_quoted_string() ==
               "{float() or integer(), atom()}"

      assert opt_union(tuple([integer(), atom()]), tuple([float(), atom()]))
             |> opt_union(tuple([pid(), pid(), port()]))
             |> opt_union(tuple([pid(), pid(), atom()]))
             |> to_quoted_string() ==
               "{float() or integer(), atom()} or {pid(), pid(), atom() or port()}"

      assert opt_union(open_tuple([integer()]), open_tuple([float()])) |> to_quoted_string() ==
               "{float() or integer(), ...}"

      # {:ok, {term(), integer()}} or {:ok, {term(), float()}} or {:exit, :kill} or {:exit, :timeout}
      assert tuple([atom([:ok]), tuple([term(), empty_list()])])
             |> opt_union(tuple([atom([:ok]), tuple([term(), open_map()])]))
             |> opt_union(tuple([atom([:exit]), atom([:kill])]))
             |> opt_union(tuple([atom([:exit]), atom([:timeout])]))
             |> to_quoted_string() ==
               "{:exit, :kill or :timeout} or {:ok, {term(), empty_list() or map()}}"

      # Detection of duplicates
      assert tuple([atom([:ok]), term()])
             |> opt_union(tuple([atom([:ok]), term()]))
             |> to_quoted_string() == "{:ok, term()}"

      assert tuple([closed_map(a: {integer(), false}, b: {atom(), false}), open_map()])
             |> opt_union(
               tuple([closed_map(a: {integer(), false}, b: {atom(), false}), open_map()])
             )
             |> to_quoted_string() ==
               "{%{a: integer(), b: atom()}, map()}"

      # Nested fusion
      assert tuple([closed_map(a: {integer(), false}, b: {atom(), false}), open_map()])
             |> opt_union(
               tuple([closed_map(a: {float(), false}, b: {atom(), false}), open_map()])
             )
             |> to_quoted_string() ==
               "{%{a: float() or integer(), b: atom()}, map()}"

      # Complex simplification of map/tuple combinations. Initial type is:
      # ```
      #   dynamic(
      #     :error or
      #     ({%Decimal{coef: :inf, exp: integer(), sign: integer()}, binary()} or
      #       {%Decimal{coef: :NaN, exp: integer(), sign: integer()}, binary()} or
      #       {%Decimal{coef: integer(), exp: integer(), sign: integer()}, term()} or
      #       {%Decimal{coef: :inf, exp: integer(), sign: integer()} or
      #           %Decimal{coef: :NaN, exp: integer(), sign: integer()} or
      #           %Decimal{coef: integer(), exp: integer(), sign: integer()}, term()})
      #   )
      # ```
      decimal_inf =
        closed_map(
          __struct__: {atom([Decimal]), false},
          coef: {atom([:inf]), false},
          exp: {integer(), false},
          sign: {integer(), false}
        )

      decimal_nan =
        closed_map(
          __struct__: {atom([Decimal]), false},
          coef: {atom([:NaN]), false},
          exp: {integer(), false},
          sign: {integer(), false}
        )

      decimal_int =
        closed_map(
          __struct__: {atom([Decimal]), false},
          coef: {integer(), false},
          exp: {integer(), false},
          sign: {integer(), false}
        )

      assert atom([:error])
             |> opt_union(
               tuple([decimal_inf, binary()])
               |> opt_union(
                 tuple([decimal_nan, binary()])
                 |> opt_union(
                   tuple([decimal_int, term()])
                   |> opt_union(
                     tuple([opt_union(decimal_inf, opt_union(decimal_nan, decimal_int)), term()])
                   )
                 )
               )
             )
             |> dynamic()
             |> to_quoted_string() ==
               """
               dynamic(
                 :error or {%Decimal{sign: integer(), coef: :NaN or :inf or integer(), exp: integer()}, term()}
               )\
               """
    end

    test "tuple (negation)" do
      assert tuple([integer()]) |> opt_negation() |> to_quoted_string() == "not {integer()}"
      assert tuple([opt_negation(integer())]) |> to_quoted_string() == "{not integer()}"
    end

    test "fun" do
      assert fun() |> to_quoted_string() == "fun()"
      assert none_fun(1) |> to_quoted_string() == "(none() -> term())"

      assert none_fun(1)
             |> opt_intersection(none_fun(2))
             |> to_quoted_string() == "none()"

      assert fun([integer(), float()], boolean()) |> to_quoted_string() ==
               "(integer(), float() -> boolean())"

      assert fun([integer()], boolean())
             |> opt_union(fun([float()], boolean()))
             |> to_quoted_string() ==
               "(float() -> boolean()) or (integer() -> boolean())"

      assert fun([integer()], boolean())
             |> opt_intersection(fun([float()], boolean()))
             |> to_quoted_string() ==
               "(float() -> boolean()) and (integer() -> boolean())"

      # Thanks to lazy BDDs, consecutive union of functions come out as the original union
      assert fun([integer()], integer())
             |> opt_union(fun([float()], float()))
             |> opt_union(fun([pid()], pid()))
             |> to_quoted_string() ==
               "(integer() -> integer()) or (pid() -> pid()) or (float() -> float())"

      assert fun(3) |> to_quoted_string() == "(none(), none(), none() -> term())"

      assert opt_intersection(fun(), opt_negation(fun())) |> to_quoted_string() == "none()"

      assert opt_intersection(fun(), opt_negation(fun(3))) |> to_quoted_string() ==
               "fun() and not (none(), none(), none() -> term())"
    end

    test "fun with optimized intersections" do
      assert fun([integer()], atom()) |> opt_intersection(none_fun(1)) |> to_quoted_string() ==
               "(integer() -> atom())"

      assert fun([integer()], atom())
             |> opt_difference(none_fun(2))
             |> opt_intersection(none_fun(1))
             |> to_quoted_string() ==
               "(integer() -> atom())"
    end

    test "fun with dynamic signatures" do
      assert fun([dynamic(integer())], float()) |> to_quoted_string() ==
               "(dynamic(integer()) -> float())"

      assert fun([dynamic(atom())], float()) |> to_quoted_string() ==
               "(dynamic(atom()) -> float())"

      assert fun([integer(), float()], dynamic(atom())) |> to_quoted_string() ==
               "(integer(), float() -> dynamic(atom()))"

      domain_part = fun([dynamic(atom()) |> opt_union(integer()), binary()], float())

      assert domain_part |> to_quoted_string() ==
               "(dynamic(atom()) or integer(), binary() -> float())"

      codomain_part = fun([pid(), float()], dynamic(atom()) |> opt_union(integer()))

      assert codomain_part |> to_quoted_string() ==
               "(pid(), float() -> dynamic(atom()) or integer())"

      assert opt_union(domain_part, codomain_part) |> to_quoted_string() ==
               """
               (pid(), float() -> dynamic(atom()) or integer()) or
                 (dynamic(atom()) or integer(), binary() -> float())\
               """

      assert opt_intersection(domain_part, codomain_part) |> to_quoted_string() ==
               """
               (pid(), float() -> dynamic(atom()) or integer()) and
                 (dynamic(atom()) or integer(), binary() -> float())\
               """
    end

    test "fun union of static and dynamic keeps non-fun components" do
      # Denormalizing a static/dynamic fun union must not drop the other parts of
      # the type, nor crash when an arity fails to denormalize.

      # (a) must not raise when denormalization fails for an arity
      assert opt_difference(fun([term()], atom()), fun([integer()], dynamic(atom())))
             |> to_quoted_string() ==
               "dynamic((term() -> atom()) and (integer() -> atom()))"

      # (b) non-fun components must be preserved alongside the denormalized fun
      assert opt_union(
               integer(),
               opt_union(fun([integer()], atom()), dynamic(fun([integer()], atom())))
             )
             |> to_quoted_string() == "(integer() -> atom()) or integer()"

      # several components, with a leftover non-denormalized dynamic arity
      assert opt_union(
               atom([:tag]),
               opt_union(
                 fun([integer()], atom()),
                 dynamic(opt_union(fun([integer()], atom()), fun([integer(), integer()], atom())))
               )
             )
             |> to_quoted_string() ==
               "dynamic((integer(), integer() -> atom())) or :tag or (integer() -> atom())"
    end

    test "fun (negation)" do
      assert fun([integer()], atom()) |> opt_negation() |> to_quoted_string() ==
               "not (integer() -> atom())"
    end

    test "map as records" do
      assert empty_map() |> to_quoted_string() == "empty_map()"
      assert open_map() |> to_quoted_string() == "map()"

      assert closed_map(a: {integer(), false}) |> to_quoted_string() == "%{a: integer()}"
      assert open_map(a: {float(), false}) |> to_quoted_string() == "%{..., a: float()}"

      assert closed_map([{Foo.Bar, {integer(), false}}]) |> to_quoted_string() ==
               "%{Foo.Bar => integer()}"

      assert open_map([{Foo.Bar, {float(), false}}]) |> to_quoted_string() ==
               "%{..., Foo.Bar => float()}"

      assert opt_difference(open_map(), open_map(a: {term(), false})) |> to_quoted_string() ==
               "%{..., a: not_set()}"

      assert closed_map(a: {integer(), false}, b: {atom(), false}) |> to_quoted_string() ==
               "%{a: integer(), b: atom()}"

      assert open_map(a: {float(), false})
             |> opt_difference(closed_map(a: {float(), false}))
             |> to_quoted_string() == "%{..., a: float()} and not %{a: float()}"

      assert opt_difference(open_map(), empty_map()) |> to_quoted_string() ==
               "map() and not empty_map()"

      assert closed_map(foo: {integer(), true}) |> to_quoted_string() ==
               "%{foo: if_set(integer())}"

      # Test normalization
      assert open_map(a: {integer(), false}, b: {atom(), false})
             |> opt_difference(open_map(b: {atom(), false}))
             |> opt_union(open_map(a: {integer(), false}))
             |> to_quoted_string() == "%{..., a: integer()}"

      assert opt_union(open_map(a: {integer(), false}), open_map(a: {integer(), false}))
             |> to_quoted_string() ==
               "%{..., a: integer()}"

      assert opt_difference(
               open_map(a: {number(), false}, b: {atom(), false}),
               open_map(a: {integer(), false})
             )
             |> to_quoted_string() == "%{..., a: float(), b: atom()}"

      # Basic map fusion
      assert opt_union(closed_map(a: {integer(), false}), closed_map(a: {integer(), false}))
             |> to_quoted_string() ==
               "%{a: integer()}"

      assert opt_union(closed_map(a: {integer(), false}), closed_map(a: {float(), false}))
             |> to_quoted_string() ==
               "%{a: float() or integer()}"

      # Nested fusion
      assert opt_union(
               closed_map(a: {integer(), false}, b: {atom(), false}),
               closed_map(a: {float(), false}, b: {atom(), false})
             )
             |> opt_union(closed_map(x: {pid(), false}, y: {pid(), false}, z: {port(), false}))
             |> opt_union(closed_map(x: {pid(), false}, y: {pid(), false}, z: {atom(), false}))
             |> to_quoted_string() ==
               "%{a: float() or integer(), b: atom()} or %{x: pid(), y: pid(), z: atom() or port()}"

      # Open map fusion
      assert opt_union(open_map(a: {integer(), false}), open_map(a: {float(), false}))
             |> to_quoted_string() ==
               "%{..., a: float() or integer()}"

      # Fusing complex nested maps with unions
      assert closed_map(
               status: {atom([:ok]), false},
               data: {closed_map(value: {term(), false}, count: {empty_list(), false}), false}
             )
             |> opt_union(
               closed_map(
                 status: {atom([:ok]), false},
                 data: {closed_map(value: {term(), false}, count: {open_map(), false}), false}
               )
             )
             |> opt_union(
               closed_map(status: {atom([:error]), false}, reason: {atom([:timeout]), false})
             )
             |> opt_union(
               closed_map(status: {atom([:error]), false}, reason: {atom([:crash]), false})
             )
             |> to_quoted_string() ==
               "%{data: %{count: empty_list() or map(), value: term()}, status: :ok} or\n  %{reason: :crash or :timeout, status: :error}"

      # Difference and union tests
      assert closed_map(status: {atom([:ok]), false}, value: {term(), false})
             |> opt_difference(closed_map(status: {atom([:ok]), false}, value: {float(), false}))
             |> opt_union(
               closed_map(status: {atom([:ok]), false}, value: {term(), false})
               |> opt_difference(
                 closed_map(status: {atom([:ok]), false}, value: {integer(), false})
               )
             )
             |> to_quoted_string() ==
               "%{status: :ok, value: term()}"

      # Nested map fusion
      assert closed_map(
               data: {closed_map(x: {integer(), false}, y: {atom(), false}), false},
               meta: {open_map(), false}
             )
             |> opt_union(
               closed_map(
                 data: {closed_map(x: {float(), false}, y: {atom(), false}), false},
                 meta: {open_map(), false}
               )
             )
             |> to_quoted_string() ==
               "%{data: %{x: float() or integer(), y: atom()}, meta: map()}"

      # Test complex combinations
      assert opt_intersection(
               open_map(a: {number(), false}, b: {atom(), false}),
               open_map(a: {integer(), false}, c: {boolean(), false})
             )
             |> opt_union(
               opt_difference(open_map(x: {atom(), false}), open_map(x: {boolean(), false}))
             )
             |> to_quoted_string() ==
               "%{..., a: integer(), b: atom(), c: boolean()} or %{..., x: atom() and not boolean()}"

      assert closed_map(a: {number(), false}, b: {atom(), false}, c: {pid(), false})
             |> opt_difference(
               closed_map(a: {integer(), false}, b: {atom(), false}, c: {pid(), false})
             )
             |> to_quoted_string() == "%{a: float(), b: atom(), c: pid()}"

      # No simplification compared to above, as it is an open map
      assert open_map(a: {number(), false}, b: {atom(), false})
             |> opt_difference(closed_map(a: {integer(), false}, b: {atom(), false}))
             |> to_quoted_string() ==
               "%{..., a: float() or integer(), b: atom()} and not %{a: integer(), b: atom()}"

      # Remark: this simplification is order dependent. Having the first difference
      # after the second gives a different result.
      assert open_map(
               a: {number(), false},
               b: {atom(), false},
               c: {opt_union(pid(), port()), false}
             )
             |> opt_difference(
               open_map(
                 a: {integer(), false},
                 b: {atom(), false},
                 c: {opt_union(pid(), port()), false}
               )
             )
             |> opt_difference(
               open_map(a: {float(), false}, b: {atom(), false}, c: {pid(), false})
             )
             |> to_quoted_string() == "%{..., a: float(), b: atom(), c: port()}"

      assert open_map(
               a: {number(), false},
               b: {atom(), false},
               c: {opt_union(pid(), port()), false}
             )
             |> opt_difference(
               open_map(a: {float(), false}, b: {atom(), false}, c: {pid(), false})
             )
             |> opt_difference(
               open_map(
                 a: {integer(), false},
                 b: {atom(), false},
                 c: {opt_union(pid(), port()), false}
               )
             )
             |> to_quoted_string() == "%{..., a: float(), b: atom(), c: port()}"
    end

    test "map as dictionaries" do
      assert closed_map([{domain_key(:integer), integer()}])
             |> to_quoted_string() == "%{integer() => integer()}"

      assert closed_map([{domain_key(:bitstring_no_binary), integer()}])
             |> to_quoted_string() == "%{(bitstring() and not binary()) => integer()}"

      assert closed_map([
               {domain_key(:binary), integer()},
               {domain_key(:bitstring_no_binary), integer()}
             ])
             |> to_quoted_string() == "%{bitstring() => integer()}"

      assert closed_map([{domain_key(:integer), none()}, float: {float(), false}])
             |> to_quoted_string() == "%{integer() => not_set(), float: float()}"

      # Domains with any value are written as ...
      assert open_map([{domain_key(:integer), integer()}])
             |> to_quoted_string() == "%{..., integer() => integer()}"

      assert open_map([{domain_key(:atom), integer()}, a: {binary(), true}])
             |> to_quoted_string() == "%{..., atom() => integer(), a: if_set(binary())}"

      assert open_map([{domain_key(:integer), integer()}, a: {term(), true}, b: {binary(), true}])
             |> to_quoted_string() == "%{..., integer() => integer(), b: if_set(binary())}"
    end

    test "map (negation)" do
      assert open_map(a: {integer(), false}) |> opt_negation() |> to_quoted_string() ==
               "not (map() and not %{..., a: if_set(not integer())})"

      assert open_map(a: {opt_negation(integer()), false}) |> to_quoted_string() ==
               "%{..., a: not integer()}"

      assert closed_map(a: {integer(), false}) |> opt_negation() |> to_quoted_string() ==
               "not %{a: integer()}"

      assert closed_map(a: {opt_negation(integer()), false}) |> to_quoted_string() ==
               "%{a: not integer()}"
    end

    test "structs" do
      assert open_map(__struct__: {term(), false}) |> to_quoted_string() ==
               "%{..., __struct__: term()}"

      assert open_map(__struct__: {atom([URI]), false}) |> to_quoted_string() ==
               "%{..., __struct__: URI}"

      assert closed_map(__struct__: {atom([URI]), false}) |> to_quoted_string() ==
               "%{__struct__: URI}"

      assert closed_map(__struct__: {atom([NoFieldsStruct]), false}) |> to_quoted_string() ==
               "%NoFieldsStruct{}"

      assert closed_map(__struct__: {atom([URI, Another]), false}) |> to_quoted_string() ==
               "%{__struct__: Another or URI}"

      assert closed_map(
               __struct__: {atom([Decimal]), false},
               coef: {term(), false},
               exp: {term(), false},
               sign: {term(), false}
             )
             |> to_quoted_string(collapse_structs: false) ==
               "%Decimal{sign: term(), coef: term(), exp: term()}"

      assert closed_map(
               __struct__: {atom([Decimal]), false},
               coef: {term(), false},
               exp: {term(), false},
               sign: {term(), false}
             )
             |> to_quoted_string() ==
               "%Decimal{}"

      assert closed_map(
               __struct__: {atom([Decimal]), false},
               coef: {term(), false},
               exp: {term(), false},
               sign: {integer(), false}
             )
             |> to_quoted_string() ==
               "%Decimal{sign: integer()}"

      # Does not fuse structs
      assert opt_union(
               closed_map(__struct__: {atom([Foo]), false}),
               closed_map(__struct__: {atom([Bar]), false})
             )
             |> to_quoted_string() ==
               "%{__struct__: Bar} or %{__struct__: Foo}"

      # Properly format non_struct_map
      assert open_map(__struct__: {opt_negation(atom()), true}) |> to_quoted_string() ==
               "non_struct_map()"
    end
  end

  describe "performance" do
    test "tuple difference" do
      # Large difference with no duplicates
      descr1 =
        opt_union(
          atom([:ignored, :reset]),
          tuple([atom([:font_style]), atom([:italic])])
        )

      descr2 =
        opt_union(
          atom([:ignored, :reset]),
          opt_union(
            tuple([atom([:font_style]), atom([:italic])]),
            Enum.reduce(
              for elem1 <- 1..5, elem2 <- 1..5 do
                tuple([
                  atom([String.to_unsafe_atom("f#{elem1}")]),
                  atom([String.to_unsafe_atom("s#{elem2}")])
                ])
              end,
              &opt_union/2
            )
          )
        )

      assert subtype?(descr1, descr2)
      refute subtype?(descr2, descr1)
    end

    test "map difference" do
      # Create a large map with various types
      map1 =
        open_map(
          id: {integer(), false},
          name: {binary(), false},
          age: {opt_union(integer(), atom()), false},
          email: {binary(), false},
          active: {boolean(), false},
          tags: {list(atom()), false}
        )

      # Create another large map with some differences and many more entries
      map2 =
        open_map(
          [
            id: {integer(), false},
            name: {binary(), false},
            age: {integer(), false},
            email: {binary(), false},
            active: {boolean(), false},
            tags: {non_empty_list(atom()), false},
            meta:
              {open_map(
                 created_at: {binary(), false},
                 updated_at: {binary(), false},
                 status: {atom(), false}
               ), false},
            permissions: {tuple([atom(), integer(), atom()]), false},
            profile:
              {open_map(
                 bio: {binary(), false},
                 interests: {non_empty_list(binary()), false},
                 social_media:
                   {open_map(
                      twitter: {binary(), false},
                      instagram: {binary(), false},
                      linkedin: {binary(), false}
                    ), false}
               ), false},
            notifications: {boolean(), false}
          ] ++
            Enum.map(1..50, fn i ->
              {String.to_unsafe_atom("field_#{i}"),
               {atom([String.to_unsafe_atom("value_#{i}")]), false}}
            end)
        )

      refute subtype?(map1, map2)
      assert subtype?(map2, map1)
    end

    test "map intersection and then difference" do
      actual = open_map(__struct__: {atom(), false}, __exception__: {atom([true]), false})

      expected =
        for i <- 1..50 do
          name = String.to_unsafe_atom("name_#{i}")
          closed_map([__struct__: {atom([name]), false}] ++ [{name, {binary(), false}}])
        end
        |> Enum.reduce(&opt_union/2)

      common = opt_intersection(actual, expected)
      opt_difference(actual, common)
    end

    test "struct difference" do
      entries =
        [
          closed_map(__struct__: {atom([MapSet]), false}, map: {term(), false}),
          closed_map(__struct__: {atom([Jason.OrderedObject]), false}, values: {term(), false}),
          closed_map(
            __struct__: {atom([GenEvent.Stream]), false},
            timeout: {term(), false},
            manager: {term(), false}
          ),
          closed_map(
            __struct__: {atom([HashDict]), false},
            size: {term(), false},
            root: {term(), false}
          ),
          closed_map(
            __struct__: {atom([HashSet]), false},
            size: {term(), false},
            root: {term(), false}
          ),
          closed_map(
            __struct__: {atom([IO.Stream]), false},
            raw: {term(), false},
            device: {term(), false},
            line_or_bytes: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Range]), false},
            first: {term(), false},
            last: {term(), false},
            step: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Stream]), false},
            enum: {term(), false},
            done: {term(), false},
            funs: {term(), false},
            accs: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Req.Response.Async]), false},
            pid: {term(), false},
            ref: {term(), false},
            stream_fun: {term(), false},
            cancel_fun: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Postgrex.Stream]), false},
            options: {term(), false},
            params: {term(), false},
            query: {term(), false},
            conn: {term(), false}
          ),
          closed_map(
            __struct__: {atom([DBConnection.PrepareStream]), false},
            opts: {term(), false},
            params: {term(), false},
            query: {term(), false},
            conn: {term(), false}
          ),
          closed_map(
            __struct__: {atom([DBConnection.Stream]), false},
            opts: {term(), false},
            params: {term(), false},
            query: {term(), false},
            conn: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Ecto.Adapters.SQL.Stream]), false},
            meta: {term(), false},
            opts: {term(), false},
            params: {term(), false},
            statement: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Date.Range]), false},
            first: {term(), false},
            last: {term(), false},
            step: {term(), false},
            first_in_iso_days: {term(), false},
            last_in_iso_days: {term(), false}
          ),
          closed_map(
            __struct__: {atom([File.Stream]), false},
            node: {term(), false},
            raw: {term(), false},
            path: {term(), false},
            modes: {term(), false},
            line_or_bytes: {term(), false}
          ),
          closed_map(
            __struct__: {atom([Phoenix.LiveView.LiveStream]), false},
            name: {term(), false},
            ref: {term(), false},
            inserts: {term(), false},
            deletes: {term(), false},
            reset?: {term(), false},
            dom_id: {term(), false},
            consumable?: {term(), false}
          )
        ]

      range =
        closed_map(
          __struct__: {atom([Range]), false},
          first: {integer(), false},
          last: {integer(), false},
          step: {integer(), false}
        )

      assert subtype?(range, Enum.reduce(entries, &opt_union/2))
    end
  end
end
