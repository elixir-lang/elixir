# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

Code.require_file("type_helper.exs", __DIR__)

defmodule Module.Types.PatternTest do
  use ExUnit.Case, async: true

  import TypeHelper
  import Module.Types.Descr

  describe "variables" do
    test "captures variables from simple assignment in head" do
      assert typecheck!([x = :foo], x) == dynamic(atom([:foo]))
      assert typecheck!([:foo = x], x) == dynamic(atom([:foo]))
    end

    test "captures variables from simple assignment in =" do
      assert typecheck!(
               (
                 x = :foo
                 x
               )
             ) == atom([:foo])
    end

    test "refines information across patterns" do
      assert typecheck!([%y{}, %x{}, x = y, x = Point], y) == dynamic(atom([Point]))
    end

    test "repeated refinements are ignored on reporting" do
      assert typeerror!([{name, arity}, arity = 123], hd(Atom.to_charlist(name))) |> strip_ansi() ==
               ~l"""
               incompatible types given to Kernel.hd/1:

                   hd(Atom.to_charlist(name))

               given types:

                   empty_list() or non_empty_list(integer())

               but expected one of:

                   non_empty_list(term(), term())

               where "name" was given the type:

                   # type: dynamic(atom())
                   # from: types_test.ex:LINE-1
                   Atom.to_charlist(name)
               """
    end

    test "can be accessed even if they don't match" do
      assert typeerror!(
               (
                 # This will never match, info should not be "corrupted"
                 [info | _] = __ENV__.function
                 info
               )
             ) =~ "the following pattern is incompatible with its expected type"
    end

    test "does not check underscore" do
      assert typecheck!(_ = raise("oops")) == none()
    end
  end

  describe "=" do
    test "precedence does not matter" do
      uri_type = typecheck!([x = %URI{}], x)

      assert typecheck!(
               (
                 x = %URI{} = URI.new!("/")
                 x
               )
             ) == uri_type

      assert typecheck!(
               (
                 %URI{} = x = URI.new!("/")
                 x
               )
             ) == uri_type
    end

    test "refines types" do
      assert typecheck!(
               [x, foo = :foo, bar = 123],
               (
                 {^foo, ^bar} = x
                 x
               )
             ) == dynamic(tuple([atom([:foo]), integer()]))
    end

    test "propagates body refinements" do
      assert typecheck!(
               [a = b],
               (
                 _ = elem(a, 0)
                 b
               )
             ) == dynamic(open_tuple([term()]))

      assert typeerror!(
               [a = b],
               (
                 _ = elem(a, 0)
                 fn x when is_map(b) -> x end
               )
             ) =~ "this guard will never succeed"
    end

    test "reports incompatible types" do
      assert typeerror!([x = 123 = "123"], x) == ~l"""
             the following pattern will never match:

                 x = 123 = "123"
             """

      assert typeerror!([x = {:ok, _} = {:error, _, _}], x) == ~l"""
             the following pattern will never match:

                 x = {:ok, _} = {:error, _, _}
             """

      assert typeerror!([{x = {:ok, y} = {:error, z, w}}], {x, y, z, w}) == ~l"""
             the following pattern will never match:

                 {x = {:ok, y} = {:error, z, w}}
             """

      assert typeerror!([a = b, a = :foo, b = :bar], {a, b}) == ~l"""
             incompatible types assigned to "a":

                 dynamic(:foo) !~ dynamic(:bar)

             where "a" was given the types:

                 # type: dynamic(:foo)
                 # from: types_test.ex:LINE
                 a = :foo

                 # type: dynamic(:bar)
                 # from: types_test.ex:LINE
                 a = b
             """

      assert typeerror!([{x, _} = {y, _}, x = :foo, y = :bar], {x, y}) == ~l"""
             the following pattern will never match:

                 {x, _} = {y, _}

             where "x" was given the type:

                 # type: dynamic(:foo)
                 # from: types_test.ex:LINE
                 x = :foo

             where "y" was given the type:

                 # type: dynamic(:bar)
                 # from: types_test.ex:LINE
                 y = :bar
             """

      assert typeerror!([{:ok, x} = {:ok, y}], is_integer(x) and is_atom(y), {x, y}) == ~l"""
             the following pattern will never match:

                 {:ok, x} = {:ok, y}

             where "x" was given the type:

                 # type: integer()
                 # from: types_test.ex:LINE
                 is_integer(x)

             where "y" was given the type:

                 # type: dynamic(atom())
                 # from: types_test.ex:LINE
                 is_atom(y)
             """
    end
  end

  describe "structs" do
    test "unknown struct" do
      {_, [diagnostic]} = typediag!([%UNKNOWN.URI{} = x], x)
      assert diagnostic.severity == :error

      assert diagnostic.message ==
               "struct UNKNOWN.URI is undefined (module UNKNOWN.URI is not available or is yet to be defined)"

      {_, [diagnostic]} = typediag!([%Enumerable{} = x], x)
      assert diagnostic.severity == :error

      assert diagnostic.message ==
               "struct Enumerable is undefined (there is such module but it does not define a struct)"
    end

    test "fields access on unknown struct" do
      assert typeerror!([%UNKNOWN.URI{reason: reason}], reason) =~
               "struct UNKNOWN.URI is undefined (module UNKNOWN.URI is not available or is yet to be defined)"
    end

    test "unknown field" do
      {_, [diagnostic]} = typediag!([%URI{unknown: _} = x], x)
      assert diagnostic.severity == :error
      assert diagnostic.message == "unknown key :unknown for struct URI"
    end

    test "variable name" do
      assert typecheck!([%x{}], x) == dynamic(atom())
    end

    test "variable name fields" do
      assert typecheck!([x = %_{}], x.__struct__) == dynamic(atom())
      assert typecheck!([x = %_{}], x) == dynamic(open_map(__struct__: {atom(), false}))

      assert typecheck!([x = %m{}, m = Point], x) ==
               dynamic(open_map(__struct__: {atom([Point]), false}))

      assert typecheck!([m = Point, x = %m{}], x) ==
               dynamic(open_map(__struct__: {atom([Point]), false}))

      assert typeerror!([m = 123], %^m{} = %Point{}) ==
               ~l"""
               expected an atom as struct name:

                   %^m{}

               got type:

                   integer()

               where "m" was given the type:

                   # type: integer()
                   # from: types_test.ex:LINE-1
                   m = 123
               """
    end
  end

  describe "maps" do
    test "atom keys in patterns" do
      assert typecheck!([x = %{foo: :bar}], x) == dynamic(open_map(foo: {atom([:bar]), false}))
      assert typecheck!([x = %{123 => 456}], x) == dynamic(open_map())

      assert typecheck!([x = %{123 => 456, foo: :bar}], x) ==
               dynamic(open_map(foo: {atom([:bar]), false}))

      assert typecheck!([%{foo: :bar = x}], x) == dynamic(atom([:bar]))

      assert typecheck!(
               [
                 {:message, %{slug: slug}},
                 %{assigns: %{app: %{slug: slug} = app}} = root
               ],
               {root, app, slug}
             ) ==
               dynamic(
                 tuple([
                   open_map(
                     assigns: {open_map(app: {open_map(slug: {term(), false}), false}), false}
                   ),
                   open_map(slug: {term(), false}),
                   term()
                 ])
               )

      assert typecheck!(
               [
                 %{assigns: %{app: %{slug: slug} = app}} = root,
                 {:message, %{slug: slug}}
               ],
               {root, app, slug}
             ) ==
               dynamic(
                 tuple([
                   open_map(
                     assigns: {open_map(app: {open_map(slug: {term(), false}), false}), false}
                   ),
                   open_map(slug: {term(), false}),
                   term()
                 ])
               )
    end

    test "domain keys in patterns" do
      assert typecheck!([x = %{123 => 456}], x) == dynamic(open_map())

      assert typecheck!([x = %{123 => 456, foo: :bar}], x) ==
               dynamic(open_map(foo: {atom([:bar]), false}))

      assert typecheck!([%{"123" => :bar = x}], x) == dynamic(atom([:bar]))
    end

    test "pinned variable key in patterns" do
      assert typecheck!(
               (
                 key = 123
                 %{^key => value} = %{123 => :value}
                 value
               )
             ) == atom([:value])

      assert typecheck!(
               [size, map],
               (
                 %{<<123::size(^size)>> => _} = map
                 {size, map}
               )
             ) == dynamic(tuple([integer(), open_map()]))

      assert(
        typecheck!(
          [key, map],
          (
            %{{:module, ^key} => _} = map
            {key, map}
          )
        ) == dynamic(tuple([term(), open_map()]))
      )
    end
  end

  describe "tuples" do
    test "in patterns" do
      assert typecheck!([x = {:ok, 123}], x) == dynamic(tuple([atom([:ok]), integer()]))
      assert typecheck!([{:x, y} = {x, :y}], {x, y}) == dynamic(tuple([atom([:x]), atom([:y])]))
    end
  end

  describe "lists" do
    test "in patterns" do
      assert typecheck!([x = [1, 2, 3]], x) ==
               dynamic(non_empty_list(integer()))

      assert typecheck!([x = [1, 2, 3 | y], y = :foo], x) ==
               dynamic(non_empty_list(integer(), atom([:foo])))

      assert typecheck!([x = [1, 2, 3 | y], y = [1.0, 2.0, 3.0]], x) ==
               dynamic(non_empty_list(integer(), non_empty_list(float())))

      assert typecheck!([x = [:ok | z]], {x, z})
             |> equal?(dynamic(tuple([non_empty_list(atom([:ok]), term()), term()])))

      assert typecheck!([x = [a = :a, b = :b, c = :c]], {x, a, b, c}) ==
               dynamic(
                 tuple([non_empty_list(atom([:a, :b, :c])), atom([:a]), atom([:b]), atom([:c])])
               )

      assert typecheck!([x = [y | z]], {x, y, z})
             |> equal?(dynamic(tuple([non_empty_list(term(), term()), term(), term()])))
    end

    test "in patterns with nested tails" do
      assert typecheck!(
               [x],
               case [x, 2] do
                 [y | [_]] -> y
               end
             ) == opt_union(dynamic(), integer())

      assert typecheck!(
               [x],
               case [x, 2, 3] do
                 [_ | [y | z]] -> {y, z}
               end
             )
             |> equal?(
               opt_union(
                 dynamic(tuple([term(), list(term())])),
                 tuple([integer(), list(integer())])
               )
             )
    end

    test "in patterns through ++" do
      assert typecheck!([x = [] ++ []], x) == dynamic(empty_list())

      assert typecheck!([x = [] ++ y, y = :foo], x) ==
               dynamic(atom([:foo]))

      assert typecheck!([x = [1, 2, 3] ++ y, y = :foo], x) ==
               dynamic(non_empty_list(integer(), atom([:foo])))

      assert typecheck!([x = [1, 2, 3] ++ y, y = [1.0, 2.0, 3.0]], x) ==
               dynamic(non_empty_list(integer(), non_empty_list(float())))
    end

    test "with lists inside tuples inside lists" do
      assert typecheck!([[node_1 = {[arg]}, node_2 = {[arg]}]], {node_1, node_2, arg})
             |> equal?(
               dynamic(
                 tuple([
                   tuple([non_empty_list(term())]),
                   tuple([non_empty_list(term())]),
                   term()
                 ])
               )
             )
    end

    test "regressions" do
      # This is a regression that happens because stacktrace may be
      # either three-element or four-element tuples, and it was failing
      # when we tried to access the fourth element
      assert typecheck!(
               try do
                 raise "oops"
               rescue
                 _ ->
                   [{__MODULE__, fun, _args_or_arity, info} | _] = __STACKTRACE__
                   {fun, length(info)}
               end
             ) == tuple([atom(), integer()])

      assert typecheck!(
               try do
                 raise "oops"
               rescue
                 _ ->
                   [tuple | _] = __STACKTRACE__
                   {__MODULE__, fun, _args_or_arity, info} = tuple
                   {fun, length(info)}
               end
             ) == tuple([atom(), integer()])
    end
  end

  describe "bitstrings" do
    test "alignment" do
      assert typecheck!([<<_>> = x], x) == dynamic(binary())
      assert typecheck!([<<_::1>> = x], x) == dynamic(opt_difference(bitstring(), binary()))
      assert typecheck!([<<_::4, _::4>> = x], x) == dynamic(binary())
      assert typecheck!([<<size, _::size(size)>> = x], x) == dynamic(bitstring())
    end

    test "ok" do
      assert typecheck!([<<x>>], x) == integer()
      assert typecheck!([<<x::float>>], x) == float()
      assert typecheck!([<<x::binary>>], x) == binary()
      assert typecheck!([<<x::utf8>>], x) == integer()

      # Variables are only dynamic outside of static mode
      assert typedyn!([<<x>>], x) == dynamic(integer())
      assert typedyn!([<<x::bitstring>>], x) == dynamic(bitstring())
      assert typedyn!([<<x::bitstring>>], <<x::binary>>) == dynamic(binary())
    end

    test "refined by guards" do
      assert typecheck!(
               [y],
               case y do
                 <<x::bitstring>> when is_binary(x) -> :binary
                 z -> z
               end
             )
             |> equal?(opt_union(dynamic(opt_negation(binary())), atom([:binary])))
    end

    test "nested" do
      assert typecheck!([<<0, <<x::binary>>::binary>>], x) == binary()

      assert typeerror!([<<0, <<x::bitstring>>::binary>>], x) == ~l"""
             incompatible types in binary matching:

                 <<..., <<x::bitstring>>::binary>>

             got type:

                 bitstring()

             but expected type:

                 binary()

             where "x" was given the type:

                 # type: bitstring()
                 # from: types_test.ex:LINE
                 <<x::bitstring>>
             """
    end

    test "error" do
      assert typeerror!([<<x::binary-size(2), x::float>>], x) == ~l"""
             incompatible types assigned to "x":

                 binary() !~ float()

             where "x" was given the types:

                 # type: binary()
                 # from: types_test.ex:LINE
                 <<x::binary-size(2), ...>>

                 # type: float()
                 # from: types_test.ex:LINE
                 <<..., x::float>>
             """

      assert typeerror!([<<x::float, x>>], x) == ~l"""
             incompatible types assigned to "x":

                 float() !~ integer()

             where "x" was given the types:

                 # type: float()
                 # from: types_test.ex:LINE
                 <<x::float, ...>>

                 # type: integer()
                 # from: types_test.ex:LINE
                 <<..., x>>

             #{hints(:inferred_bitstring_spec)}
             """
    end

    test "pin inference" do
      assert typecheck!(
               [x, y],
               (
                 <<^x>> = y
                 x
               )
             ) == dynamic(integer())
    end

    test "size ok" do
      assert typecheck!([<<x, y, _::size(x - y)>>], :ok) == atom([:ok])
    end

    test "size error" do
      assert typeerror!([<<x::float, _::size(x)>>], :ok) ==
               ~l"""
               expected an integer in binary size:

                   size(x)

               got type:

                   float()

               where "x" was given the type:

                   # type: float()
                   # from: types_test.ex:LINE-1
                   <<x::float, ...>>
               """
    end

    test "size pin inference" do
      assert typecheck!(
               [x, y],
               (
                 <<_::size(^x)>> = y
                 x
               )
             ) == dynamic(integer())
    end
  end

  describe "pin" do
    test "propagates across matches" do
      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case 123 do
                     ^y -> x
                   end
               end
             ) == dynamic(integer())

      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case 123 do
                     ^x -> y
                   end
               end
             ) == dynamic(integer())
    end

    test "propagates across guards" do
      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y when is_integer(y) -> x
               end
             ) == dynamic(integer())
    end

    test "propagates across matches and guards" do
      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case true do
                     true when is_integer(y) -> x
                   end
               end
             ) == dynamic(integer())

      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case true do
                     true when is_integer(x) -> y
                   end
               end
             ) == dynamic(integer())
    end

    test "propagates across binary size in match" do
      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case Process.get(:another) do
                     <<_::size(^y)>> -> x
                   end
               end
             ) == dynamic(integer())

      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case Process.get(:another) do
                     <<_::size(^x)>> -> y
                   end
               end
             ) == dynamic(integer())
    end

    test "propagates across binary size in match inside a key" do
      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case Process.get(:another) do
                     %{<<32::size(^y)>> => _} -> x
                   end
               end
             ) == dynamic(integer())

      assert typecheck!(
               [x],
               case Process.get(:unused) do
                 ^x = y ->
                   case Process.get(:another) do
                     %{<<32::size(^x)>> => _} -> y
                   end
               end
             ) == dynamic(integer())
    end
  end

  describe "guards" do
    test "not" do
      assert typecheck!([x], not x, x) == dynamic(atom([false]))

      assert typecheck!([x], not x.foo, x) == dynamic(open_map(foo: {atom([false]), false}))

      assert typeerror!([x], not length(x), x) |> strip_ansi() == ~l"""
             incompatible types given to Kernel.not/1:

                 not length(x)

             given types:

                 integer()

             but expected one of:

                 #1
                 true

                 #2
                 false

             where "x" was given the type:

                 # type: dynamic(list(term()))
                 # from: types_test.ex:LINE
                 length(x)
             """
    end

    test "hd/tl" do
      assert typecheck!([x], is_list(x) and is_map(hd(x)) and is_map_key(hd(x), :tag), x) ==
               dynamic(non_empty_list(term(), term()))

      assert typeerror!([x], is_list(x) and is_map(hd(x)) and is_binary(hd(x)), x) =~ ~l"""
             this guard will never succeed:

                 is_list(x) and is_map(hd(x)) and is_binary(hd(x))

             because it returns type:

                 false

             where "x" was given the types:

                 # type: dynamic(empty_list() or non_empty_list(term(), term()))
                 # from: types_test.ex:LINE
                 is_list(x)

                 # type: dynamic(non_empty_list(term(), term()))
                 # from: types_test.ex:LINE
                 hd(x)
             """
    end

    test "is_struct/1" do
      assert typecheck!([x], is_struct(x), x) == dynamic(open_map(__struct__: {atom(), false}))

      assert typecheck!([x], is_struct(x, URI), x) ==
               dynamic(open_map(__struct__: {atom([URI]), false}))

      assert typecheck!([x], not is_struct(x), x)
             |> equal?(dynamic(opt_negation(open_map(__struct__: {atom(), false}))))

      assert typecheck!([x], not is_struct(x, URI), x) == dynamic()
    end

    test "is_binary/1" do
      assert typecheck!([x], is_binary(x), x) == dynamic(binary())
      assert typecheck!([x], not is_binary(x), x) == dynamic(opt_negation(binary()))

      assert typecheck!([x], is_bitstring(x), x) == dynamic(bitstring())
      assert typecheck!([x], not is_bitstring(x), x) == dynamic(opt_negation(bitstring()))
    end

    test "is_function/2" do
      assert typecheck!([x], is_function(x, 3), x) == dynamic(fun(3))
      assert typecheck!([x], not is_function(x, 3), x) == dynamic(opt_negation(fun(3)))
    end

    test "is_map_key/2" do
      assert typecheck!([x], is_map_key(x, :foo), x) == dynamic(open_map(foo: {term(), false}))

      assert typecheck!([x], :erlang.is_map_key(:foo, x), x) ==
               dynamic(open_map(foo: {term(), false}))

      assert typecheck!([x], not is_map_key(x, :foo), x) ==
               dynamic(open_map(foo: {none(), true}))

      assert typecheck!([x], not :erlang.is_map_key(:foo, x), x) ==
               dynamic(open_map(foo: {none(), true}))
    end

    test "elem" do
      assert typecheck!([x], elem(x, 1), x) ==
               dynamic(open_tuple([term(), atom([true])]))

      assert typecheck!([x], :erlang.element(2, x), x) ==
               dynamic(open_tuple([term(), atom([true])]))

      assert typecheck!([x], not elem(x, 1), x) ==
               dynamic(open_tuple([term(), atom([false])]))

      assert typecheck!([x], is_integer(elem(x, 1)), x) ==
               dynamic(open_tuple([term(), integer()]))

      assert typecheck!([x], is_integer(:erlang.element(2, x)), x) ==
               dynamic(open_tuple([term(), integer()]))
    end

    test "map.field" do
      assert typecheck!([x = %{foo: :bar}], x.bar, x) ==
               dynamic(open_map(foo: {atom([:bar]), false}, bar: {atom([true]), false}))

      assert typecheck!([x = %{foo: :bar}], not x.bar, x) ==
               dynamic(open_map(foo: {atom([:bar]), false}, bar: {atom([false]), false}))

      assert typeerror!([x = %Point{}], x.foo_bar, :ok) == ~l"""
             unknown key .foo_bar in expression:

                 x.foo_bar

             the given type does not have the given key:

                 dynamic(%Point{x: term(), y: term(), z: term()})

             where "x" was given the type:

                 # type: dynamic(%Point{})
                 # from: types_test.ex:LINE
                 x = %Point{}
             """
    end

    test "nested map_get" do
      assert typecheck!(
               (
                 some_record = {:ok, %{"foo" => %{"bar" => 123}}}

                 case some_record do
                   {:ok, data} when :erlang.map_get("bar", :erlang.map_get("foo", data)) == 123 ->
                     :ok

                   _ ->
                     :error
                 end
               )
             ) == atom([:ok, :error])
    end

    test "when checks" do
      assert typecheck!([x], is_binary(x) when is_atom(x), x) ==
               dynamic(opt_union(binary(), atom()))

      assert typecheck!([x], is_binary(x) when map_size(x) >= 0, x) ==
               dynamic(opt_union(binary(), open_map()))

      assert typecheck!([x], tuple_size(x) >= 0 when map_size(x) >= 0, x) ==
               dynamic(opt_union(tuple(), open_map()))

      assert typecheck!([x, y], is_binary(x) when is_atom(y), {x, y}) ==
               dynamic(tuple([term(), term()]))

      # with annotated hd/tl
      assert typecheck!([x], is_binary(x) when is_atom(hd(x)), x) ==
               dynamic(opt_union(binary(), non_empty_list(term(), term())))

      assert typecheck!([x], is_binary(hd(x)) when is_atom(hd(x)), x) ==
               dynamic(non_empty_list(term(), term()))
    end

    test "conditional checks (andalso/orelse)" do
      assert typecheck!([x], is_binary(x) or is_atom(x), x) ==
               dynamic(opt_union(binary(), atom()))

      assert typecheck!([x], is_binary(x) or map_size(x) >= 0, x) ==
               dynamic(opt_union(binary(), open_map()))

      assert typecheck!([x, y], is_binary(x) or is_atom(y), {x, y}) ==
               dynamic(tuple([term(), term()]))

      assert typecheck!([x, y], is_binary(x) or map_size(y) >= 0, {x, y}) ==
               dynamic(tuple([term(), term()]))

      assert typecheck!([x], not (is_pid(x) and is_atom(x)), x) |> equal?(dynamic(term()))

      assert typecheck!([x, y], not (is_pid(x) and is_atom(y)), {x, y}) ==
               dynamic(tuple([term(), term()]))

      # Error
      assert typeerror!([x], is_pid(x) and is_atom(x), x) == ~l"""
             this guard will never succeed:

                 is_pid(x) and is_atom(x)

             because it returns type:

                 false

             where "x" was given the type:

                 # type: pid()
                 # from: types_test.ex:LINE
                 is_pid(x)
             """

      assert typeerror!([x], (is_binary(x) or is_atom(x)) and is_pid(x), x) == ~l"""
             this guard will never succeed:

                 (is_binary(x) or is_atom(x)) and is_pid(x)

             because it returns type:

                 false

             where "x" was given the type:

                 # type: dynamic(atom() or binary())
                 # from: types_test.ex:LINE
                 is_binary(x) or is_atom(x)
             """
    end

    test "min/max" do
      assert typecheck!([x, y], is_integer(min(x, y)), min(x, y)) ==
               dynamic()

      assert typecheck!([x, y], is_number(min(x, y)), min(x, y)) ==
               dynamic()

      assert typecheck!([x, y], is_integer(min(x, y)), {x, y}) ==
               dynamic(tuple([term(), term()]))

      assert typecheck!(
               [m],
               is_integer(m.x) and is_integer(m.y) and elem(m.pair, max(m.x, m.y)) > 0,
               m
             ) ==
               dynamic(
                 open_map(
                   pair: {opt_difference(open_tuple([]), tuple([])), false},
                   x: {integer(), false},
                   y: {integer(), false}
                 )
               )

      # This requires dynamic typing because, even though,
      # max(m.x, m.y) returns an integer, we cannot claim
      # anything about them based on the return type. See
      # the more precise version above.
      assert typedyn!([m], elem(m.pair, max(m.x, m.y)) > 0, m) ==
               dynamic(
                 open_map(
                   pair: {opt_difference(open_tuple([]), tuple([])), false},
                   x: {term(), false},
                   y: {term(), false}
                 )
               )

      assert typeerror!(
               [x, y],
               is_integer(x) and is_binary(y) and is_integer(min(x, y)),
               min(x, y)
             ) =~ "comparison between distinct types found"
    end

    test "conditional checks (and/or)" do
      assert typecheck!([x], :erlang.or(is_binary(x), is_atom(x)), x) ==
               dynamic(opt_union(binary(), atom()))

      assert typecheck!([x], :erlang.or(is_binary(x), map_size(x) >= 0), x) ==
               dynamic(open_map())

      assert typecheck!([x, y], :erlang.or(is_binary(x), is_atom(y)), {x, y}) ==
               dynamic(tuple([term(), term()]))

      assert typecheck!([x, y], :erlang.or(is_binary(x), map_size(y) >= 0), {x, y}) ==
               dynamic(tuple([term(), open_map()]))

      assert typecheck!([x], not :erlang.and(is_pid(x), is_atom(x)), x) |> equal?(dynamic(term()))

      assert typecheck!([x, y], not :erlang.and(is_pid(x), is_atom(y)), {x, y}) ==
               dynamic(tuple([term(), term()]))

      # Error
      assert typeerror!([x], :erlang.and(is_pid(x), is_atom(x)), x) == ~l"""
             this guard will never succeed:

                 :erlang.and(is_pid(x), is_atom(x))

             because it returns type:

                 false

             where "x" was given the type:

                 # type: pid()
                 # from: types_test.ex:LINE
                 is_pid(x)
             """

      assert typeerror!([x], :erlang.and(:erlang.or(is_binary(x), is_atom(x)), is_pid(x)), x) ==
               ~l"""
               this guard will never succeed:

                   :erlang.and(:erlang.or(is_binary(x), is_atom(x)), is_pid(x))

               because it returns type:

                   false

               where "x" was given the type:

                   # type: dynamic(atom() or binary())
                   # from: types_test.ex:LINE-1
                   :erlang.or(is_binary(x), is_atom(x))
               """
    end

    test "nested conditional checks" do
      assert typecheck!([a, b], true == (b and a), a) == dynamic(atom([true]))
      assert typecheck!([a, b], false == (b and a), a) == dynamic(term())

      assert typecheck!([a, b, c], a != (b or c), a) == dynamic(term())
      assert typecheck!([a, b, c], a == (b or c), a) == dynamic(term())
      assert typecheck!([a, b, c], a !== (b or c), a) == dynamic(term())
      assert typecheck!([a, b, c], a === (b or c), a) == dynamic(term())
      assert typecheck!([a, b, c], a == hd(b or c), a) == dynamic(term())
      assert typecheck!([a, b, c], a != (b and c), a) == dynamic(term())
      assert typecheck!([a, b, c], a == (b and c), a) == dynamic(term())

      assert typecheck!([a, b, c], a == :erlang.and(b, c), a) == dynamic(boolean())
      assert typecheck!([a, b, c], a == :erlang.or(b, c), a) == dynamic(boolean())
      assert typecheck!([a, b, c], c and a === (b or c), a) == dynamic(atom([true]))
      assert typecheck!([a, b, c], c and a === (b and c), a) == dynamic(boolean())
    end

    test "domain checks" do
      # Regular domain check
      assert typecheck!([x, z], length(x) == z, x) == dynamic(list(term()))

      # erlang-or propagates
      assert typecheck!([x, y, z], :erlang.or(length(x) == z, map_size(y) == z), {x, y}) ==
               dynamic(tuple([list(term()), open_map()]))

      # erlang-and propagates
      assert typecheck!([x, y, z], :erlang.and(length(x) == z, map_size(y) == z), {x, y}) ==
               dynamic(tuple([list(term()), open_map()]))

      # or with mixed checks
      assert typecheck!([x, z], length(x) == z or is_map(x), x) ==
               dynamic(list(term()))

      # or does not propagate
      assert typecheck!([x, y, z], length(x) == z or map_size(y) == z, {x, y}) ==
               dynamic(tuple([list(term()), term()]))

      # and propagates
      assert typecheck!([x, y, z], length(x) == z and map_size(y) == z, {x, y}) ==
               dynamic(tuple([list(term()), open_map()]))

      # not or does propagate
      assert typecheck!([x, y, z], not (length(x) == z or map_size(y) == z), {x, y}) ==
               dynamic(tuple([list(term()), open_map()]))

      # not and does not propagate
      assert typecheck!([x, y, z], not (length(x) == z and map_size(y) == z), {x, y}) ==
               dynamic(tuple([list(term()), term()]))
    end

    test "incompatible pattern and guards" do
      assert typeerror!([x = {}], is_integer(x), x) == ~l"""
             this guard will never succeed:

                 is_integer(x)

             because it returns type:

                 false

             where "x" was given the type:

                 # type: dynamic({})
                 # from: types_test.ex:LINE
                 x = {}
             """
    end
  end

  describe "equality in guards" do
    test "with non-singleton literals" do
      assert typecheck!([x], x == "foo", x) == dynamic(binary())
      assert typecheck!([x], x === "foo", x) == dynamic(binary())
      assert typecheck!([x], x in ["foo", "bar", "baz"], x) == dynamic(binary())
      assert typecheck!([x], not (x == "foo"), x) == dynamic()
      assert typecheck!([x], not (x === "foo"), x) == dynamic()
      assert typecheck!([x], x not in ["foo", "bar", "baz"], x) == dynamic()

      assert typecheck!([x], x != "foo", x) == dynamic()
      assert typecheck!([x], x !== "foo", x) == dynamic()
      assert typecheck!([x], not (x != "foo"), x) == dynamic(binary())
      assert typecheck!([x], not (x !== "foo"), x) == dynamic(binary())
    end

    test "with binaries" do
      assert typecheck!([sep, token], token == <<sep::utf8>>, {sep, token}) ==
               dynamic(tuple([integer(), binary()]))
    end

    test "with number literals" do
      assert typecheck!([x], x == 1, x) == dynamic(opt_union(integer(), float()))
      assert typecheck!([x], x === 1, x) == dynamic(integer())
      assert typecheck!([x], x in [1, 2, 3], x) == dynamic(integer())
      assert typecheck!([x], not (x == 1), x) == dynamic()
      assert typecheck!([x], not (x === 1), x) == dynamic()
      assert typecheck!([x], x not in [1, 2, 3], x) == dynamic()

      assert typecheck!([x], x != 1, x) == dynamic()
      assert typecheck!([x], x !== 1, x) == dynamic()
      assert typecheck!([x], not (x != 1), x) == dynamic(opt_union(integer(), float()))
      assert typecheck!([x], not (x !== 1), x) == dynamic(integer())

      assert typecheck!([x], x == 1.0, x) == dynamic(opt_union(integer(), float()))
      assert typecheck!([x], x === 1.0, x) == dynamic(float())
      assert typecheck!([x], x in [1.0, 2.0, 3.0], x) == dynamic(float())
      assert typecheck!([x], not (x == 1.0), x) == dynamic()
      assert typecheck!([x], not (x === 1.0), x) == dynamic()
      assert typecheck!([x], x not in [1.0, 2.0, 3.0], x) == dynamic()

      assert typecheck!([x], x != 1.0, x) == dynamic()
      assert typecheck!([x], x !== 1.0, x) == dynamic()
      assert typecheck!([x], not (x != 1.0), x) == dynamic(opt_union(integer(), float()))
      assert typecheck!([x], not (x !== 1.0), x) == dynamic(float())
    end

    test "with singleton literals" do
      assert typecheck!([x], x == :foo, x) == dynamic(atom([:foo]))
      assert typecheck!([x], x === :foo, x) == dynamic(atom([:foo]))
      assert typecheck!([x], x in [:foo, :bar, :baz], x) == dynamic(atom([:foo, :bar, :baz]))
      assert typecheck!([x], not (x == :foo), x) == dynamic(opt_negation(atom([:foo])))
      assert typecheck!([x], not (x === :foo), x) == dynamic(opt_negation(atom([:foo])))

      assert typecheck!([x], x not in [:foo, :bar], x) ==
               dynamic(opt_negation(atom([:foo, :bar])))

      assert typecheck!([x], x != :foo, x) == dynamic(opt_negation(atom([:foo])))
      assert typecheck!([x], x !== :foo, x) == dynamic(opt_negation(atom([:foo])))
      assert typecheck!([x], not (x != :foo), x) == dynamic(atom([:foo]))
      assert typecheck!([x], not (x !== :foo), x) == dynamic(atom([:foo]))

      assert typecheck!([x], x == [], x) == dynamic(empty_list())
      assert typecheck!([x], x === [], x) == dynamic(empty_list())
      assert typecheck!([x], not (x == []), x) == dynamic(opt_negation(empty_list()))
      assert typecheck!([x], not (x === []), x) == dynamic(opt_negation(empty_list()))

      assert typecheck!([x], x != [], x) == dynamic(opt_negation(empty_list()))
      assert typecheck!([x], x !== [], x) == dynamic(opt_negation(empty_list()))
      assert typecheck!([x], not (x != []), x) == dynamic(empty_list())
      assert typecheck!([x], not (x !== []), x) == dynamic(empty_list())

      assert typecheck!([x], x != %{}, x) == dynamic(opt_negation(empty_map()))

      assert typecheck!([x = %{}], x != %{}, x) ==
               dynamic(opt_difference(open_map(), empty_map()))
    end

    test "mixed-in" do
      assert typecheck!([x], x in [:foo, 1, :bar, 2.0, :baz], x) ==
               dynamic(opt_union(atom([:foo, :bar, :baz]), opt_union(integer(), float())))

      assert typecheck!([x], x not in [:foo, 1, :bar, 2.0, :baz], x) ==
               dynamic(opt_negation(atom([:foo, :bar, :baz])))
    end

    test "with singleton literals and composite types" do
      assert typecheck!([x], x.key == :ok, x) == dynamic(open_map(key: {atom([:ok]), false}))
      assert typecheck!([x], hd(x) == :ok, x) == dynamic(non_empty_list(term(), term()))
      assert typecheck!([x], elem(x, 0) == :ok, x) == dynamic(open_tuple([atom([:ok])]))
    end

    test "with expressions" do
      # With numbers
      assert typecheck!([x, y], x == y and y === 42, {x, y}) ==
               dynamic(tuple([opt_union(integer(), float()), integer()]))

      assert typecheck!([x, y], x == y and x === 42, {x, y}) ==
               dynamic(tuple([integer(), opt_union(integer(), float())]))

      assert typecheck!([x, y], x != y and y === 42, {x, y}) ==
               dynamic(tuple([term(), integer()]))

      assert typecheck!([x, y], x === y and y === 42, {x, y}) ==
               dynamic(tuple([integer(), integer()]))

      assert typecheck!([x, y], x === y and x === 42, {x, y}) ==
               dynamic(tuple([integer(), integer()]))

      assert typecheck!([x, y], x !== y and y === 42, {x, y}) ==
               dynamic(tuple([term(), integer()]))

      # With non-singleton
      assert typecheck!([x, y], x == y and y === "42", {x, y}) ==
               dynamic(tuple([binary(), binary()]))

      assert typecheck!([x, y], x == y and x === "42", {x, y}) ==
               dynamic(tuple([binary(), binary()]))

      assert typecheck!([x, y], x != y and y === "42", {x, y}) ==
               dynamic(tuple([term(), binary()]))

      # With singleton
      assert typecheck!([x, y], x == y and y === :ok, {x, y}) ==
               dynamic(tuple([atom([:ok]), atom([:ok])]))

      assert typecheck!([x, y], x == y and x === :ok, {x, y}) ==
               dynamic(tuple([atom([:ok]), atom([:ok])]))

      assert typecheck!([x, y], x != y and y === :ok, {x, y}) ==
               dynamic(tuple([term(), atom([:ok])]))

      # With composite types
      assert typecheck!([x, y], x == {:ok, y} and y === 42, {x, y}) ==
               dynamic(tuple([tuple([atom([:ok]), opt_union(integer(), float())]), integer()]))

      assert typecheck!([x, y], x != {:ok, y} and y === 42, {x, y}) ==
               dynamic(tuple([term(), integer()]))

      assert typecheck!([x, y], x == elem(y, 0) and y === {1, :ok}, {x, y}) ==
               dynamic(tuple([opt_union(integer(), float()), tuple([integer(), atom([:ok])])]))

      assert typecheck!([x, y], x != elem(y, 0) and y === {1, :ok}, {x, y}) ==
               dynamic(tuple([term(), tuple([integer(), atom([:ok])])]))

      assert typecheck!([x, y], x == elem(y, 1) and y === {1, :ok}, {x, y}) ==
               dynamic(tuple([atom([:ok]), tuple([integer(), atom([:ok])])]))

      assert typecheck!([x, y], x != elem(y, 1) and y === {1, :ok}, {x, y}) ==
               dynamic(tuple([term(), tuple([integer(), atom([:ok])])]))
    end

    test "warnings" do
      assert typeerror!([x = {}], x == 0, x) =~ ~l"""
             comparison between distinct types found:

                 x == 0

             given types:

                 dynamic({}) == integer()

             where "x" was given the type:

                 # type: dynamic({})
                 # from: types_test.ex:LINE
                 x = {}
             """

      assert typeerror!([x = {}], x == :foo, x) =~ ~l"""
             comparison between distinct types found:

                 x == :foo

             given types:

                 dynamic({}) == :foo

             where "x" was given the type:

                 # type: dynamic({})
                 # from: types_test.ex:LINE
                 x = {}
             """

      assert typeerror!([x = {}], not (x != :foo), x) =~ ~l"""
             comparison between distinct types found:

                 x != :foo

             given types:

                 dynamic({}) != :foo

             where "x" was given the type:

                 # type: dynamic({})
                 # from: types_test.ex:LINE
                 x = {}
             """

      # We cannot warn in this case because the inference itself will lead to disjoint types
      assert typecheck!([x = {}], not (x == :foo), x) == dynamic(tuple([]))
      assert typecheck!([x = {}], x != :foo, x) == dynamic(tuple([]))
    end
  end

  describe "size comparison in guards" do
    test "length equality" do
      assert typecheck!([x], length(x) != 0, x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], not (length(x) != 0), x) == dynamic(empty_list())

      assert typecheck!([x], 0 != length(x), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], not (0 != length(x)), x) == dynamic(empty_list())

      assert typecheck!([x], length(x) == 1, x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], not (length(x) != 1), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], 1 == length(x), x) == dynamic(non_empty_list(term()))

      assert typecheck!([x], length(x) != 1, x) == dynamic(list(term()))
      assert typecheck!([x], not (length(x) == 1), x) == dynamic(list(term()))
      assert typecheck!([x], 1 != length(x), x) == dynamic(list(term()))

      assert typecheck!([x], is_list(x) and length(x) != 1 and x != [], hd(x)) ==
               dynamic(term())
    end

    test "length ordered" do
      assert typecheck!([x], length(x) < 0, x) == dynamic(list(term()))
      assert typecheck!([x], length(x) >= 0, x) == dynamic(list(term()))
      assert typecheck!([x], length(x) <= 0, x) == dynamic(empty_list())

      assert typecheck!([x], 0 <= length(x), x) == dynamic(list(term()))
      assert typecheck!([x], 0 >= length(x), x) == dynamic(empty_list())
      assert typecheck!([x], 0 < length(x), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], 0 > length(x), x) == dynamic(list(term()))

      assert typecheck!([x], not (length(x) > 0), x) == dynamic(empty_list())
      assert typecheck!([x], not (length(x) < 0), x) == dynamic(list(term()))
      assert typecheck!([x], not (length(x) >= 0), x) == dynamic(list(term()))
      assert typecheck!([x], not (length(x) <= 0), x) == dynamic(non_empty_list(term()))

      assert typecheck!([x], length(x) < 1, x) == dynamic(empty_list())

      assert typecheck!([x], length(x) > 2, x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], length(x) < 2, x) == dynamic(list(term()))
      assert typecheck!([x], length(x) >= 2, x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], length(x) <= 2, x) == dynamic(list(term()))

      assert typecheck!([x], 2 <= length(x), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], 2 >= length(x), x) == dynamic(list(term()))
      assert typecheck!([x], 2 < length(x), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], 2 > length(x), x) == dynamic(list(term()))

      assert typecheck!([x], not (length(x) > 2), x) == dynamic(list(term()))
      assert typecheck!([x], not (length(x) < 2), x) == dynamic(non_empty_list(term()))
      assert typecheck!([x], not (length(x) >= 2), x) == dynamic(list(term()))
      assert typecheck!([x], not (length(x) <= 2), x) == dynamic(non_empty_list(term()))
    end

    @non_empty_map opt_difference(open_map(), empty_map())

    test "map_size equality" do
      assert typecheck!([x], map_size(x) == 0, x) == dynamic(empty_map())
      assert typecheck!([x], map_size(x) != 0, x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (map_size(x) == 0), x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (map_size(x) != 0), x) == dynamic(empty_map())

      assert typecheck!([x], 0 == map_size(x), x) == dynamic(empty_map())
      assert typecheck!([x], 0 != map_size(x), x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (0 == map_size(x)), x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (0 != map_size(x)), x) == dynamic(empty_map())

      assert typecheck!([x], map_size(x) == 1, x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (map_size(x) != 1), x) == dynamic(@non_empty_map)
      assert typecheck!([x], 1 == map_size(x), x) == dynamic(@non_empty_map)

      assert typecheck!([x], map_size(x) != 1, x) == dynamic(open_map())
      assert typecheck!([x], not (map_size(x) == 1), x) == dynamic(open_map())
      assert typecheck!([x], 1 != map_size(x), x) == dynamic(open_map())

      assert typecheck!(
               [x],
               is_map(x) and map_size(x) != 1 and is_map_key(x, :a) and is_map_key(x, :b),
               x
             ) == dynamic(open_map(a: {term(), false}, b: {term(), false}))
    end

    test "map_size ordered" do
      assert typecheck!([x], map_size(x) > 0, x) == dynamic(@non_empty_map)
      assert typecheck!([x], map_size(x) < 0, x) == dynamic(open_map())
      assert typecheck!([x], map_size(x) >= 0, x) == dynamic(open_map())
      assert typecheck!([x], map_size(x) <= 0, x) == dynamic(empty_map())

      assert typecheck!([x], 0 <= map_size(x), x) == dynamic(open_map())
      assert typecheck!([x], 0 >= map_size(x), x) == dynamic(empty_map())
      assert typecheck!([x], 0 < map_size(x), x) == dynamic(@non_empty_map)
      assert typecheck!([x], 0 > map_size(x), x) == dynamic(open_map())

      assert typecheck!([x], not (map_size(x) > 0), x) == dynamic(empty_map())
      assert typecheck!([x], not (map_size(x) < 0), x) == dynamic(open_map())
      assert typecheck!([x], not (map_size(x) >= 0), x) == dynamic(open_map())
      assert typecheck!([x], not (map_size(x) <= 0), x) == dynamic(@non_empty_map)

      assert typecheck!([x], map_size(x) < 1, x) == dynamic(empty_map())

      assert typecheck!([x], map_size(x) > 2, x) == dynamic(@non_empty_map)
      assert typecheck!([x], map_size(x) < 2, x) == dynamic(open_map())
      assert typecheck!([x], map_size(x) >= 2, x) == dynamic(@non_empty_map)
      assert typecheck!([x], map_size(x) <= 2, x) == dynamic(open_map())

      assert typecheck!([x], 2 <= map_size(x), x) == dynamic(@non_empty_map)
      assert typecheck!([x], 2 >= map_size(x), x) == dynamic(open_map())
      assert typecheck!([x], 2 < map_size(x), x) == dynamic(@non_empty_map)
      assert typecheck!([x], 2 > map_size(x), x) == dynamic(open_map())

      assert typecheck!([x], not (map_size(x) > 2), x) == dynamic(open_map())
      assert typecheck!([x], not (map_size(x) < 2), x) == dynamic(@non_empty_map)
      assert typecheck!([x], not (map_size(x) >= 2), x) == dynamic(open_map())
      assert typecheck!([x], not (map_size(x) <= 2), x) == dynamic(@non_empty_map)
    end

    @non_empty_tuple opt_difference(open_tuple([]), tuple([]))
    @non_binary_tuple opt_difference(open_tuple([]), tuple([term(), term()]))

    @open_binary_tuple open_tuple([term(), term()])
    @open_ternary_tuple open_tuple([term(), term(), term()])
    @non_open_binary_tuple opt_difference(open_tuple([]), open_tuple([term(), term()]))
    @non_open_ternary_tuple opt_difference(open_tuple([]), open_tuple([term(), term(), term()]))

    test "tuple_size equality" do
      assert typecheck!([x], tuple_size(x) == 0, x) == dynamic(tuple([]))
      assert typecheck!([x], tuple_size(x) != 0, x) == dynamic(@non_empty_tuple)
      assert typecheck!([x], not (tuple_size(x) == 0), x) == dynamic(@non_empty_tuple)
      assert typecheck!([x], not (tuple_size(x) != 0), x) == dynamic(tuple([]))

      assert typecheck!([x], 0 == tuple_size(x), x) == dynamic(tuple([]))
      assert typecheck!([x], 0 != tuple_size(x), x) == dynamic(@non_empty_tuple)
      assert typecheck!([x], not (0 == tuple_size(x)), x) == dynamic(@non_empty_tuple)
      assert typecheck!([x], not (0 != tuple_size(x)), x) == dynamic(tuple([]))

      assert typecheck!([x], tuple_size(x) == 2, x) == dynamic(tuple([term(), term()]))
      assert typecheck!([x], tuple_size(x) != 2, x) == dynamic(@non_binary_tuple)
      assert typecheck!([x], not (tuple_size(x) == 2), x) == dynamic(@non_binary_tuple)
      assert typecheck!([x], not (tuple_size(x) != 2), x) == dynamic(tuple([term(), term()]))

      assert typecheck!([x], 2 == tuple_size(x), x) == dynamic(tuple([term(), term()]))
      assert typecheck!([x], 2 != tuple_size(x), x) == dynamic(@non_binary_tuple)
      assert typecheck!([x], not (2 == tuple_size(x)), x) == dynamic(@non_binary_tuple)
      assert typecheck!([x], not (2 != tuple_size(x)), x) == dynamic(tuple([term(), term()]))

      assert typecheck!([x], tuple_size(x) != 1, x) ==
               dynamic(opt_difference(open_tuple([]), tuple([term()])))

      assert typecheck!(
               [x],
               is_tuple(x) and tuple_size(x) != 1 and tuple_size(x) != 0,
               x
             )
             |> equal?(dynamic(open_tuple([term(), term()])))
    end

    test "tuple_size ordered" do
      assert typecheck!([x], tuple_size(x) > 0, x) == dynamic(open_tuple([term()]))
      assert typecheck!([x], tuple_size(x) < 0, x) == dynamic(open_tuple([]))
      assert typecheck!([x], tuple_size(x) >= 0, x) == dynamic(open_tuple([]))
      assert typecheck!([x], tuple_size(x) <= 0, x) == dynamic(tuple([]))

      assert typecheck!([x], 0 <= tuple_size(x), x) == dynamic(open_tuple([]))
      assert typecheck!([x], 0 >= tuple_size(x), x) == dynamic(tuple([]))
      assert typecheck!([x], 0 < tuple_size(x), x) == dynamic(open_tuple([term()]))
      assert typecheck!([x], 0 > tuple_size(x), x) == dynamic(open_tuple([]))

      assert typecheck!([x], not (tuple_size(x) > 0), x) == dynamic(tuple([]))
      assert typecheck!([x], not (tuple_size(x) < 0), x) == dynamic(open_tuple([]))
      assert typecheck!([x], not (tuple_size(x) >= 0), x) == dynamic(open_tuple([]))
      assert typecheck!([x], not (tuple_size(x) <= 0), x) == dynamic(open_tuple([term()]))

      assert typecheck!([x], tuple_size(x) > 2, x) == dynamic(@open_ternary_tuple)
      assert typecheck!([x], tuple_size(x) < 2, x) == dynamic(@non_open_binary_tuple)
      assert typecheck!([x], tuple_size(x) >= 2, x) == dynamic(@open_binary_tuple)
      assert typecheck!([x], tuple_size(x) <= 2, x) == dynamic(@non_open_ternary_tuple)

      assert typecheck!([x], 2 <= tuple_size(x), x) == dynamic(@open_binary_tuple)
      assert typecheck!([x], 2 >= tuple_size(x), x) == dynamic(@non_open_ternary_tuple)
      assert typecheck!([x], 2 < tuple_size(x), x) == dynamic(@open_ternary_tuple)
      assert typecheck!([x], 2 > tuple_size(x), x) == dynamic(@non_open_binary_tuple)

      assert typecheck!([x], not (tuple_size(x) > 2), x) == dynamic(@non_open_ternary_tuple)
      assert typecheck!([x], not (tuple_size(x) < 2), x) == dynamic(@open_binary_tuple)
      assert typecheck!([x], not (tuple_size(x) >= 2), x) == dynamic(@non_open_binary_tuple)
      assert typecheck!([x], not (tuple_size(x) <= 2), x) == dynamic(@open_ternary_tuple)
    end
  end

  describe "precision" do
    test "literals in patterns" do
      assert precise?([:ok])
      refute precise?([123])
      refute precise?([123.0])
      refute precise?(["string"])
    end

    test "variables in patterns" do
      assert precise?([x])
      assert precise?([x, y])
      refute precise?([x, x])
    end

    test "bitstrings in patterns" do
      assert precise?([<<_::binary>>])
      assert precise?([<<_::bytes>>])
      assert precise?([<<_::bitstring>>])
      assert precise?([<<_::bits>>])
      assert precise?([<<(<<_::binary>>)::bits>>])

      refute precise?([<<>>])
      refute precise?([<<1, _::binary>>])
      refute precise?([<<1, _::bitstring>>])
      refute precise?([<<_::binary-size(8)>>])
      refute precise?([<<_::bitstring-size(8)>>])
      refute precise?([<<(<<123>>)::bits>>])
      refute precise?([x, <<x::binary>>])
      refute precise?([x, <<x>>])
      refute precise?([x, <<y, x>>])
      refute precise?([x, <<(<<x::binary>>)::binary>>])
      refute precise?([<<x::binary>>, x])
      refute precise?([<<x>>, x])
      refute precise?([<<y, x>>, x])
      refute precise?([<<(<<x::binary>>)::binary>>, x])
    end

    test "tuples in patterns" do
      assert precise?([{:ok, _}])
      refute precise?([{:ok, 123}])
    end

    test "maps in patterns" do
      assert precise?([%{}])
      assert precise?([%{ok: _}])
      assert precise?([%_{}])
      assert precise?([%x{}])
      assert precise?([%URI{}])
      assert precise?([%URI{path: _}])

      refute precise?([%{ok: 123}])
      refute precise?([%{"foo" => _}])
    end

    test "lists in patterns" do
      assert precise?([[]])
      assert precise?([[_ | _]])
      assert precise?([x, [y | z]])

      refute precise?([[x | y]], is_integer(x))
      refute precise?([[x | x]])
      refute precise?([x, [x | y]])

      refute precise?([[:ok | _]])
      refute precise?([[_ | :ok]])
    end

    test "guards" do
      assert precise?([x], is_integer(x))
      assert precise?([x], not is_integer(x))
      assert precise?([x], is_integer(x) or is_boolean(x))
      assert precise?([x], x == :ok or x == :error)
      assert precise?([x], x.key == :ok)
      assert precise?([x], elem(x, 0) == :ok)
      assert precise?([x], :erlang.map_get(:key, x) == :ok)
      assert precise?([x], x != :ok)
      assert precise?([x], not (x == :ok))
      assert precise?([x], x.key != :ok)
      assert precise?([x], not (x.key != :ok))
      assert precise?([x, y], x == :ok and y == :error)

      refute precise?([x, y], x == y)
      refute precise?([x], x == 123)
      refute precise?([x], x == 123.0)
      refute precise?([x], x > 123)
      refute precise?([x], x > :ok)
      refute precise?([x, y], x == hd(y))
      refute precise?([x], hd(x) == :ok)
      refute precise?([x, y], x == :ok and y == 123)
      refute precise?([x, y], x == :ok or y == :error)
      refute precise?([x, y], is_integer(min(x, y)))
      refute precise?([x], x <= 0 or x == :infinity)
    end

    test "guards which may fail" do
      # If an operand fails, the whole guard fails, so the following
      # operands do not run for the values the operand fails on
      refute precise?([x], is_integer(x) or tuple_size(x) == 2 or is_atom(x))

      refute precise?(
               [x],
               ((is_integer(x) or is_tuple(x)) and tuple_size(x) == 2) or is_integer(x)
             )

      refute precise?([x], not (is_number(x) and tuple_size(x) == 2 and is_atom(x)))
      refute precise?([x], is_integer(x) or elem(x, 0) == :ok or is_atom(x))
      refute precise?([x], is_integer(x) or :erlang.map_get(:key, x) == :ok or is_atom(x))
      refute precise?([x], is_integer(x) or x.key == :ok or is_atom(x))
      refute precise?([x], is_integer(x) or is_map_key(x, :key) or is_atom(x))
      refute precise?([x], is_integer(x) or (is_tuple(x) and elem(x, 0) == :ok) or is_atom(x))
      refute precise?([x, y], is_integer(x) or is_integer(div(y, 2)) or is_atom(x))
      refute precise?([x, y], is_integer(x) or elem(x, y) == :ok or is_atom(x))

      # Failures that depend on values make the guard imprecise wherever they are
      refute precise?([x, y], is_integer(div(x, y)))
      refute precise?([x], is_number(x / 0))
      refute precise?([x], is_atom(x) or is_integer(div(x, 0)))
      refute precise?([x], is_atom(x) and is_integer(div(1, 0)))

      # Operands which are imprecise make the guard imprecise
      refute precise?([x], is_integer(x) or is_atom(hd(x)))

      # Arithmetic only fails depending on values when floats are involved
      assert precise?([x], is_integer(x + 1))
      assert precise?([x], is_integer(-x))
      assert precise?([x, y], is_integer(x * y))
      assert precise?([x], is_atom(x) or is_integer(x - 1))
      refute precise?([x], is_float(x * 2.0))
      refute precise?([x], not is_integer(x * 2))
      refute precise?([x], is_number(x + 1))

      # div/rem only fail depending on values when the divisor may be zero
      assert precise?([x], is_integer(div(x, 2)))
      assert precise?([x], is_integer(rem(x, -3)))
      refute precise?([x, y], is_integer(rem(x, y)))

      # map_get only fails depending on values when the key is not an atom
      assert precise?([x], is_integer(:erlang.map_get(:a, x)))
      refute precise?([x], is_integer(:erlang.map_get(x, %{a: 1})))
      refute precise?([x, y], is_integer(:erlang.map_get(x, y)))
      refute precise?([x], is_integer(:erlang.map_get(1, x)))

      # bsl/bsr only fail depending on values when the shift is not a literal
      assert precise?([x], is_integer(:erlang.bsl(x, 2)))
      refute precise?([x, y], is_integer(:erlang.bsr(x, y)))

      # Binaries only fail depending on values on sizes, floats, and codepoints
      assert precise?([x], is_bitstring(<<x::8>>))
      assert precise?([x], is_bitstring(<<x::binary, "foo", 0xE000::utf8>>))
      refute precise?([x, y], is_bitstring(<<x::size(y)>>))
      refute precise?([x], is_bitstring(<<x::binary-size(2)>>))
      refute precise?([x], is_bitstring(<<x::float>>))
      refute precise?([x], is_bitstring(<<x::utf8>>))
      refute precise?([x], is_bitstring(<<0xD800::utf8>>))

      # The operands of orelse, except the last, fail if they are not booleans
      refute precise?([x], is_integer(x) or x or is_atom(x))
      assert precise?([x], x or is_atom(x))

      # The sure types already handle failures on the leftmost operand
      assert precise?([x], tuple_size(x) == 2 or is_atom(x))
      assert precise?([x], elem(x, 0) == :ok or is_atom(x))

      # Failures on the last operand do not affect other operands
      assert precise?([x], is_integer(x) or is_atom(x) or tuple_size(x) == 2)
      assert precise?([x], is_integer(x) or x.key == :ok)

      # Operands of orelse only run when the previous ones return false
      assert precise?(
               [x],
               is_integer(x) or ((not is_tuple(x) or tuple_size(x) == 2) and is_atom(x)) or
                 is_float(x)
             )

      # Operands which cannot fail
      assert precise?([x], is_integer(x) or (is_tuple(x) and tuple_size(x) == 2) or is_atom(x))
      assert precise?([x], is_integer(x) or (is_map(x) and map_size(x) == 0) or is_atom(x))
      assert precise?([x], is_integer(x) or (is_map(x) and is_map_key(x, :key)) or is_atom(x))

      assert precise?(
               [x],
               is_integer(x) or (is_tuple(x) and tuple_size(x) > 0 and elem(x, 0) == :ok) or
                 is_atom(x)
             )
    end

    test "when guards" do
      assert precise?([x, y], is_integer(x) when is_binary(x))
      refute precise?([x, y], is_integer(x) when is_binary(y))
    end

    test "sized guards" do
      # Tuples: everything goes
      assert precise?([x], tuple_size(x) == 0)
      assert precise?([x], tuple_size(x) != 0)
      assert precise?([x], tuple_size(x) > 0)
      assert precise?([x], tuple_size(x) >= 0)
      assert precise?([x], tuple_size(x) > 10)
      assert precise?([x], tuple_size(x) < 10)

      # Lists: only when compared to 0
      assert precise?([x], not (length(x) == 0))
      assert precise?([x], length(x) != 0)
      assert precise?([x], not (length(x) > 0))
      assert precise?([x], length(x) >= 0)
      assert precise?([x], length(x) < 1)
      assert precise?([x], 1 > length(x))
      assert precise?([x], 0 <= length(x))

      refute precise?([x], length(x) == 1)
      refute precise?([x], length(x) != 1)
      refute precise?([x], length(x) > 1)
      refute precise?([x], length(x) <= 3)
      refute precise?([x], length(x) < 0)
      refute precise?([x], 0 > length(x))

      # Maps: only when compared to 0
      assert precise?([x], map_size(x) == 0)
      assert precise?([x], map_size(x) != 0)
      assert precise?([x], map_size(x) > 0)
      assert precise?([x], map_size(x) >= 0)
      assert precise?([x], map_size(x) < 1)

      refute precise?([x], map_size(x) == 1)
      refute precise?([x], map_size(x) != 1)
      refute precise?([x], map_size(x) > 1)
      refute precise?([x], map_size(x) <= 3)
    end
  end
end
