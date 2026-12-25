# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

defmodule Module.Types.Descr do
  @moduledoc false

  # The descr contains a set-theoretic implementation of types.
  # Types are represented as maps of non-overlapping unions.
  # A bitmap is used to represent non-divisible types. All other
  # types require specific data structures.

  # Vocabulary:
  #
  # * DNF - disjunctive normal form which is a pair of unions and negations
  # * BDD - binary decision diagram which is a set-theoretic representation of types as a tree

  import Bitwise

  @bit_binary 0b1
  @bit_bitstring_no_binary 0b10
  @bit_empty_list 0b100
  @bit_integer 0b1000
  @bit_float 0b10000
  @bit_pid 0b100000
  @bit_port 0b1000000
  @bit_reference 0b10000000
  @bit_top 0b11111111

  # We use two bits to represent bitstrings and binaries,
  # which must be looked at together
  # bitstring = 0b11
  # bitstring and not binary = 0b10
  # binary = 0b01
  # none = 0b00
  @bit_bitstring @bit_binary ||| @bit_bitstring_no_binary
  @bit_number @bit_integer ||| @bit_float

  # Map fields and domains are stored as orddicts (sorted key-value lists).
  @fields_new []
  defguardp fields_size(fields) when length(fields)

  @domain_key_types :lists.sort(
                      [:binary, :bitstring_no_binary, :integer, :float, :pid, :port, :reference] ++
                        [:fun, :atom, :tuple, :map, :list]
                    )

  # Subtracted from the key of closed leaves, so they come first in BDDs.
  # It must keep keys within the VM's small integers (see "BDD helpers").
  @closed_offset 1 <<< 58

  # Remark: those are explicit BDD constructors. The functional constructor is `bdd_leaf_new/2`.
  @fun_top {:negation, %{}}
  @atom_top {:negation, :sets.new(version: 2)}
  @map_top {:erlang.phash2([:open | @fields_new]), :open, @fields_new}
  @non_empty_list_top {(2 <<< 27) + :erlang.phash2([:term, :term]) - @closed_offset, :closed,
                       [:term, :term]}
  @list_closure_key :erlang.phash2(%{})
  @tuple_top {:erlang.phash2([:open | []]), :open, []}
  @map_empty {:erlang.phash2(@fields_new) - @closed_offset, :closed, @fields_new}

  defmacrop bdd_leaf(arg1, arg2) do
    quote do
      {_, unquote(arg1), unquote(arg2)}
    end
  end

  # The top BDD for each arity.
  @fun_bdd_top :bdd_top

  @none %{}
  @term %{
    bitmap: @bit_top,
    atom: @atom_top,
    tuple: @tuple_top,
    map: @map_top,
    list: @non_empty_list_top,
    fun: @fun_top
  }
  @list_top %{bitmap: @bit_empty_list, list: @non_empty_list_top}
  @empty_list %{bitmap: @bit_empty_list}

  @not_atom Map.delete(@term, :atom)
  @not_non_empty_list Map.delete(@term, :list)

  @empty_intersection [0, :bdd_bot]
  @empty_difference [0, :bdd_bot]

  # The memo of a new emptiness check, see `memo_check/3`
  @empty_memo %{}

  defguardp is_polymorphic(descr)
            when is_tuple(descr) and tuple_size(descr) == 2 and elem(descr, 0) == :type_variables

  defguard is_descr(descr) when is_map(descr) or descr == :term or is_polymorphic(descr)

  defp descr_key?(:term, _key), do: true
  defp descr_key?(descr, key), do: is_map_key(descr, key)

  def dynamic(), do: %{dynamic: :term}
  @compile {:inline, none: 0, term: 0, upper_bound: 1}
  def none(), do: @none
  def term(), do: :term

  @compile {:inline, unfold: 1}
  def unfold(:term), do: unfolded_term()
  def unfold({_, _, _} = node), do: unfold(expand_node(node))
  def unfold(other), do: other
  defp unfolded_term, do: @term

  def atom(as), do: %{atom: atom_new(as)}
  def atom(), do: %{atom: @atom_top}
  def binary(), do: %{bitmap: @bit_binary}
  def bitstring(), do: %{bitmap: @bit_bitstring}
  def bitstring_no_binary(), do: %{bitmap: @bit_bitstring_no_binary}
  def closed_map(pairs), do: map_descr(:closed, pairs)
  def empty_list(), do: %{bitmap: @bit_empty_list}
  def empty_map(), do: %{map: @map_empty}
  def integer(), do: %{bitmap: @bit_integer}
  def float(), do: %{bitmap: @bit_float}
  def list(type), do: list_descr(type, @empty_list, true)
  def non_empty_list(type, tail \\ @empty_list), do: list_descr(type, tail, false)

  @doc false
  def list_cons(head, tail), do: list_pair_descr(head, tail, &list_cons_static/2)
  def open_map(), do: %{map: @map_top}
  def open_map(pairs), do: map_descr(:open, pairs)
  def open_tuple(elements, _fallback \\ term()), do: tuple_descr(:open, elements)
  def pid(), do: %{bitmap: @bit_pid}
  def port(), do: %{bitmap: @bit_port}
  def reference(), do: %{bitmap: @bit_reference}
  def tuple(), do: %{tuple: @tuple_top}
  def tuple(elements), do: tuple_descr(:closed, elements)

  @boolset :sets.from_list([true, false], version: 2)
  def boolean(), do: %{atom: {:union, @boolset}}

  ## Nodes

  # A node is {key, term, env}, where env maps names to equations and key is
  # :erlang.phash2(env), shared by the whole group. term is either {:var, name}
  # or a constructor argument that is evaluated lazily, when the node unfolds.
  # Nodes are plain data, so they can be escaped, and they are identified by
  # their content, so seen and printing maps are keyed by the whole node.

  defp expand_node({_, {:list_closure, head, base}, _} = node),
    do: bare_union(base, list_cons_static(head, node))

  defp expand_node({key, term, env}) when is_integer(key) and is_map(env),
    do: rec_eval(term, key, env)

  defp empty_bdd_seen_key(kind_or_arity, bdd), do: [kind_or_arity | bdd]

  @doc """
  Builds the recursive type node for `name` from mutually recursive equations.

  `equations` is a map from names to terms, each one of:

    * a type, such as `integer()` or a node from another recursive group
    * `{:var, name}` - a reference to an equation
    * `{:or, term, term}`, `{:and, term, term}`, `{:diff, term, term}`, `{:not, term}`
    * `{:list, term}`, `{:non_empty_list, term}`, `{:non_empty_list, term, tail}`
    * `{:list_cons, head, tail}` - a single cons cell, as in `list_cons/2`
    * `{:tuple, [term]}`, `{:open_tuple, [term]}`
    * `{:fun, [term], term}` - a function from the given arguments to a return
    * `{:closed_map, pairs}`, `{:open_map, pairs}`, where pairs are given as
      in `closed_map/1`, with terms in place of types

  Constructor arguments that are not types become nodes, which are only
  evaluated when unfolded. Variables outside of any constructor are replaced
  by their definition, so they must not reach themselves without going
  through a constructor, as in `x = x or integer()`. Equations are not
  validated.

      recursive(:x, %{x: {:or, {:list, {:or, {:var, :x}, integer()}}, atom([nil])}})

  """
  def recursive(name, equations) when is_map_key(equations, name),
    do: {:erlang.phash2(equations), {:var, name}, equations}

  # Nodes start with their integer key, while syntax starts with an atom tag.
  defguardp is_rec_node(term)
            when is_tuple(term) and tuple_size(term) == 3 and is_integer(elem(term, 0))

  defp rec_eval(term, _key, _env) when is_descr(term) or is_rec_node(term), do: term

  defp rec_eval({:var, name}, key, env),
    do: rec_eval(Map.fetch!(env, name), key, env)

  defp rec_eval({:or, left, right}, key, env),
    do: bare_union(rec_eval(left, key, env), rec_eval(right, key, env))

  defp rec_eval({:and, left, right}, key, env),
    do: bare_intersection(rec_eval(left, key, env), rec_eval(right, key, env))

  defp rec_eval({:diff, left, right}, key, env),
    do: bare_difference(rec_eval(left, key, env), rec_eval(right, key, env))

  defp rec_eval({:not, term}, key, env),
    do: bare_difference(:term, rec_eval(term, key, env))

  defp rec_eval({:list, type}, key, env), do: list(rec_node(type, key, env))

  defp rec_eval({:non_empty_list, type}, key, env),
    do: non_empty_list(rec_node(type, key, env))

  defp rec_eval({:non_empty_list, type, tail}, key, env),
    do: non_empty_list(rec_node(type, key, env), rec_node(tail, key, env))

  defp rec_eval({:list_cons, head, tail}, key, env),
    do: list_cons(rec_node(head, key, env), rec_node(tail, key, env))

  defp rec_eval({:tuple, types}, key, env),
    do: tuple(:lists.map(&rec_node(&1, key, env), types))

  defp rec_eval({:open_tuple, types}, key, env),
    do: open_tuple(:lists.map(&rec_node(&1, key, env), types))

  defp rec_eval({:fun, args, return}, key, env),
    do: fun(:lists.map(&rec_node(&1, key, env), args), rec_node(return, key, env))

  defp rec_eval({:closed_map, pairs}, key, env),
    do: closed_map(rec_pairs(pairs, key, env))

  defp rec_eval({:open_map, pairs}, key, env),
    do: open_map(rec_pairs(pairs, key, env))

  defp rec_pairs(pairs, key, env) do
    :lists.map(
      fn
        {name, {value, optional?}} when is_atom(name) and is_boolean(optional?) ->
          {name, {rec_node(value, key, env), optional?}}

        {domain, value} when is_list(domain) ->
          {domain, rec_node(value, key, env)}
      end,
      pairs
    )
  end

  defp rec_node(term, _key, _env) when is_descr(term) or is_rec_node(term), do: term
  defp rec_node(term, key, env), do: {key, term, env}

  ## Type variables
  #
  # A type with type variables at its top level is `{:type_variables, bdd}`,
  # where `bdd` is the outer decision diagram of "Implementing Set-Theoretic
  # Types", Section 4.5: its atoms are variables and its leaves are descrs
  # without top-level variables. A diagram is either `{:leaf, descr}` or
  # `{:node, variable, positive, negative}`, standing for
  # `(variable and positive) or (not variable and negative)`, with variables
  # in Erlang term order along every path. The `var_bdd_*` functions below
  # implement it.
  #
  # Variables below constructors are stored in the constructor as any other
  # type. A type without top-level variables keeps its usual representation,
  # so monomorphic code never meets the polymorphic one.
  #
  # Leaves may be gradual: the static and dynamic parts are kept per leaf, so
  # `:dynamic` never holds a polymorphic type and `dynamic()` floats up to
  # just below the variables.
  #
  # Connectives unfold recursive nodes before looking for top-level variables,
  # since the unfolding of a node may have some. Diagrams therefore never have
  # nodes as leaves, and comparing leaves pairwise is exact.
  #
  # The bare connectives only reduce diagrams structurally: emptiness checks
  # use them, and semantic simplification would start new emptiness checks
  # without the memo of the current one. The optimized connectives simplify.

  @doc """
  Creates a fresh type variable with the given display name.

  The identity of a variable is distinct from its display name, so calling
  this function twice creates two different variables. Reuse the returned
  value for repeated occurrences of the same variable.
  """
  def var(name) when is_atom(name) do
    identity = {:type_variable, :erlang.unique_integer([:positive, :monotonic]), name}
    {:type_variables, var_bdd_variable(identity, :term, @none)}
  end

  @doc """
  Returns the type variables that occur at the top level of a type.

  Variables below a tuple, map, list, function, or another constructor
  are not included. The result is syntactic: it may include variables
  that do not change the type, as types built with the bare operations
  are not simplified.
  """
  def top_vars(descr) do
    case unfold(descr) do
      {:type_variables, bdd} ->
        var_bdd_variables(bdd, MapSet.new())

      _ ->
        MapSet.new()
    end
  end

  # Wraps a diagram in a polymorphic descriptor.
  defp wrap_polymorphic({:leaf, descr}), do: descr
  defp wrap_polymorphic(bdd), do: {:type_variables, bdd}

  # Unwraps a polymorphic descriptor to a diagram.
  defp polymorphic_bdd({:type_variables, bdd}), do: bdd
  defp polymorphic_bdd(:term), do: var_bdd_leaf(:term)
  defp polymorphic_bdd(%{} = descr), do: var_bdd_leaf(descr)
  defp polymorphic_bdd(node), do: node |> unfold() |> polymorphic_bdd()

  # Lifts a set connective on descrs to diagrams. The arguments are unfolded.
  defp polymorphic_operation(left, right, leaf_operation) do
    var_bdd_operation(polymorphic_bdd(left), polymorphic_bdd(right), leaf_operation)
    |> wrap_polymorphic()
  end

  defp polymorphic_map_leaves({:type_variables, bdd}, fun),
    do: bdd |> var_bdd_map_leaves(fun) |> wrap_polymorphic()

  # Constructor-specific operations work on the monomorphic descriptor:
  # top-level variable tests are erased by unioning the leaves; variables
  # below constructors remain. The result contains the type, so lookups stay
  # sound, but an error such as `:badmap` for `x` is decided as if `x` were
  # `term()`.
  defp monomorphic_descr({:type_variables, bdd}) do
    var_bdd_union_leaves(bdd)
  end

  defp monomorphic({:type_variables, _} = descr), do: monomorphic_descr(descr)
  defp monomorphic(descr), do: descr

  defp simplify_polymorphic({:type_variables, bdd}),
    do: bdd |> simplify_polymorphic([]) |> wrap_polymorphic()

  defp simplify_polymorphic(descr), do: descr

  # Removes a test on a variable when one of its branches is equivalent to
  # the whole diagram, under the tests of the enclosing nodes.
  defp simplify_polymorphic({:leaf, _descr} = leaf, _context), do: leaf

  defp simplify_polymorphic({:node, variable, positive, negative}, context) do
    positive = simplify_polymorphic(positive, [{:positive, variable} | context])
    negative = simplify_polymorphic(negative, [{:negative, variable} | context])
    bdd = var_bdd_node(variable, positive, negative)
    in_context = polymorphic_with_context(bdd, context)

    cond do
      polymorphic_equivalent?(in_context, polymorphic_with_context(positive, context)) ->
        positive

      polymorphic_equivalent?(in_context, polymorphic_with_context(negative, context)) ->
        negative

      true ->
        bdd
    end
  end

  defp polymorphic_with_context(bdd, context) do
    :lists.foldl(
      fn
        {:positive, variable}, acc -> var_bdd_node(variable, acc, var_bdd_leaf(@none))
        {:negative, variable}, acc -> var_bdd_node(variable, var_bdd_leaf(@none), acc)
      end,
      bdd,
      context
    )
  end

  defp polymorphic_equivalent?(left, right) do
    var_bdd_all_pairs?(left, right, &subtype?/2) and var_bdd_all_pairs?(right, left, &subtype?/2)
  end

  defp var_bdd_leaf(descr), do: {:leaf, descr}

  defp var_bdd_variable(variable, top, bottom) do
    var_bdd_node(variable, var_bdd_leaf(top), var_bdd_leaf(bottom))
  end

  defp var_bdd_node(_variable, same, same), do: same
  defp var_bdd_node(variable, positive, negative), do: {:node, variable, positive, negative}

  defp var_bdd_map_leaves({:leaf, descr}, fun), do: var_bdd_leaf(fun.(descr))

  defp var_bdd_map_leaves({:node, variable, positive, negative}, fun) do
    var_bdd_node(variable, var_bdd_map_leaves(positive, fun), var_bdd_map_leaves(negative, fun))
  end

  # The union of the leaves of the diagram.
  defp var_bdd_union_leaves({:leaf, descr}), do: descr

  defp var_bdd_union_leaves({:node, _variable, positive, negative}),
    do: bare_union(var_bdd_union_leaves(positive), var_bdd_union_leaves(negative))

  # Whether `fun` holds for some leaf, or for every leaf. Both stop early.
  defp var_bdd_any_leaf?({:leaf, descr}, fun), do: fun.(descr)

  defp var_bdd_any_leaf?({:node, _variable, positive, negative}, fun),
    do: var_bdd_any_leaf?(positive, fun) or var_bdd_any_leaf?(negative, fun)

  defp var_bdd_all_leaves?({:leaf, descr}, fun), do: fun.(descr)

  defp var_bdd_all_leaves?({:node, _variable, positive, negative}, fun),
    do: var_bdd_all_leaves?(positive, fun) and var_bdd_all_leaves?(negative, fun)

  # The variables tested by the diagram, as a set of variable types.
  defp var_bdd_variables({:leaf, _descr}, acc), do: acc

  defp var_bdd_variables({:node, identity, positive, negative}, acc) do
    acc = MapSet.put(acc, {:type_variables, var_bdd_variable(identity, :term, @none)})
    acc = var_bdd_variables(positive, acc)
    var_bdd_variables(negative, acc)
  end

  # Checks `fun` on every pair of leaves reached by compatible paths, that is,
  # paths that do not test a variable with opposite signs. Since variables are
  # interpreted independently, `fun` decides a relation between the two
  # diagrams when it decides it between leaves.
  defp var_bdd_all_pairs?(left, right, fun) do
    memo_drop(var_bdd_all_pairs?(left, right, @empty_memo, &{fun.(&1, &2), &3}))
  end

  # The same, for a `fun` that takes the memo and returns it with its result.
  defp var_bdd_all_pairs?({:leaf, left}, {:leaf, right}, memo, fun), do: fun.(left, right, memo)

  defp var_bdd_all_pairs?({:node, _variable, positive, negative}, {:leaf, _} = right, memo, fun) do
    var_bdd_all_pairs?(positive, right, memo, fun)
    |> memo_and(&var_bdd_all_pairs?(negative, right, &1, fun))
  end

  defp var_bdd_all_pairs?({:leaf, _} = left, {:node, _variable, positive, negative}, memo, fun) do
    var_bdd_all_pairs?(left, positive, memo, fun)
    |> memo_and(&var_bdd_all_pairs?(left, negative, &1, fun))
  end

  defp var_bdd_all_pairs?(
         {:node, left_variable, left_positive, left_negative} = left,
         {:node, right_variable, right_positive, right_negative} = right,
         memo,
         fun
       ) do
    cond do
      left_variable < right_variable ->
        var_bdd_all_pairs?(left_positive, right, memo, fun)
        |> memo_and(&var_bdd_all_pairs?(left_negative, right, &1, fun))

      left_variable > right_variable ->
        var_bdd_all_pairs?(left, right_positive, memo, fun)
        |> memo_and(&var_bdd_all_pairs?(left, right_negative, &1, fun))

      true ->
        var_bdd_all_pairs?(left_positive, right_positive, memo, fun)
        |> memo_and(&var_bdd_all_pairs?(left_negative, right_negative, &1, fun))
    end
  end

  # The lines of the diagram as `{positive, negative, leaf}` triples.
  defp var_bdd_to_dnf(bdd), do: var_bdd_to_dnf(bdd, [], [], [])

  defp var_bdd_to_dnf({:leaf, descr}, positive, negative, acc) do
    [{Enum.reverse(positive), Enum.reverse(negative), descr} | acc]
  end

  defp var_bdd_to_dnf({:node, variable, positive, negative}, positives, negatives, acc) do
    acc = var_bdd_to_dnf(negative, positives, [variable | negatives], acc)
    var_bdd_to_dnf(positive, [variable | positives], negatives, acc)
  end

  # Applies a connective on descrs to every pair of leaves reached by
  # compatible paths.
  defp var_bdd_operation({:leaf, left}, {:leaf, right}, leaf_operation) do
    var_bdd_leaf(leaf_operation.(left, right))
  end

  defp var_bdd_operation(
         {:node, variable, positive, negative},
         {:leaf, _} = right,
         leaf_operation
       ) do
    var_bdd_node(
      variable,
      var_bdd_operation(positive, right, leaf_operation),
      var_bdd_operation(negative, right, leaf_operation)
    )
  end

  defp var_bdd_operation({:leaf, _} = left, {:node, variable, positive, negative}, leaf_operation) do
    var_bdd_node(
      variable,
      var_bdd_operation(left, positive, leaf_operation),
      var_bdd_operation(left, negative, leaf_operation)
    )
  end

  defp var_bdd_operation(
         {:node, left_variable, left_positive, left_negative} = left,
         {:node, right_variable, right_positive, right_negative} = right,
         leaf_operation
       ) do
    cond do
      left_variable < right_variable ->
        var_bdd_node(
          left_variable,
          var_bdd_operation(left_positive, right, leaf_operation),
          var_bdd_operation(left_negative, right, leaf_operation)
        )

      left_variable > right_variable ->
        var_bdd_node(
          right_variable,
          var_bdd_operation(left, right_positive, leaf_operation),
          var_bdd_operation(left, right_negative, leaf_operation)
        )

      true ->
        var_bdd_node(
          left_variable,
          var_bdd_operation(left_positive, right_positive, leaf_operation),
          var_bdd_operation(left_negative, right_negative, leaf_operation)
        )
    end
  end

  @doc """
  Gets the upper bound of a gradual type.

  This is the same as removing the gradual type.
  """
  def upper_bound(%{dynamic: dynamic}), do: dynamic
  def upper_bound({:type_variables, _} = descr), do: polymorphic_map_leaves(descr, &upper_bound/1)
  def upper_bound({_, _, _} = node), do: upper_bound(unfold(node))
  def upper_bound(static), do: static

  @doc """
  Gets the lower bound of a gradual type.

  This is the same as getting the static part.
  Note this is not generally safe and changes the representation of the type.
  """
  def lower_bound(:term), do: :term
  def lower_bound({_, _, _} = node), do: lower_bound(unfold(node))
  def lower_bound({:type_variables, _} = descr), do: polymorphic_map_leaves(descr, &lower_bound/1)
  def lower_bound(type), do: Map.delete(type, :dynamic)

  ## Function constructors

  @doc """
  The top function type.
  """
  def fun(), do: %{fun: @fun_top}

  @doc """
  Creates a function type with the given arguments and return type.

  ## Examples

      fun([integer()], atom())
      #=> (integer -> atom)

      fun([integer(), float()], boolean())
      #=> (integer, float -> boolean)
  """
  def fun(args, return) when is_list(args), do: fun_descr(args, return)

  @doc """
  Creates the top function type for the given arity.

  It is a supertype of all functions of the given arity.
  It is equivalent to the arrow whose `arity` arguments are `none()`
  and whose return is `term()`, such as `fun([none()], term())` for
  arity 1, which is how it is printed.

  This function cannot be applied to, unless it is made dynamic.

  ## Examples

      fun(1)
      #=> (none -> term)

      fun(2)
      #=> (none, none -> term)
  """
  def fun(arity) when is_integer(arity) and arity >= 0 do
    %{fun: {:union, %{arity => @fun_bdd_top}}}
  end

  @doc """
  Creates a function from non-overlapping function clauses.
  """
  def fun_from_non_overlapping_clauses([{args, return} | clauses]) do
    Enum.reduce(clauses, fun(args, return), fn {args, return}, acc ->
      bare_intersection(acc, fun(args, return))
    end)
  end

  @doc """
  Creates a function from overlapping function clauses.
  """
  def fun_from_inferred_clauses([{args, _return} | _] = args_clauses) do
    domain_clauses =
      Enum.reduce(args_clauses, [], fn {args, return}, acc ->
        domain = args |> Enum.map(&upper_bound/1) |> args_to_domain()
        return = upper_bound(return)
        pivot_overlapping_clause(domain, return, return, acc)
      end)

    funs =
      for {domain, _return, union} <- domain_clauses,
          args <- domain_to_args(domain),
          do: fun(args, dynamic(union))

    case funs do
      [] -> fun(length(args))
      [_ | _] -> Enum.reduce(funs, &bare_intersection/2)
    end
  end

  # If you have a function with multiple clauses, they may overlap,
  # and we need to find the correct return type. This can be done
  # in two different algorithms: a precise and a fast one.
  # Consider the inferred clauses:
  #
  #     (integer() or atom() -> :foo) and (integer() or float() -> :bar)
  #
  # The precise algorithm works by finding the intersections between
  # domains, assigning it the union, and then computing the leftovers
  # on each side. The trouble of this approach is that it builds
  # differences, which can be expensive, and can lead to several new
  # clauses. For example, the clause above would emit:
  #
  #     (integer() -> :foo or :bar) and (atom() -> :foo) and (float() -> :bar)
  #
  # Due to performance constraints, we chose the fast approach, which
  # leads to broad return types, but this is acceptable because we mark
  # all return types as dynamic anyway. Therefore we infer the type:
  #
  #     (integer() or atom() -> :foo or :bar) and (integer() or float() -> :foo or :bar)
  #
  defp pivot_overlapping_clause(domain, return, union, [{acc_domain, acc_return, acc_union} | acc]) do
    if disjoint?(domain, acc_domain) do
      [
        {acc_domain, acc_return, acc_union}
        | pivot_overlapping_clause(domain, return, union, acc)
      ]
    else
      [
        {acc_domain, acc_return, bare_union(return, acc_union)}
        | pivot_overlapping_clause(domain, return, bare_union(acc_return, union), acc)
      ]
    end
  end

  defp pivot_overlapping_clause(domain, return, union, []) do
    [{domain, return, union}]
  end

  @doc """
  Converts a list of arguments into a domain.

  Tuples represent function domains, using unions to combine parameters.

  Example: for functions (integer(), float() -> :ok) and (float(), integer() -> :error)
  domain isn't `{integer() or float(), integer() or float()}` as that would incorrectly
  accept `{float(), float()}`, instead it is `{integer(), float()} or {float(), integer()}`.
  """
  def args_to_domain(types) when is_list(types), do: tuple(types)

  @doc """
  Converts a list of arguments into a static domain.

  If a dynamic type is given, we get its upper bound.
  """
  def args_to_static_domain(types) when is_list(types) do
    %{tuple: tuple_new(:closed, Enum.map(types, &upper_bound/1))}
  end

  @doc """
  Converts the domain to a list of arguments.

  The domain is expected to be closed tuples. They may have complex negations
  which are then simplified to a union of positive tuple literals only.

  * For static tuple types: eliminates all negations from the DNF representation.

  * For gradual tuple types: processes both dynamic and static components separately,
    then combines them.

  """
  def domain_to_args(descr) do
    case unfold(descr) do
      {:type_variables, _} = descr -> descr |> monomorphic_descr() |> domain_to_args()
      descr -> domain_to_args_unfolded(descr)
    end
  end

  defp domain_to_args_unfolded(descr) do
    case :maps.take(:dynamic, descr) do
      :error ->
        unwrap_domain_tuple(descr, fn {:closed, elems} -> elems end)

      {dynamic, static} ->
        unwrap_domain_tuple(static, fn {:closed, elems} -> elems end) ++
          unwrap_domain_tuple(dynamic, fn {:closed, elems} -> Enum.map(elems, &dynamic/1) end)
    end
  end

  @doc """
  Converts the domain to a flatten list of arguments.
  """
  def domain_to_flat_args(domain, arity_or_args) do
    case domain_to_args(domain) do
      [] when is_integer(arity_or_args) -> List.duplicate(none(), arity_or_args)
      [] when is_list(arity_or_args) -> Enum.map(arity_or_args, fn _ -> none() end)
      args -> Enum.zip_with(args, fn types -> Enum.reduce(types, &bare_union/2) end)
    end
  end

  defp unwrap_domain_tuple(%{tuple: bdd} = descr, transform) when map_size(descr) == 1 do
    tuple_bdd_to_dnf_no_negations(bdd) |> Enum.map(transform)
  end

  defp unwrap_domain_tuple(descr, _transform) when descr == %{}, do: []

  ## Set operations

  @doc """
  Returns true if the type has a gradual part.
  """
  @compile {:inline, gradual?: 1}
  def gradual?(:term), do: false

  def gradual?(descr) do
    case unfold(descr) do
      {:type_variables, bdd} -> var_bdd_any_leaf?(bdd, &gradual?/1)
      descr -> is_map_key(descr, :dynamic)
    end
  end

  @doc """
  Returns true if the type only has a gradual part.
  """
  def only_gradual?(%{dynamic: _} = descr), do: map_size(descr) == 1
  def only_gradual?({_, _, _} = node), do: only_gradual?(unfold(node))

  def only_gradual?({:type_variables, bdd}),
    do: var_bdd_all_leaves?(bdd, &(empty?(&1) or only_gradual?(&1)))

  def only_gradual?(_), do: false

  @doc """
  Make a whole type dynamic.

  It is an optimized version of `bare_intersection(dynamic(), type)`.
  Recursive nodes are unfolded, so the dynamic part is never a node.
  """
  @compile {:inline, dynamic: 1}
  def dynamic(descr) do
    case descr do
      %{dynamic: dynamic} -> %{dynamic: dynamic}
      {_, _, _} = node -> dynamic(unfold(node))
      {:type_variables, _} -> polymorphic_map_leaves(descr, &dynamic/1)
      _ -> %{dynamic: descr}
    end
  end

  @compile {:inline, pop_dynamic: 1}
  defp pop_dynamic(:term), do: {:term, :term}

  defp pop_dynamic(descr) do
    case unfold(descr) do
      {:type_variables, _} = descr ->
        {polymorphic_map_leaves(descr, &elem(pop_dynamic(&1), 0)),
         polymorphic_map_leaves(descr, &elem(pop_dynamic(&1), 1))}

      descr ->
        Map.pop(descr, :dynamic, descr)
    end
  end

  # On each path, the static leaf and the dynamic leaf form one gradual leaf.
  defp put_dynamic(static, dynamic) when is_polymorphic(static) or is_polymorphic(dynamic),
    do: polymorphic_operation(static, dynamic, &put_dynamic/2)

  defp put_dynamic(:term, _dynamic), do: :term
  defp put_dynamic(static, dynamic) when static == dynamic, do: static
  defp put_dynamic(_static, dynamic) when dynamic == @none, do: @none
  defp put_dynamic(static, dynamic), do: Map.put(static, :dynamic, dynamic)

  defp split_dynamic(:term), do: {:term, :term, false}
  defp split_dynamic({_, _, _} = node), do: {node, node, false}

  defp split_dynamic({:type_variables, _} = descr) do
    {dynamic, static} = pop_dynamic(descr)
    {dynamic, static, gradual?(descr)}
  end

  defp split_dynamic(%{dynamic: dynamic} = descr),
    do: {dynamic, Map.delete(descr, :dynamic), true}

  defp split_dynamic(descr), do: {descr, descr, false}

  @compile {:inline, align_gradual: 2}
  # The arguments are already unfolded by the callers.
  defp align_gradual(left, right) do
    case {left, right} do
      {%{dynamic: _}, %{dynamic: _}} -> {left, right}
      {%{dynamic: _}, _} -> {left, Map.put(right, :dynamic, right)}
      {_, %{dynamic: _}} -> {Map.put(left, :dynamic, left), right}
      {_, _} -> {left, right}
    end
  end

  @doc """
  Computes the union of two descrs.
  """
  def bare_union(:term, _other), do: :term
  def bare_union(_other, :term), do: :term
  def bare_union(none, other) when none == @none, do: other
  def bare_union(other, none) when none == @none, do: other

  def bare_union(left, right) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      polymorphic_operation(left, right, &bare_union/2)
    else
      {left, right} = align_gradual(left, right)
      bare_union_static(left, right)
    end
  end

  @compile {:inline, bare_union_static: 2}
  defp bare_union_static(left, right) do
    symmetrical_merge(left, right, &bare_union/3)
  end

  defp bare_union(:atom, v1, v2), do: atom_union(v1, v2)
  defp bare_union(:bitmap, v1, v2), do: v1 ||| v2
  defp bare_union(:dynamic, v1, v2), do: dynamic_union(v1, v2, &bare_union/3)
  defp bare_union(:list, v1, v2), do: list_union(v1, v2)
  defp bare_union(:map, v1, v2), do: map_union(v1, v2)
  defp bare_union(:tuple, v1, v2), do: tuple_union(v1, v2)
  defp bare_union(:fun, v1, v2), do: fun_union(v1, v2)

  @doc """
  Computes the intersection of two descrs.
  """
  def bare_intersection(:term, other), do: other
  def bare_intersection(other, :term), do: other

  def bare_intersection(left, right) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      polymorphic_operation(left, right, &bare_intersection/2)
    else
      {left, right} = align_gradual(left, right)
      bare_intersection_static(left, right)
    end
  end

  @compile {:inline, bare_intersection_static: 2}
  defp bare_intersection_static(left, right) do
    symmetrical_intersection(left, right, &bare_intersection/3)
  end

  # Returning 0 from the callback is taken as none() for that subtype.
  defp bare_intersection(:atom, v1, v2), do: atom_intersection(v1, v2)
  defp bare_intersection(:bitmap, v1, v2), do: v1 &&& v2
  defp bare_intersection(:list, v1, v2), do: list_intersection(v1, v2)
  defp bare_intersection(:map, v1, v2), do: map_intersection(v1, v2)
  defp bare_intersection(:tuple, v1, v2), do: tuple_intersection(v1, v2)
  defp bare_intersection(:fun, v1, v2), do: fun_intersection(v1, v2)

  defp bare_intersection(:dynamic, v1, v2) do
    descr = dynamic_intersection(v1, v2, &bare_intersection/3)
    if descr == @none, do: 0, else: descr
  end

  @doc """
  Computes the difference between two types.
  """
  def bare_difference(_left, :term), do: @none
  def bare_difference(left, none) when none == @none, do: left

  def bare_difference(left, right) do
    left = if left == :term, do: :term, else: unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      polymorphic_operation(left, right, &bare_difference/2)
    else
      bare_difference_unfolded(left, right)
    end
  end

  defp bare_difference_unfolded(left, right) do
    if gradual?(left) or gradual?(right) do
      {left_dynamic, left_static} = pop_dynamic(left)
      {right_dynamic, right_static} = pop_dynamic(right)
      dynamic_part = bare_difference_static(left_dynamic, right_static)

      bare_difference_static(left_static, right_dynamic)
      |> put_dynamic(dynamic_part)
    else
      bare_difference_static(left, right)
    end
  end

  @compile {:inline, bare_difference_static: 2}
  defp bare_difference_static(left, right) do
    dynamic_difference(left, right, &bare_difference/3)
  end

  # Returning 0 from the callback is taken as none() for that subtype.
  defp bare_difference(:atom, v1, v2), do: atom_difference(v1, v2)
  defp bare_difference(:bitmap, v1, v2), do: v1 - (v1 &&& v2)
  defp bare_difference(:list, v1, v2), do: list_difference(v1, v2)
  defp bare_difference(:map, v1, v2), do: map_difference(v1, v2)
  defp bare_difference(:tuple, v1, v2), do: tuple_difference(v1, v2)
  defp bare_difference(:fun, v1, v2), do: fun_difference(v1, v2)

  @doc """
  Compute the negation of a type.
  """
  def bare_negation(:term), do: none()
  def bare_negation(descr), do: bare_difference(term(), descr)

  ## Memoized emptiness
  #
  # Emptiness checks are coinductive: a type is assumed empty while its own
  # emptiness is being checked. On recursive types, the same types are
  # reached again and again from different paths, so we memoize the results
  # following Algorithm 2 of "Implementing Set-Theoretic Types" (Laurent et al.).
  #
  # The memo is a map from keys to booleans, threaded through the emptiness
  # functions and returned with their results. Its keys are recursive nodes,
  # `[kind | bdd]` (see `empty_bdd_seen_key/2`) and `[{:disjoint, kind}, bdd1
  # | bdd2]` (see `bdd_disjoint?/4`). A key maps to `true` while it is being
  # checked (the coinductive assumption) and once it is found empty, and to
  # `false` once it is found non-empty.
  #
  # Both kinds of results may rely on an assumption still in progress, so
  # they are only final once the outermost check returns. Non-empty results
  # can rely on assumptions too, because some checks use emptiness
  # negatively: for example, a negative map or tuple whose fields look
  # disjoint from the positive ones is skipped (see `map_line_disjoint/6`
  # and `tuple_elements_meets/4`), which can only make a line non-empty.
  #
  # When the check of a key K finds it non-empty, the assumption that K is
  # empty was wrong, and so may be every result found since K was assumed.
  # Going back to the memo from when K was assumed drops all of them at
  # once, and K is then recorded as non-empty. Every result left in the memo
  # was therefore found under assumptions that still stand. This is also
  # the caching variant of Frisch's PhD thesis, as implemented in etylizer.
  #
  # The memo lives for one top-level check: `empty?/1`, `subtype?/2`,
  # `disjoint?/2`, and the internal callers that start from `@empty_memo`.

  @doc """
  Check if a type is empty.

  For gradual types, check that the upper bound (the dynamic part) is empty.
  Stop as soon as one non-empty component is found. Simpler components
  (bitmap, atom) are checked first for speed since, if they are present,
  the type is non-empty as we normalize then during construction.
  """
  def empty?(:term), do: false
  def empty?(%{} = descr), do: memo_drop(empty_seen?(descr, @empty_memo))
  def empty?({_, _, _} = node), do: memo_drop(empty_seen?(node, @empty_memo))
  def empty?({:type_variables, _} = descr), do: memo_drop(empty_seen?(descr, @empty_memo))

  defp memo_check(key, memo, check) do
    case memo do
      %{^key => result} ->
        {result, memo}

      %{} ->
        case check.(Map.put(memo, key, true)) do
          {true, inner} -> {true, inner}
          {false, _inner} -> {false, Map.put(memo, key, false)}
        end
    end
  end

  defp memo_drop({result, _memo}), do: result

  # Short-circuiting `and` and `or` over results that carry the memo.
  defp memo_and({true, memo}, fun), do: fun.(memo)
  defp memo_and({false, _memo} = result, _fun), do: result

  defp memo_or({true, _memo} = result, _fun), do: result
  defp memo_or({false, memo}, fun), do: fun.(memo)

  defp memo_not({result, memo}), do: {not result, memo}

  # Short-circuiting `:lists.all/2` and `:lists.any/2` threading the memo.
  defp memo_all([head | tail], memo, fun) do
    case fun.(head, memo) do
      {true, memo} -> memo_all(tail, memo, fun)
      {false, _memo} = result -> result
    end
  end

  defp memo_all([], memo, _fun), do: {true, memo}

  # Emptiness of every leaf of a diagram, threading the memo and stopping at
  # the first non-empty leaf.
  defp var_bdd_empty_seen?({:leaf, descr}, memo), do: empty_seen?(descr, memo)

  defp var_bdd_empty_seen?({:node, _variable, positive, negative}, memo) do
    case var_bdd_empty_seen?(positive, memo) do
      {true, memo} -> var_bdd_empty_seen?(negative, memo)
      {false, _memo} = result -> result
    end
  end

  defp memo_any([head | tail], memo, fun) do
    case fun.(head, memo) do
      {true, _memo} = result -> result
      {false, memo} -> memo_any(tail, memo, fun)
    end
  end

  defp memo_any([], memo, _fun), do: {false, memo}

  defp empty_seen?(:term, memo), do: {false, memo}

  # A type is empty for every interpretation of its top-level variables
  # if and only if all of its leaves are empty.
  defp empty_seen?({:type_variables, bdd}, memo), do: var_bdd_empty_seen?(bdd, memo)

  defp empty_seen?({_, _, _} = node, memo) do
    memo_check(node, memo, &empty_seen?(expand_node(node), &1))
  end

  defp empty_seen?(%{} = descr, memo) do
    case :maps.get(:dynamic, descr, descr) do
      :term ->
        {false, memo}

      value when value == @none ->
        {true, memo}

      descr ->
        if Map.has_key?(descr, :atom) or Map.has_key?(descr, :bitmap) do
          {false, memo}
        else
          memo_all([:tuple, :map, :list, :fun], memo, fn key, memo ->
            case descr do
              %{^key => value} -> empty_key?(key, value, memo)
              %{} -> {true, memo}
            end
          end)
        end
    end
  end

  defp empty_key?(:fun, value, memo), do: fun_empty?(value, memo)
  defp empty_key?(:map, value, memo), do: map_empty?(value, memo)
  defp empty_key?(:list, value, memo), do: list_empty?(value, memo)
  defp empty_key?(:tuple, value, memo), do: tuple_empty?(value, memo)
  defp empty_key?(_, _value, memo), do: {false, memo}

  @doc """
  Converts all floats or integers into numbers.

  Only types made of unions are converted, as widening a number
  under a negation or an intersection would shrink the type.
  In such cases, as well as for arbitrary recursive types, we return `term()`.
  Canonical homogeneous list closures are converted structurally.
  """
  def numberize_unions_or_term(:term), do: :term

  def numberize_unions_or_term(descr) do
    numberize(descr)
  catch
    :term -> :term
  end

  defp numberize(:term), do: :term

  defp numberize({_, {:list_closure, head, base}, _}) do
    list_closure_node(numberize(head), numberize(base))
  end

  defp numberize({_, _, _}), do: throw(:term)
  defp numberize({:type_variables, _} = descr), do: polymorphic_map_leaves(descr, &numberize/1)
  defp numberize(descr), do: numberize_each(descr, [:bitmap, :tuple, :map, :list, :dynamic])

  defp numberize_each(descr, [key | keys]) do
    case descr do
      %{^key => val} -> %{descr | key => numberize(key, val)}
      %{} -> descr
    end
    |> numberize_each(keys)
  end

  defp numberize_each(descr, []) do
    descr
  end

  defp numberize(:dynamic, descr), do: numberize(descr)
  defp numberize(:bitmap, bitmap) when (bitmap &&& @bit_number) != 0, do: bitmap ||| @bit_number
  defp numberize(:bitmap, bitmap), do: bitmap

  defp numberize(:map, bdd) do
    numberize_bdd(bdd, fn bdd_leaf(tag, fields) ->
      bdd_leaf_new(
        numberize_map_tag(tag),
        fields_map(fn _key, {value, optional?} -> {numberize(value), optional?} end, fields)
      )
    end)
  end

  defp numberize(:tuple, bdd) do
    numberize_bdd(bdd, fn bdd_leaf(tag, fields) ->
      bdd_leaf_new(tag, Enum.map(fields, &numberize/1))
    end)
  end

  defp numberize(:list, bdd) do
    numberize_bdd(bdd, fn bdd_leaf(:closed, [head, tail]) ->
      list_new(numberize(head), numberize(tail))
    end)
  end

  # Domain keys are compared exactly, only their values are converted.
  defp numberize_map_tag(domains) when is_list(domains),
    do: fields_map(fn _key, value -> numberize(value) end, domains)

  defp numberize_map_tag(tag), do: tag

  # Only leaves and unions, (leaf and top) or union, are supported.
  defp numberize_bdd(bdd, fun) do
    case bdd do
      :bdd_bot -> :bdd_bot
      :bdd_top -> :bdd_top
      bdd_leaf(_, _) = leaf -> fun.(leaf)
      {_, leaf, :bdd_top, union, :bdd_bot} -> bdd_union(fun.(leaf), numberize_bdd(union, fun))
      _ -> throw(:term)
    end
  end

  @doc """
  Returns if the type is a singleton.
  """
  def singleton?(:term), do: false
  def singleton?(descr), do: static_singleton?(upper_bound(descr))

  defp static_singleton?(:term), do: false
  defp static_singleton?({_, _, _}), do: false
  defp static_singleton?({:type_variables, _}), do: false
  defp static_singleton?(%{fun: _}), do: false

  defp static_singleton?(descr),
    do: each_singleton?(descr, [:atom, :bitmap, :map, :tuple, :list], false)

  defp each_singleton?(descr, [key | keys], acc) do
    case descr do
      %{^key => value} ->
        case each_singleton?(key, value) do
          true when acc == true -> false
          true -> each_singleton?(descr, keys, true)
          false -> false
          :empty -> each_singleton?(descr, keys, acc)
        end

      %{} ->
        each_singleton?(descr, keys, acc)
    end
  end

  defp each_singleton?(_descr, [], acc), do: acc

  # Implement for each type
  defp each_singleton?(:bitmap, bitmap), do: bitmap == @bit_empty_list

  defp each_singleton?(:atom, atoms), do: match?({:union, set} when map_size(set) == 1, atoms)

  defp each_singleton?(:list, bdd) do
    case tuple_bdd_to_dnf_no_negations(list_product_bdd(bdd)) do
      [] -> :empty
      [{:closed, [head, tail]}] -> static_singleton?(head) and static_singleton?(tail)
      _ -> false
    end
  end

  defp each_singleton?(:tuple, bdd) do
    case tuple_bdd_to_dnf_no_negations(bdd) do
      [] -> :empty
      [{:closed, entries}] -> Enum.all?(entries, &static_singleton?/1)
      _ -> false
    end
  end

  defp each_singleton?(:map, bdd) do
    case map_bdd_to_dnf_remove_empty(bdd) do
      [] ->
        :empty

      [{:closed, fields, _negs}] ->
        Enum.all?(fields_to_list(fields), fn {_, {v, optional?}} ->
          not optional? and static_singleton?(v)
        end)

      _ ->
        false
    end
  end

  @doc """
  Converts a descr to its quoted representation.

  ## Options

    * `:collapse_structs` - do not show struct fields that match
      their default type

    * `:type_variable_names` - a map from variable identities to the
      names to print. Computed from the type when not given
  """
  def to_quoted(descr, opts \\ []) do
    {recursive?, opts} =
      case Keyword.fetch(opts, :type_variable_names) do
        {:ok, _names} ->
          {contains_recur?(descr), opts}

        :error ->
          {recursive?, identities} = scan_to_quoted(descr, {false, %{}})
          {recursive?, Keyword.put(opts, :type_variable_names, type_variable_names(identities))}
      end

    recur =
      if recursive?,
        do: recursive_to_quoted(%{}),
        else: &non_recursive_to_quoted/2

    recur.(descr, opts)
  end

  defp non_recursive_to_quoted({_, {:list_closure, head, base}, _}, opts),
    do: list_closure_to_quoted(head, base, &non_recursive_to_quoted/2, opts)

  defp non_recursive_to_quoted({:type_variables, _} = descr, opts),
    do: polymorphic_to_quoted(descr, &non_recursive_to_quoted/2, opts)

  defp non_recursive_to_quoted(descr, opts) do
    if term_type?(descr) do
      {:term, [], []}
    else
      non_term_type_to_quoted(descr, &non_recursive_to_quoted/2, opts)
    end
  end

  # Print one unfolding under a binder; references to an enclosing node use its name.
  defp recursive_to_quoted(bound) do
    fn
      {_, _, _} = node, opts ->
        case bound do
          %{^node => name} ->
            {name, [], nil}

          %{} ->
            name = :"t#{map_size(bound) + 1}"
            recur = recursive_to_quoted(Map.put(bound, node, name))
            {:recur, [], [{name, [], nil}, recur.(expand_node(node), opts)]}
        end

      :term, _opts ->
        {:term, [], []}

      {:type_variables, _} = descr, opts ->
        polymorphic_to_quoted(descr, recursive_to_quoted(bound), opts)

      descr, opts ->
        # Keep recursive bindings and explicit gradual bounds on the raw path.
        if contains_recur?(descr) or is_map_key(descr, :dynamic) do
          recursive_descr_to_quoted(descr, recursive_to_quoted(bound), opts)
        else
          non_recursive_to_quoted(descr, opts)
        end
    end
  end

  # Find recursive nodes without unfolding them. This walks every subterm,
  # including BDD leaves, which are 3-tuples too, so the checks are strict.
  # Leaves are also tagged by an integer hash, such as {hash, args, return}
  # for functions and {hash, :closed, [head, tail]} for lists, but the term of
  # a node is always syntax, a tuple tagged by an atom, such as {:var, name}.
  # List closures are nodes too, but they print as lists, so only their
  # components are searched.
  defp contains_recur?({_, {:list_closure, head, base}, _}),
    do: contains_recur?(head) or contains_recur?(base)

  defp contains_recur?({key, term, env})
       when is_integer(key) and is_tuple(term) and is_atom(elem(term, 0)) and is_map(env),
       do: true

  defp contains_recur?(term) when is_map(term),
    do:
      Enum.any?(Map.to_list(term), fn {key, value} ->
        contains_recur?(key) or contains_recur?(value)
      end)

  defp contains_recur?(term) when is_tuple(term),
    do: term |> Tuple.to_list() |> Enum.any?(&contains_recur?/1)

  defp contains_recur?([head | tail]), do: contains_recur?(head) or contains_recur?(tail)
  defp contains_recur?(_term), do: false

  # One walk over the raw term before printing: it finds whether there are
  # recursive nodes, as `contains_recur?/1` does, and collects the identities
  # of type variables. Identities are stored literally in diagrams, also in the
  # equations of recursive nodes, so nothing needs to be unfolded.
  defp scan_to_quoted({_, {:list_closure, head, base}, _}, acc),
    do: scan_to_quoted(base, scan_to_quoted(head, acc))

  defp scan_to_quoted({:type_variable, id, name} = identity, {recursive?, identities})
       when is_integer(id) and is_atom(name),
       do: {recursive?, Map.put(identities, identity, true)}

  defp scan_to_quoted({key, term, env}, {_recursive?, identities})
       when is_integer(key) and is_tuple(term) and is_atom(elem(term, 0)) and is_map(env),
       do: scan_to_quoted(env, scan_to_quoted(term, {true, identities}))

  defp scan_to_quoted(term, acc) when is_map(term),
    do: :maps.fold(fn k, v, acc -> scan_to_quoted(v, scan_to_quoted(k, acc)) end, acc, term)

  defp scan_to_quoted(term, acc) when is_tuple(term),
    do: scan_to_quoted(Tuple.to_list(term), acc)

  defp scan_to_quoted([head | tail], acc), do: scan_to_quoted(tail, scan_to_quoted(head, acc))
  defp scan_to_quoted(_term, acc), do: acc

  # Print stored fields directly; combining recursive field types can loop.
  # Keep both parts of types such as integer() or dynamic(term()).
  defp recursive_descr_to_quoted(descr, recur, opts) do
    {dynamic, static} = Map.pop(descr, :dynamic, @none)
    dynamic = if dynamic == @none, do: [], else: [{:dynamic, [], [recur.(dynamic, opts)]}]

    static =
      Enum.flat_map(Map.to_list(static), fn {key, value} ->
        recursive_component_to_quoted(key, value, recur, opts)
      end)

    quoted_union(dynamic ++ Enum.sort(static))
  end

  defp recursive_component_to_quoted(:fun, {tag, bdds}, recur, opts) do
    parts =
      Enum.flat_map(Map.to_list(bdds), fn {arity, bdd} ->
        arity = {:__block__, [token: Integer.to_string(arity)], [arity]}

        boolean_to_quoted(bdd, {:fun, [], [arity]}, fn literal ->
          recursive_literal_to_quoted(:fun, literal, recur, opts)
        end)
      end)

    case {tag, parts} do
      {:union, _} -> parts
      {:negation, []} -> [{:fun, [], []}]
      {:negation, _} -> [{:and, [], [{:fun, [], []}, {:not, [], [quoted_union(parts)]}]}]
    end
  end

  defp recursive_component_to_quoted(key, bdd, recur, opts) when key in [:tuple, :map, :list] do
    all_values =
      case key do
        :tuple -> tuple_fields_to_quoted(:open, [], recur, opts)
        :map -> {:map, [], []}
        :list -> {:non_empty_list, [], [{:term, [], []}, {:term, [], []}]}
      end

    boolean_to_quoted(bdd, all_values, &recursive_literal_to_quoted(key, &1, recur, opts))
  end

  defp recursive_component_to_quoted(key, value, recur, opts),
    do: to_quoted(key, value, recur, opts)

  defp recursive_literal_to_quoted(:tuple, bdd_leaf(tag, elements), recur, opts),
    do: tuple_fields_to_quoted(tag, elements, recur, opts)

  defp recursive_literal_to_quoted(:map, bdd_leaf(tag, fields), recur, opts) do
    keyword? = Inspect.List.keyword?(fields)

    regular =
      Enum.map(fields, fn {key, {type, optional?}} ->
        key =
          if keyword?, do: {:__block__, [format: :keyword], [key]}, else: literal_to_quoted(key)

        value = recur.(type, opts)
        {key, if(optional?, do: {:if_set, [], [value]}, else: value)}
      end)

    fields =
      case tag do
        :closed ->
          regular

        :open ->
          [{:..., [], nil} | regular]

        domains ->
          Enum.map(fields_to_list(domains), fn {key, type} ->
            {map_domain_key_to_quoted(key), recur.(type, opts)}
          end) ++ regular
      end

    {:%{}, [], fields}
  end

  defp recursive_literal_to_quoted(:list, literal, recur, opts),
    do: list_literal_to_quoted(literal, recur, opts)

  defp recursive_literal_to_quoted(:fun, bdd_leaf(args, return), recur, opts),
    do: {:__block__, [], [[{:->, [], [Enum.map(args, &recur.(&1, opts)), recur.(return, opts)]}]]}

  defp boolean_to_quoted(bdd, all_values, literal_to_quoted) do
    Enum.map(bdd_to_dnf(bdd), fn {pos, negs} ->
      positive =
        case Enum.map(pos, literal_to_quoted) do
          [] -> all_values
          parts -> Enum.reduce(parts, &{:and, [], [&2, &1]})
        end

      Enum.reduce(negs, positive, fn literal, acc ->
        {:and, [], [acc, {:not, [], [literal_to_quoted.(literal)]}]}
      end)
    end)
  end

  defp quoted_union([]), do: {:none, [], []}
  defp quoted_union(parts), do: Enum.reduce(parts, &{:or, [], [&2, &1]})

  defp non_term_type_to_quoted(descr, recur, opts) do
    {dynamic, static, extra} =
      case :maps.take(:dynamic, descr) do
        :error ->
          {%{}, descr, []}

        {:term, static} ->
          {:term, static, []}

        {dynamic, static} ->
          cond do
            # Computing term_type?(bare_difference(dynamic, static)) can be
            # expensive, so we check for term type before hand and check
            # for :term exclusively in dynamic_to_quoted/3.
            term_type?(dynamic) ->
              {:term, static, []}

            # We need to check for quoted here before we compute the difference below
            quoted = maybe_negated_term_type_to_quoted(static, recur, opts) ->
              {dynamic, %{}, [quoted]}

            # Denormalize functions (only unions) before we do the difference
            true ->
              {static, dynamic, extra} = fun_denormalize(static, dynamic, recur, opts)
              {bare_difference(dynamic, static), static, extra}
          end
      end

    {static, extra} =
      if quoted = maybe_negated_term_type_to_quoted(static, recur, opts) do
        {%{}, [quoted | extra]}
      else
        {static, extra}
      end

    # Dynamic always come first for visibility
    unions =
      to_quoted(:dynamic, dynamic, recur, opts) ++
        static_non_term_type_to_quoted(static, extra, recur, opts)

    case unions do
      [] -> {:none, [], []}
      unions -> Enum.reduce(unions, &{:or, [], [&2, &1]})
    end
  end

  defp static_non_term_type_to_quoted(static, extra, recur, opts) do
    # Merge empty list and list together if they both exist
    {extra, static} =
      case static do
        %{list: list, bitmap: bitmap} when (bitmap &&& @bit_empty_list) != 0 ->
          static =
            static
            |> Map.delete(:list)
            |> Map.replace!(:bitmap, bitmap - @bit_empty_list)

          {list_to_quoted(list, true, recur, opts) ++ extra, static}

        %{} ->
          {extra, static}
      end

    Enum.sort(
      extra ++
        Enum.flat_map(Map.to_list(static), fn {key, value} ->
          to_quoted(key, value, recur, opts)
        end)
    )
  end

  defp to_quoted(:atom, val, _recur, _opts), do: atom_to_quoted(val)
  defp to_quoted(:bitmap, val, _recur, _opts), do: bitmap_to_quoted(val)
  defp to_quoted(:dynamic, descr, recur, opts), do: dynamic_to_quoted(descr, recur, opts)
  defp to_quoted(:map, bdd, recur, opts), do: map_to_quoted(bdd, recur, opts)
  defp to_quoted(:list, bdd, recur, opts), do: list_to_quoted(bdd, false, recur, opts)
  defp to_quoted(:tuple, bdd, recur, opts), do: tuple_to_quoted(bdd, recur, opts)
  defp to_quoted(:fun, bdd, recur, opts), do: fun_to_quoted(bdd, recur, opts)

  # Each line of the diagram prints as its variable literals and its leaf.
  defp polymorphic_to_quoted({:type_variables, bdd}, recur, opts) do
    bdd
    |> var_bdd_to_dnf()
    |> Enum.reject(fn {_positive, _negative, descr} -> empty?(descr) end)
    |> Enum.map(fn {positive, negative, descr} ->
      variables =
        Enum.map(positive, &variable_to_quoted(&1, opts)) ++
          Enum.map(negative, &{:not, [], [variable_to_quoted(&1, opts)]})

      factors = if term_type?(descr), do: variables, else: variables ++ [recur.(descr, opts)]

      case factors do
        [] -> {:term, [], []}
        [quoted | quoted_types] -> Enum.reduce(quoted_types, quoted, &{:and, [], [&2, &1]})
      end
    end)
    |> case do
      [] -> {:none, [], []}
      [quoted | quoted_types] -> Enum.reduce(quoted_types, quoted, &{:or, [], [&2, &1]})
    end
  end

  defp variable_to_quoted(identity, opts) do
    name = opts |> Keyword.fetch!(:type_variable_names) |> Map.fetch!(identity)
    {name, [], nil}
  end

  # Display names are kept when they are unambiguous. Variables that share a
  # display name are numbered by their position in the type, so printing
  # creates a bounded set of atoms.
  defp type_variable_names(identities) do
    identities = identities |> Map.keys() |> Enum.sort()
    frequencies = Enum.frequencies_by(identities, &elem(&1, 2))

    {names, _used, _counters} =
      Enum.reduce(identities, {%{}, %{}, %{}}, fn
        {:type_variable, _id, display_name} = identity, {names, used, counters} ->
          string = Atom.to_string(display_name)

          {preferred, counters} =
            if Map.fetch!(frequencies, display_name) > 1 do
              count = Map.get(counters, string, 0) + 1
              {"#{string}__#{count}", Map.put(counters, string, count)}
            else
              {string, counters}
            end

          rendered = unique_type_variable_name(preferred, used, 2)

          {Map.put(names, identity, String.to_atom(rendered)), Map.put(used, rendered, true),
           counters}
      end)

    names
  end

  defp unique_type_variable_name(name, used, suffix) do
    if is_map_key(used, name),
      do: unique_type_variable_name("#{name}__#{suffix}", used, suffix + 1),
      else: name
  end

  defp maybe_negated_term_type_to_quoted(static, recur, opts) do
    if print_as_negated_type?(static) do
      static
      |> bare_negation()
      |> unfold()
      |> static_non_term_type_to_quoted([], recur, opts)
      |> case do
        [] ->
          nil

        [head | tail] ->
          Enum.reduce(tail, {:not, [], [head]}, &{:and, [], [&2, {:not, [], [&1]}]})
      end
    end
  end

  # Unions would be printed as negations within negations
  defp print_as_negated_type?(%{atom: {:union, _}}), do: false
  defp print_as_negated_type?(%{fun: {:union, _}}), do: false

  defp print_as_negated_type?(descr) do
    # In here we compute the score of negations.
    # If we have more than 6, we print it as a negated type.
    result =
      Enum.sum_by(Map.to_list(descr), fn
        {:tuple, bdd} -> print_as_negated_bdd(bdd, @tuple_top)
        {:map, bdd} -> print_as_negated_bdd(bdd, @map_top)
        {:list, bdd} -> print_as_negated_bdd(bdd, @non_empty_list_top)
        {:bitmap, bitmap} -> Integer.popcount(bitmap)
        {:atom, {:union, _}} -> -100
        {:fun, {:union, _}} -> -100
        {_, _} -> 1
      end)

    result > 8
  end

  # A bdd leaf can be trivially printed in negated format
  # but we don't count it towards the amount of negatives.
  defp print_as_negated_bdd(top, top), do: 1
  defp print_as_negated_bdd(bdd_leaf(_, _), _top), do: 0
  defp print_as_negated_bdd(bdd, top), do: if(negated_bdd?(bdd, top), do: 1, else: -100)

  defp negated_bdd?({_, top, bdd, :bdd_bot, :bdd_bot}, top),
    do: negated_bdd?(bdd, top)

  defp negated_bdd?({_, _, :bdd_bot, :bdd_bot, bdd}, top),
    do: bdd in [:bdd_top, top] or negated_bdd?(bdd, top)

  defp negated_bdd?(_, _), do: false

  @doc """
  Converts a descr to its quoted string representation.

  ## Options

    * `:collapse_structs` - do not show struct fields that match
      their default type
  """
  def to_quoted_string(descr, opts \\ []) do
    descr
    |> to_quoted(opts)
    |> Code.Formatter.to_algebra()
    |> Inspect.Algebra.format(98)
    |> IO.iodata_to_binary()
  end

  ## Type relations

  @doc """
  Check if a type is a subtype of another.

  If     `left  = (left_dyn  and dynamic()) or left_static`
  and    `right = (right_dyn and dynamic()) or right_static`

  then the gradual subtyping relation defined in Definition 6.5 page 125 of
  the thesis https://vlanvin.fr/papers/thesis.pdf is:

  `left <= right` if and only if
    - `left_static <= right_static`
    - `left_dyn <= right_dyn`

  Because of the dynamic/static invariant in the `descr`, subtyping can be
  simplified in several cases according to which type is gradual or not.
  """
  def subtype?(left, right) do
    memo_drop(subtype?(left, right, @empty_memo))
  end

  defp subtype?(left, right, memo) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      var_bdd_all_pairs?(polymorphic_bdd(left), polymorphic_bdd(right), memo, &subtype?/3)
    else
      subtype_unfolded?(left, right, memo)
    end
  end

  defp subtype_unfolded?(left, right, memo) do
    is_grad_left = gradual?(left)
    is_grad_right = gradual?(right)

    cond do
      is_grad_left and not is_grad_right ->
        left_dynamic = Map.get(left, :dynamic)
        subtype_static?(left_dynamic, right, memo)

      is_grad_right and not is_grad_left ->
        right_static = Map.delete(right, :dynamic)
        subtype_static?(left, right_static, memo)

      true ->
        subtype_static?(left, right, memo)
    end
  end

  defp subtype_static?(left, right), do: memo_drop(subtype_static?(left, right, @empty_memo))
  defp subtype_static?(same, same, memo), do: {true, memo}

  defp subtype_static?(left, right, memo) when is_polymorphic(left) or is_polymorphic(right),
    do:
      var_bdd_all_pairs?(polymorphic_bdd(left), polymorphic_bdd(right), memo, &subtype_static?/3)

  defp subtype_static?(left, right, memo), do: empty_difference_subtype?(left, right, memo)

  # This function is designed to compute the difference during subtyping efficiently.
  # Do not use it for anything else.
  defp empty_difference_subtype?(%{dynamic: dyn_left} = left, %{dynamic: dyn_right} = right, memo) do
    # Dynamic will either exist on both sides or on none
    empty_difference_subtype?(dyn_left, dyn_right, memo)
    |> memo_and(
      &empty_difference_subtype?(Map.delete(left, :dynamic), Map.delete(right, :dynamic), &1)
    )
  end

  defp empty_difference_subtype?(_left, :term, memo), do: {true, memo}

  defp empty_difference_subtype?(left, right, memo) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      empty_seen?(bare_difference(left, right), memo)
    else
      iterator_empty_difference_subtype?(:maps.next(:maps.iterator(left)), right, memo)
    end
  end

  defp iterator_empty_difference_subtype?({key, v1, iterator}, map, memo) do
    case map do
      %{^key => v2} ->
        value = bare_difference(key, v1, v2)

        if value in @empty_difference,
          do: {true, memo},
          else: empty_key?(key, value, memo)

      %{} ->
        empty_key?(key, v1, memo)
    end
    |> memo_and(&iterator_empty_difference_subtype?(:maps.next(iterator), map, &1))
  end

  defp iterator_empty_difference_subtype?(:none, _map, memo), do: {true, memo}

  @doc """
  Check if a type is equal to another.

  It is currently not optimized. Only to be used in tests.
  """
  def equal?(left, right) do
    left == right or (subtype?(left, right) and subtype?(right, left))
  end

  @doc """
  Check if two types are disjoint.

  This reimplements bare_intersection/2 but aborts as soon as it finds
  a non-empty part.
  """
  def disjoint?(:term, other), do: empty?(other)
  def disjoint?(other, :term), do: empty?(other)
  def disjoint?(%{dynamic: :term}, other), do: empty?(other)
  def disjoint?(other, %{dynamic: :term}), do: empty?(other)

  # Two gradual types are disjoint if their upper bounds are disjoint.
  def disjoint?(left, right) do
    left_upper = left |> upper_bound() |> unfold()
    right_upper = right |> upper_bound() |> unfold()

    if is_polymorphic(left_upper) or is_polymorphic(right_upper) do
      var_bdd_all_pairs?(polymorphic_bdd(left_upper), polymorphic_bdd(right_upper), &disjoint?/2)
    else
      not non_disjoint_intersection?(left_upper, right_upper)
    end
  end

  @doc """
  Checks if a type is a compatible subtype of another.

  If `input_type` has a static part (i.e., values that are known to appear and
  need to be handled), then to be compatible it should be a subtype of the
  dynamic part of `expected_type` (that is, the largest allowed type at
  runtime).

  If `input_type` is a dynamic type, then we check that the two can intersect
  at runtime, i.e. it is possible to get valid inputs at runtime.

  The function is used, in gradual mode, to type an operator that expects a given
  type. For instance, `+` expects `integer() or float()` inputs. Compatible inputs
  include `dynamic()`, `integer()`, but also `dynamic() and (integer() or atom())`.
  Incompatible subtypes include `integer() or list()`, `dynamic() and atom()`.
  """
  def compatible?(left, right) do
    {left_dynamic, left_static} = pop_dynamic(left)

    right_dynamic = upper_bound(right)

    if empty?(left_static) do
      not disjoint?(left_dynamic, right_dynamic)
    else
      subtype_static?(left_static, right_dynamic)
    end
  end

  @doc """
  Returns the intersection between two types
  only if they are compatible. Otherwise returns `:error`.

  This finds the optimized intersection between the arguments and the
  domain of a function. It is used to refine dynamic types as we traverse
  the program.
  """
  def compatible_intersection(other, :term) do
    if empty?(other) do
      {:error, other}
    else
      {:ok, other}
    end
  end

  def compatible_intersection(left, right) do
    {left_dynamic, left_static} = pop_dynamic(left)

    right_dynamic = upper_bound(right)

    cond do
      empty?(left_static) ->
        dynamic = opt_intersection(left_dynamic, right_dynamic)
        if empty?(dynamic), do: {:error, left}, else: {:ok, dynamic(dynamic)}

      subtype_static?(left_static, right_dynamic) ->
        dynamic = opt_intersection(left_dynamic, right_dynamic)
        {:ok, opt_union(dynamic(dynamic), left_static)}

      true ->
        {:error, left}
    end
  end

  @doc """
  Optimized version of `subtype?(term(), lower_bound(type))`.
  """
  def term_type?(:term), do: true
  def term_type?(descr), do: subtype_static?(unfolded_term(), lower_bound(descr))

  @doc """
  Optimized version of `not empty?(bare_intersection(empty_list(), type))`.
  """
  def empty_list_type?(:term), do: true
  def empty_list_type?(%{dynamic: :term}), do: true

  def empty_list_type?(%{dynamic: %{bitmap: bitmap}}) when (bitmap &&& @bit_empty_list) != 0,
    do: true

  def empty_list_type?(%{bitmap: bitmap}) when (bitmap &&& @bit_empty_list) != 0, do: true
  def empty_list_type?({_, _, _} = node), do: empty_list_type?(unfold(node))
  def empty_list_type?({:type_variables, _} = descr), do: not disjoint?(empty_list(), descr)
  def empty_list_type?(_), do: false

  @doc """
  Optimized version of `not empty?(bare_intersection(float(), type))`.
  """
  def float_type?(:term), do: true
  def float_type?(%{dynamic: :term}), do: true
  def float_type?(%{dynamic: %{bitmap: bitmap}}) when (bitmap &&& @bit_float) != 0, do: true
  def float_type?(%{bitmap: bitmap}) when (bitmap &&& @bit_float) != 0, do: true
  def float_type?({:type_variables, _} = descr), do: float_type?(monomorphic_descr(descr))
  def float_type?({_, _, _} = node), do: float_type?(unfold(node))
  def float_type?(_), do: false

  @doc """
  Optimized version of `not empty?(bare_intersection(bitstring(), type))`.
  """
  def bitstring_type?(:term), do: true
  def bitstring_type?(%{dynamic: :term}), do: true

  def bitstring_type?(%{dynamic: %{bitmap: bitmap}}) when (bitmap &&& @bit_bitstring) != 0,
    do: true

  def bitstring_type?(%{bitmap: bitmap}) when (bitmap &&& @bit_bitstring) != 0, do: true
  def bitstring_type?({_, _, _} = node), do: bitstring_type?(unfold(node))
  def bitstring_type?({:type_variables, _} = descr), do: not disjoint?(bitstring(), descr)
  def bitstring_type?(_), do: false

  @doc """
  Optimized version of `not empty?(bare_intersection(bare_difference(bitstring(), binary()), type))`.

  Notice that this does not mean it is not a binary.
  It only means the bitstring bit is up, regardless of the binary bit.
  """
  def bitstring_no_binary_type?(:term), do: true
  def bitstring_no_binary_type?(%{dynamic: :term}), do: true

  def bitstring_no_binary_type?(%{dynamic: %{bitmap: bitmap}})
      when (bitmap &&& @bit_bitstring_no_binary) != 0,
      do: true

  def bitstring_no_binary_type?(%{bitmap: bitmap})
      when (bitmap &&& @bit_bitstring_no_binary) != 0,
      do: true

  def bitstring_no_binary_type?({:type_variables, _} = descr),
    do: not disjoint?(bitstring_no_binary(), descr)

  def bitstring_no_binary_type?({_, _, _} = node),
    do: bitstring_no_binary_type?(unfold(node))

  def bitstring_no_binary_type?(_), do: false

  ## Bitmaps

  defp bitmap_to_quoted(val) do
    pairs =
      [
        empty_list: @bit_empty_list,
        integer: @bit_integer,
        float: @bit_float,
        pid: @bit_pid,
        port: @bit_port,
        reference: @bit_reference
      ]

    quoted =
      for {type, mask} <- pairs,
          (mask &&& val) !== 0,
          do: {type, [], []}

    case val &&& @bit_bitstring do
      0 -> quoted
      1 -> [{:binary, [], []} | quoted]
      2 -> [{:and, [], [{:bitstring, [], []}, {:not, [], [{:binary, [], []}]}]} | quoted]
      3 -> [{:bitstring, [], []} | quoted]
    end
  end

  ## Atoms

  # The atom component of a type consists of pairs `{tag, set}` where `set` is a
  # set of atoms.
  # If `tag = :union` the pair represents the union of the atoms in `set`.
  # Else, if `tag = :negation`, it represents every atom except those in `set`.
  #
  # Example:
  #   - `{:union, :sets.from_list([:a, :b])}` represents type `:a or :b`
  #   - `{:negation, :sets.from_list([:c, :d])}` represents type `atom() \ (:c or :d)
  #
  # `{:negation, :sets.new()}` is the `atom()` top type, as it is the difference
  # of `atom()` with an empty list.
  #
  # `{:union, :sets.new()}` is the empty type for atoms, as it is the union of
  # an empty list of atoms. It is simplified to `0` in set operations, and the key
  # is removed from the map.

  @doc """
  Compute the booleaness of an element.

  It is either `:none`, `:maybe_both`, `{true, :always}`, `{false, :always}`,
  `{true, :maybe}` (therefore never false), or `{false, :maybe}` (therefore
  never true).

  This is an optimization against checking if a term is
  not disjoint on either true or false.
  """
  def booleaness(:term), do: :maybe_both

  def booleaness(descr) do
    descr = descr |> upper_bound() |> monomorphic()

    case descr do
      :term ->
        :maybe_both

      %{atom: {:union, %{true: _, false: _}}} ->
        :maybe_both

      %{atom: {:union, %{true: _} = union}} when map_size(descr) == 1 and map_size(union) == 1 ->
        {true, :always}

      %{atom: {:union, %{false: _} = union}} when map_size(descr) == 1 and map_size(union) == 1 ->
        {false, :always}

      %{atom: {:union, %{true: _}}} ->
        {true, :maybe}

      %{atom: {:union, %{false: _}}} ->
        {false, :maybe}

      %{atom: {:union, _}} ->
        :none

      %{atom: {:negation, %{true: _, false: _}}} ->
        :none

      %{atom: {:negation, %{true: _}}} ->
        {false, :maybe}

      %{atom: {:negation, %{false: _}}} ->
        {true, :maybe}

      %{atom: {:negation, _}} ->
        :maybe_both

      _ ->
        :none
    end
  end

  @false_or_nil_atoms [
    :sets.from_list([false, nil], version: 2),
    :sets.from_list([nil], version: 2),
    :sets.from_list([false], version: 2)
  ]

  @doc """
  Compute the truthiness of an element.

  It is either :undefined, :always_true, or :always_false.
  """
  def truthiness(:term), do: :undefined

  def truthiness(descr) do
    descr = descr |> upper_bound() |> monomorphic()

    case descr do
      :term ->
        :undefined

      %{atom: {:union, set}} when set in @false_or_nil_atoms ->
        cond do
          map_size(descr) == 1 -> :always_false
          empty?(Map.delete(descr, :atom)) -> :always_false
          true -> :undefined
        end

      %{atom: {:union, set}} when not is_map_key(set, false) and not is_map_key(set, nil) ->
        :always_true

      %{atom: {:negation, %{nil => _, false => _}}} ->
        :always_true

      %{atom: _} ->
        :undefined

      _ when map_size(descr) == 0 ->
        :undefined

      descr ->
        if empty?(descr), do: :undefined, else: :always_true
    end
  end

  @doc """
  Returns a set of all known atoms.

  Returns `{:finite or :infinite, known_set}` if it is an atom,
  `:error` otherwise. Notice `known_set` may be empty in infinite
  cases, due to negations.
  """
  def atom_fetch(:term), do: :error
  def atom_fetch({_, _, _} = node), do: atom_fetch(unfold(node))
  def atom_fetch({:type_variables, _} = descr), do: atom_fetch(monomorphic_descr(descr))

  def atom_fetch(%{} = descr) do
    {static_or_dynamic, static} = pop_dynamic(descr)

    if atom_only?(static) do
      case static_or_dynamic do
        :term -> {:infinite, []}
        %{atom: {:union, set}} -> {:finite, :sets.to_list(set)}
        %{atom: {:negation, set}} -> {:infinite, :sets.to_list(set)}
        %{} -> :error
      end
    else
      :error
    end
  end

  defp atom_only?(descr), do: empty?(Map.delete(descr, :atom))
  defp atom_new(as) when is_list(as), do: {:union, :sets.from_list(as, version: 2)}

  defp atom_intersection({tag1, s1}, {tag2, s2}) do
    {tag, s} =
      case {tag1, tag2} do
        {:union, :union} -> {:union, :sets.intersection(s1, s2)}
        {:negation, :negation} -> {:negation, :sets.union(s1, s2)}
        {:union, :negation} -> {:union, :sets.subtract(s1, s2)}
        {:negation, :union} -> {:union, :sets.subtract(s2, s1)}
      end

    if tag == :union and :sets.size(s) == 0, do: 0, else: {tag, s}
  end

  defp atom_union({:union, s1}, {:union, s2}), do: {:union, :sets.union(s1, s2)}
  defp atom_union({:negation, s1}, {:negation, s2}), do: {:negation, :sets.intersection(s1, s2)}
  defp atom_union({:union, s1}, {:negation, s2}), do: {:negation, :sets.subtract(s2, s1)}
  defp atom_union({:negation, s1}, {:union, s2}), do: {:negation, :sets.subtract(s1, s2)}

  defp atom_difference({tag1, s1}, {tag2, s2}) do
    {tag, s} =
      case {tag1, tag2} do
        {:union, :union} -> {:union, :sets.subtract(s1, s2)}
        {:negation, :negation} -> {:union, :sets.subtract(s2, s1)}
        {:union, :negation} -> {:union, :sets.intersection(s1, s2)}
        {:negation, :union} -> {:negation, :sets.union(s1, s2)}
      end

    if tag == :union and :sets.size(s) == 0, do: 0, else: {tag, s}
  end

  defp literal_to_quoted(lit) do
    if is_atom(lit) and Macro.classify_atom(lit) == :alias do
      segments =
        case Atom.to_string(lit) do
          "Elixir" ->
            [:"Elixir"]

          "Elixir." <> segments ->
            segments
            |> String.split(".")
            |> Enum.map(&String.to_unsafe_atom/1)
        end

      {:__aliases__, [], segments}
    else
      {:__block__, [], [lit]}
    end
  end

  defp atom_to_quoted({:union, a}) do
    if :sets.is_subset(@boolset, a) do
      entries =
        :sets.subtract(a, @boolset)
        |> :sets.to_list()
        |> Enum.map(&literal_to_quoted/1)

      [{:boolean, [], []} | entries]
    else
      :sets.to_list(a)
      |> Enum.map(&literal_to_quoted/1)
    end
  end

  defp atom_to_quoted({:negation, a}) do
    if :sets.size(a) == 0 do
      {:atom, [], []}
    else
      atom_to_quoted({:union, a})
      |> Enum.sort()
      |> quoted_union()
      |> Kernel.then(&{:and, [], [{:atom, [], []}, {:not, [], [&1]}]})
    end
    |> List.wrap()
  end

  ## Functions

  # Function types are represented as `{:union, arities}` or `{:negation, arities}`,
  # where `arities` maps each arity to a Binary Decision Diagram (BDD) of arrows.
  # `{:negation, %{}}` is the top function type.

  ### Key concepts:

  # * Function variance:
  #   - Contravariance in arguments: If s <: t, then (t → r) <: (s → r)
  #   - Covariance in returns: If s <: t, then (u → s) <: (u → t)

  # * Representation:
  #   - Function literals: bdd_leaf(args, return) where args are the argument types
  #   - Normalized form for function applications: {domain, arrows} is produced by `fun_normalize/2`

  # * Examples:
  #   - fun([integer()], atom()): A function from integer to atom
  #   - bare_intersection(fun([integer()], atom()), fun([float()], boolean())): A function handling both signatures

  # Note: Function domains are expressed as tuple types. We use separate representations
  # rather than unary functions with tuple domains to handle special cases like representing
  # functions of a specific arity (e.g., (none,none->term) for arity 2).
  defp fun_new(arity, inputs, output), do: {:union, %{arity => bdd_leaf_new(inputs, output)}}

  # Creates a function type from a list of inputs and an output
  # where the inputs and/or output may be dynamic.
  #
  # For function (t → s) with dynamic components:
  # - Static part: (upper_bound(t) → lower_bound(s))
  # - Dynamic part: dynamic(lower_bound(t) → upper_bound(s))
  #
  # When handling dynamic types:
  # - `upper_bound(t)` extracts the upper bound (most general type) of a gradual type.
  #   For `dynamic(integer())`, it is `integer()`.
  # - `lower_bound(t)` extracts the lower bound (most specific type) of a gradual type.
  defp fun_descr(args, output) when is_list(args) do
    arity = length(args)

    {static_input_args, dynamic_input_args, dynamic_arguments?} =
      :lists.foldl(
        fn arg, {static_acc, dynamic_acc, dynamic?} ->
          {dynamic_arg, static_arg, arg_dynamic?} = split_dynamic(arg)
          {[dynamic_arg | static_acc], [static_arg | dynamic_acc], dynamic? or arg_dynamic?}
        end,
        {[], [], false},
        args
      )

    {dynamic_output, static_output, dynamic_output?} = split_dynamic(output)

    if dynamic_arguments? or dynamic_output? do
      %{
        fun: fun_new(arity, :lists.reverse(static_input_args), static_output),
        dynamic: %{fun: fun_new(arity, :lists.reverse(dynamic_input_args), dynamic_output)}
      }
    else
      # No dynamic components, use standard function type
      %{fun: fun_new(arity, args, output)}
    end
  end

  @doc """
  Applies a function type to a list of argument types.

  Returns `{:ok, result}` if the application is valid
  or one `{:badarg, to_succeed_domain, empty?}`, `:badfun`,
  or `{:badarity, :positive | :negative, arities}`. A `:positive`
  badarity lists the supported arities, while a `:negative` one
  means the function supports every arity except the given ones.

  Note the domain returned by `:badarg` is not the strong
  domain, but the domain that must be satisfied for the
  function application to succeed.

  Handles both static and dynamic function types:

  1. For static functions: checks exact argument types
  2. For dynamic functions: computes result based on both static and dynamic parts
  3. For mixed static/dynamic: computes all valid combinations

  ## Function application formula for dynamic types

      τ◦τ′ = (lower_bound(τ) ◦ lower_bound(τ′)) or (dynamic(upper_bound(τ) ◦ upper_bound(τ′)))

  Where:

  - τ is a dynamic function type
  - τ′ are the arguments
  - ◦ is function application

  Using the lower bound of the arguments in the static part preserves the
  gradual guarantee: a less precise argument leads to a less precise result.
  If `static?` is true, the upper bound of the arguments is used instead,
  which returns more static information at the cost of the gradual guarantee:

      τ◦τ′ = (lower_bound(τ) ◦ upper_bound(τ′)) or (dynamic(upper_bound(τ) ◦ upper_bound(τ′)))

  For more details, see Section 13.2 of
  https://gldubc.github.io/assets/duboc-phd-thesis-typing-elixir.pdf

  ## Examples

      iex> fun_apply(fun([integer()], atom()), [integer()], false)
      {:ok, atom()}

      iex> fun_apply(fun([integer()], atom()), [float()], false)
      {:badarg, [integer()], false}

      iex> fun_apply(dynamic(fun([integer()], atom())), [integer()], false)
      {:ok, dynamic(atom())}
  """
  def fun_apply(:term, _arguments, _static?), do: :badfun

  def fun_apply({_, _, _} = node, arguments, static?),
    do: fun_apply(unfold(node), arguments, static?)

  def fun_apply({:type_variables, _} = descr, arguments, static?),
    do: fun_apply(monomorphic_descr(descr), arguments, static?)

  def fun_apply(fun, arguments, static?) do
    case :maps.take(:dynamic, fun) do
      :error ->
        if fun_only?(fun) do
          fun_apply_with_strategy(fun, nil, arguments, static?)
        else
          :badfun
        end

      {fun_dynamic, fun_static} ->
        cond do
          fun_static == %{} and dynamic_fun_top?(fun_dynamic) ->
            # Reject empty arguments as fun_apply_with_strategy/4 does, since
            # the shortcut does not apply to equivalent types written differently
            if :lists.any(&empty?/1, arguments),
              do: {:badarg, arguments, true},
              else: {:ok, dynamic()}

          fun_only?(fun_static) ->
            fun_apply_with_strategy(fun_static, fun_dynamic, arguments, static?)

          true ->
            :badfun
        end
    end
  end

  # Compute map callback results independently of input diagnostics. Weak function
  # types may return successfully outside their domain, so only an empty argument
  # or a constrained return type can make the result empty.
  def fun_apply_or_none(:term, [_argument]), do: :badfun

  def fun_apply_or_none({:type_variables, _} = descr, arguments),
    do: fun_apply_or_none(monomorphic_descr(descr), arguments)

  def fun_apply_or_none({_, _, _} = node, arguments),
    do: fun_apply_or_none(unfold(node), arguments)

  def fun_apply_or_none(fun, [argument]) do
    {fun_dynamic, fun_static} =
      case :maps.take(:dynamic, fun) do
        :error -> {nil, fun}
        pair -> pair
      end

    fun_static = if empty?(fun_static), do: none(), else: fun_static

    with true <- fun_only?(fun_static) or :badfun,
         {:ok, domain, static_arrows, dynamic_arrows} <-
           fun_normalize_both(fun_static, fun_dynamic, 1) do
      # Use the same extended gradual domain as ordinary application. In particular,
      # a purely dynamic function may accept inputs outside its known arrow domains.
      domain = upper_bound(domain)
      [domain] = if domain == :term, do: [term()], else: domain_to_flat_args(domain, 1)
      argument = upper_bound(argument)

      status =
        if disjoint?(argument, domain),
          do: {:badarg, [domain], empty?(argument)},
          else: :ok

      # A domain mismatch is a diagnostic, not evidence that the callback cannot
      # return. Apply every alternative to the full argument to retain such results.
      result =
        if empty?(argument),
          do: none(),
          else:
            fun_apply_result([argument], static_arrows, dynamic_arrows, fun_dynamic == nil, false)

      {:ok, result, status}
    end
  end

  defp fun_only?(descr), do: empty?(Map.delete(descr, :fun))
  defp dynamic_fun_top?(:term), do: true
  defp dynamic_fun_top?(%{fun: {:negation, map}}), do: map == %{}
  defp dynamic_fun_top?(_), do: false

  # Gradual function application algorithm.
  #
  # 1. Domain check against the extended gradual domain (see fun_normalize_both/3):
  #    - If the upper bound of the argument is a subtype of the upper bound
  #      of the domain, proceed to application. The upper bound of the domain
  #      is the domain of the static arrows (or term() if there are none),
  #      so every materialization of the argument is accepted by them.
  #      Only checking upper bounds makes the application monotone in the
  #      precision of the argument: integer() and dynamic(integer()) take
  #      the same path.
  #    - Otherwise, in gradual mode, check compatibility (see below). If
  #      compatible, the application may succeed at runtime. We apply the
  #      static arrows to the lower bound of the arguments and union it
  #      with dynamic(), or return only dynamic() if static? is given.
  #    - Otherwise, error.
  # 2. Compute the application result in three cases:
  #    - Fully static: apply static arrows to the arguments directly.
  #    - Purely dynamic function (no static arrows): wrap the result of
  #      applying dynamic arrows to upper-bounded arguments in dynamic().
  #    - Mixed: union the static result with the dynamic-wrapped dynamic result.
  defp fun_apply_with_strategy(fun_static, fun_dynamic, arguments, static?) do
    if :lists.any(&empty?/1, arguments) do
      {:badarg, arguments, true}
    else
      arity = length(arguments)

      with {:ok, domain, static_arrows, dynamic_arrows} <-
             fun_normalize_both(fun_static, fun_dynamic, arity) do
        args_domain = args_to_domain(arguments)

        all_static? =
          fun_dynamic == nil and :lists.all(fn arg -> not gradual?(arg) end, arguments)

        if not subtype?(upper_bound(args_domain), upper_bound(domain)) do
          # The domain here is the extended gradual domain computed by
          # fun_normalize_both/3. If the argument does not satisfy it, we
          # check compatibility before rejecting.
          #
          # Compatibility has two cases to avoid a degenerate situation.
          # If the argument is purely dynamic (e.g. dynamic() and bool()),
          # its static part (lower bound) is none(). We do not want
          # none() <= domain to trivially succeed, because that would mean
          # "a diverging argument is accepted by any function", which is true but
          # useless. So when the static part is empty, we instead check
          # that the upper bound overlaps with the domain. When the static
          # part is non-empty, we check it is a subtype of the domain.
          cond do
            all_static? or not compatible?(args_domain, domain) ->
              {:badarg, domain_to_flat_args(domain, arity), false}

            static? ->
              {:ok, dynamic()}

            true ->
              # Compatibility ensures a non-empty lower bound of the arguments
              # is within the domain of the static arrows, so we can apply them,
              # as in the formula. Returning only dynamic() would make a more
              # precise function return a less precise result.
              lower_arguments = :lists.map(&lower_bound/1, arguments)

              if static_arrows == [] or :lists.any(&empty?/1, lower_arguments),
                do: {:ok, dynamic()},
                else:
                  {:ok, bare_union(fun_apply_static(lower_arguments, static_arrows), dynamic())}
          end
        else
          {:ok, fun_apply_result(arguments, static_arrows, dynamic_arrows, all_static?, static?)}
        end
      end
    end
  end

  defp fun_apply_result(arguments, static_arrows, dynamic_arrows, all_static?, static?) do
    cond do
      all_static? ->
        fun_apply_static(arguments, static_arrows)

      static_arrows == [] ->
        # Purely dynamic function (e.g. dynamic() and (integer() -> integer())).
        # There are no static arrows, so the general mixed formula simplifies:
        # applying none() to anything yields none(), so the static branch
        # vanishes and only the dynamic branch remains.
        # The result is wrapped in dynamic(), so it is safe regardless of argument precision.
        # If the upper-bounded arguments escape the domain, fun_apply_static returns term(),
        # and dynamic(term()) = dynamic(), which brings back to the compatible case.
        arguments = :lists.map(&upper_bound/1, arguments)
        dynamic(fun_apply_static(arguments, dynamic_arrows))

      true ->
        # Mixed case: union of the static and dynamic results.
        # static_arrows (lower materialization) contain only arrows that are
        # guaranteed to exist at runtime. Static guarantees about the result
        # come from these alone.
        # dynamic_arrows (upper materialization) include dynamically uncertain
        # arrows, so their result is wrapped in dynamic().
        # The dynamic branch uses the upper bound of the arguments. The static
        # branch uses the lower bound, which keeps the application monotone in
        # the precision of the arguments, unless static? is given, which uses
        # the upper bound and assumes the worst case of the static arrows.
        upper_arguments = :lists.map(&upper_bound/1, arguments)

        static_arguments =
          if static?, do: upper_arguments, else: :lists.map(&lower_bound/1, arguments)

        # A purely dynamic argument has none() as lower bound, so the static
        # branch is none() (fun_apply_static/2 would return term() for it).
        static_result =
          if :lists.any(&empty?/1, static_arguments),
            do: none(),
            else: fun_apply_static(static_arguments, static_arrows)

        bare_union(static_result, dynamic(fun_apply_static(upper_arguments, dynamic_arrows)))
    end
  end

  # Normalizes a gradual function type into static and dynamic arrow
  # components, and computes the extended gradual domain.
  #
  # The extended gradual domain is:
  #   dom(upper_bound and fun_top) or dynamic(dom(lower_bound))
  #
  # fun_normalize/3 implicitly performs the "and fun_top" projection
  # because it only looks at the :fun component, so any non-function
  # parts of the type are automatically discarded.
  #
  # Fallback cases:
  #
  # - Static normalization succeeds but dynamic fails (e.g. the dynamic
  #   part has no arrows at the given arity): we discard the dynamic
  #   arrows and use the static arrows for both branches, degenerating
  #   to the fully static case. This is sound because ignoring unusable
  #   dynamic information cannot produce incorrect static results.
  #
  # - Static normalization fails (:badfun): only the dynamic arrows
  #   contribute. The domain becomes dom(upper_bound) or dynamic(),
  #   reflecting that the lower bound has no function type at this arity.
  #   The application proceeds as purely dynamic (static_arrows = []).
  #
  # A static function in negation form holds every function of the arities
  # it does not mention, so it can never be safely applied to a given arity.
  defp fun_normalize_both(%{fun: {:negation, _}} = fun_static, _fun_dynamic, _arity),
    do: {:badarity, :negative, fun_negation_arities(fun_static)}

  defp fun_normalize_both(fun_static, fun_dynamic, arity) do
    case fun_normalize(fun_static, arity) do
      {:ok, static_domain, static_arrows} ->
        # A static function with arrows at other arities is a mixed-arity union:
        # we cannot safely apply it because at runtime the value may have a
        # different arity than the one being called with.
        case fun_other_non_empty_arities(fun_static, arity) do
          [] when fun_dynamic == nil ->
            {:ok, static_domain, static_arrows, static_arrows}

          [] ->
            case fun_normalize(fun_dynamic, arity) do
              {:ok, dynamic_domain, dynamic_arrows} ->
                domain = bare_union(dynamic_domain, dynamic(static_domain))
                {:ok, domain, static_arrows, dynamic_arrows}

              _ ->
                # Dynamic normalization failed: fall back to static-only.
                {:ok, static_domain, static_arrows, static_arrows}
            end

          other ->
            {:badarity, :positive, [arity | other]}
        end

      :badfun when fun_dynamic == nil ->
        :badfun

      :badfun ->
        # No static arrows: dynamic-only path. Mixed-arity in the dynamic
        # component is fine — we pick the matching-arity arrows and the
        # result is wrapped in dynamic(), reflecting the uncertainty.
        case fun_normalize(fun_dynamic, arity) do
          {:ok, dynamic_domain, dynamic_arrows} ->
            {:ok, bare_union(dynamic_domain, dynamic()), [], dynamic_arrows}

          error ->
            error
        end

      error ->
        error
    end
  end

  defp fun_other_non_empty_arities(%{fun: {:union, bdds}}, arity) do
    case :maps.take(arity, bdds) do
      {_bdd, rest} -> bdds_non_empty_arities(rest)
      :error -> []
    end
  end

  defp fun_other_non_empty_arities(_, _), do: []

  # Returns the arities of the given BDD map whose function type is not empty.
  # An empty bucket carries no value, so it must never be reported as a
  # supported arity (otherwise we would return :badarity for a function type
  # that is actually empty, or reject a live arity in favour of a dead one).
  defp bdds_non_empty_arities(bdds) do
    :lists.filtermap(
      fn {arity, bdd} ->
        if :lists.all(fn {pos, neg} -> fun_line_empty?(pos, neg) end, bdd_to_dnf(bdd)),
          do: false,
          else: {true, arity}
      end,
      :maps.to_list(bdds)
    )
  end

  # Transforms a binary decision diagram (BDD) into the canonical `domain-arrows` pair:
  #
  # 1. **domain**: The intersection, across all lines, of the union of the domains
  #    of the positive functions in each line
  # 2. **arrows**: List of lists, where each inner list contains an intersection of function arrows
  #
  # ## Return Values
  #
  # - `{:ok, domain, arrows}` for valid function BDDs
  # - `{:badarity, :positive | :negative, arities}` if the given arity is not supported
  # - `:badfun` if the BDD represents an empty function type
  #
  # ## Internal Use
  #
  # This function is used internally by `fun_apply_*`, and others to
  # ensure consistent handling of function types in all operations.
  defp fun_normalize(:term, arity), do: fun_normalize(fun(arity), arity)

  # In that case, we transform the {:negation, _} into a single union
  # where we add the previous negatives into the specified arity.
  # A negation is never empty, so if there is nothing at the given
  # arity, it is an arity mismatch.
  defp fun_normalize(%{fun: {:negation, _}} = neg_fun, arity) do
    case fun_normalize(bare_intersection(fun(arity), neg_fun), arity) do
      :badfun -> {:badarity, :negative, fun_negation_arities(neg_fun)}
      other -> other
    end
  end

  defp fun_normalize(%{fun: {:union, bdds}}, arity) do
    case :maps.take(arity, bdds) do
      {bdd, rest} ->
        {domain, arrows} =
          :lists.foldl(
            fn pos_funs, {domain, arrows} ->
              {bare_intersection(domain, fetch_domain(pos_funs)), [pos_funs | arrows]}
            end,
            {term(), []},
            fun_bdd_to_pos_dnf(arity, bdd)
          )

        if arrows == [] do
          # The function is empty at the requested arity. Report the *other*
          # non-empty arities (never the called one, which would be
          # self-contradictory), or :badfun when there are none, i.e. the
          # function is empty.
          case bdds_non_empty_arities(rest) do
            [] -> :badfun
            other -> {:badarity, :positive, other}
          end
        else
          {:ok, domain, arrows}
        end

      :error ->
        case bdds_non_empty_arities(bdds) do
          [] -> :badfun
          other -> {:badarity, :positive, other}
        end
    end
  end

  defp fun_normalize(%{}, _arity), do: :badfun

  # Returns the arities without any function in the given negation form.
  defp fun_negation_arities(%{fun: {:negation, bdds}} = neg_fun) do
    arities =
      :lists.filtermap(
        fn {arity, _bdd} ->
          if empty?(bare_intersection(fun(arity), neg_fun)), do: {true, arity}, else: false
        end,
        :maps.to_list(bdds)
      )

    :lists.sort(arities)
  end

  # Applies a static function type to arguments by reducing over the
  # function's DNF clauses. Each clause is an intersection of arrows,
  # processed by aux_apply/5 with rets_reached initialized to term().
  #
  # When the arguments are within the domain, this is the standard
  # application operator. When the arguments escape the domain, the
  # result is term() (see aux_apply/5).
  #
  # Emptiness checks also apply functions (see phi_starter/4), so application
  # receives the memo and returns it with the result. Starting from a fresh
  # memo would lose the assumptions in progress and loop on recursive types.
  defp fun_apply_static(arguments, arrows),
    do: memo_drop(fun_apply_static(arguments, arrows, @empty_memo))

  defp fun_apply_static(arguments, arrows, memo) do
    :lists.foldl(
      fn intersection_of_arrows, {acc, memo} ->
        aux_apply(acc, [arguments], term(), intersection_of_arrows, memo)
      end,
      {none(), memo},
      arrows
    )
  end

  # A fast way to do function application when the arguments of the function are disjoint.
  # Just build the union of all the return types of arrows that match the input.
  defp apply_disjoint(input_arguments, arrows, memo) do
    type_input = args_to_domain(input_arguments)

    :lists.foldl(
      fn bdd_leaf(args, ret), {acc_return, memo} ->
        case empty_seen?(bare_intersection(args_to_domain(args), type_input), memo) do
          {true, memo} -> {acc_return, memo}
          {false, memo} -> {bare_union(acc_return, ret), memo}
        end
      end,
      {none(), memo},
      arrows
    )
  end

  # Helper function for function application that handles the application of
  # function arrows to input types.

  # This function recursively processes a list of function arrows (an intersection),
  # applying each arrow to the input type and accumulating the result.

  # ## Parameters

  # - result: The accumulated result type so far
  # - products: The input being applied to the function, as a list of disjoint
  #   products, each product being a list of non-empty static arguments.
  # - rets_reached: The intersection of return types reached so far
  # - arrow_intersections: The list of function arrows to process
  #
  # Domain escape: if the input is not covered by the union of all the
  # arrow domains in the clause, the result is term(). This is because
  # rets_reached starts at term() and is only refined (intersected) when
  # an arrow's domain covers the input, which is checked by args_difference.
  # Along a path where no arrow covers the input, rets_reached stays
  # term() and gets unioned into the result at the base case. Since
  # term() is maximal, the overall result for that clause is term().

  # For more details, see Definitions 2.20 or 6.11 in https://vlanvin.fr/papers/thesis.pdf
  # For the escape case, see Section 13.2 of
  # https://gldubc.github.io/assets/duboc-phd-thesis-typing-elixir.pdf
  defp aux_apply(result, _products, rets_reached, [], memo) do
    case subtype?(rets_reached, result, memo) do
      {true, memo} -> {result, memo}
      {false, memo} -> {bare_union(result, rets_reached), memo}
    end
  end

  defp aux_apply(result, products, returns_reached, [bdd_leaf(args, ret) | arrows], memo) do
    # Calculate the part of the input not covered by this arrow's domain
    case args_difference(products, args, [], true, memo) do
      # If the input is disjoint from this arrow's domain, the arrow does not apply.
      # Refining the return type would only compute a subset of the result obtained
      # by skipping the arrow (as the input stays the same), so we skip it. Without
      # this check, each disjoint arrow doubles the number of paths explored.
      {:disjoint, memo} ->
        aux_apply(result, products, returns_reached, arrows, memo)

      # The input is fully covered by the arrow's domain, so we only refine the return.
      {[], memo} ->
        ret_refine = bare_intersection(returns_reached, ret)
        aux_apply(result, products, ret_refine, arrows, memo)

      {uncovered, memo} ->
        # Phase 1: Domain partitioning
        # If the input is not fully covered by the arrow's domain, then the result type should be
        # _augmented_ with the outputs obtained by applying the remaining arrows to the non-covered
        # parts of the domain.
        #
        # e.g. (integer()->atom()) and (float()->pid()) when applied to number() should unite
        # both atoms and pids in the result.
        {result, memo} = aux_apply(result, uncovered, returns_reached, arrows, memo)

        # 2. Return type refinement
        # The result type is also refined (intersected) in the sense that, if several arrows match
        # the same part of the input, then the result type is an intersection of the return types of
        # those arrows.

        # e.g. (integer()->atom()) and (integer()->pid()) when applied to integer()
        # should result in (atom() ∩ pid()), which is none().
        ret_refine = bare_intersection(returns_reached, ret)

        # All results from this branch are subsets of ret_refine,
        # so there is nothing to add if it is already in the result.
        case subtype?(ret_refine, result, memo) do
          {true, memo} -> {result, memo}
          {false, memo} -> aux_apply(result, products, ret_refine, arrows, memo)
        end
    end
  end

  # Returns :disjoint if all products are disjoint from the arguments,
  # otherwise the list of disjoint products not covered by them.
  defp args_difference([product | products], args, acc, disjoint?, memo) do
    # Same as tuples, we compute all meets upfront, as they tell us
    # if the product is disjoint before computing any difference.
    case tuple_elements_meets(product, args, [], memo) do
      {:disjoint, memo} ->
        args_difference(products, args, [product | acc], disjoint?, memo)

      {meets, memo} ->
        {acc, memo} = product_difference(product, args, meets, [], acc, memo)
        args_difference(products, args, acc, false, memo)
    end
  end

  defp args_difference([], _args, _acc, true, memo), do: {:disjoint, memo}
  defp args_difference([], _args, acc, false, memo), do: {acc, memo}

  # Computes (a1, ..., an) \ (d1, ..., dn) as the disjoint union of products
  # (a1 ∩ d1, ..., ai-1 ∩ di-1, ai \ di, ai+1, ..., an), skipping empty ones.
  defp product_difference([type | types], [arg | args], [meet | meets], acc_meet, acc, memo) do
    diff = bare_difference(type, arg)

    case empty_seen?(diff, memo) do
      {true, memo} ->
        product_difference(types, args, meets, [type | acc_meet], acc, memo)

      {false, memo} ->
        acc = [:lists.reverse(acc_meet, [diff | types]) | acc]
        product_difference(types, args, meets, [meet | acc_meet], acc, memo)
    end
  end

  defp product_difference([], [], [], _acc_meet, acc, memo), do: {acc, memo}

  # Converts a function BDD into DNF lines of positive and negative arrows,
  # removing the empty lines.
  defp fun_bdd_to_dnf(bdd),
    do: :lists.filter(fn {pos, neg} -> not fun_line_empty?(pos, neg) end, bdd_to_dnf(bdd))

  # Check if all functions types for all arities are empty.
  defp fun_empty?({:negation, _}, memo), do: {false, memo}

  defp fun_empty?({:union, repr}, memo) do
    memo_all(:maps.to_list(repr), memo, fn {arity, bdd}, memo ->
      memo_check(empty_bdd_seen_key(arity, bdd), memo, fn memo ->
        memo_all(bdd_to_dnf(bdd), memo, fn {pos, neg}, memo ->
          fun_line_empty?(pos, neg, memo)
        end)
      end)
    end)
  end

  # A function type {positives, negatives} is empty if there exists a negative
  # function that negates the whole positive intersection
  #
  ## Examples
  #
  # - `{[fun(1)], []}` is not empty
  # - `{[fun(integer() -> atom())], [fun(none() -> term())]}` is empty
  defp fun_line_empty?(positives, negatives),
    do: memo_drop(fun_line_empty?(positives, negatives, @empty_memo))

  defp fun_line_empty?([], [], memo), do: {false, memo}

  # With no positives, the line is the top function of its arity,
  # which is (none(), ..., none() -> term()).
  defp fun_line_empty?([], [bdd_leaf(args, _) | _] = negatives, memo) do
    top = bdd_leaf_new(:lists.map(fn _ -> none() end, args), term())
    fun_line_empty?([top], negatives, memo)
  end

  defp fun_line_empty?(positives, negatives, memo) do
    # Check if any negative function negates the whole positive intersection
    # e.g. (integer() -> atom()) is negated by:
    #
    # * (none() -> term())
    # * (none() -> atom())
    # * (integer() -> term())
    # * (integer() -> atom())
    memo_any(negatives, memo, fn bdd_leaf(neg_arguments, neg_return), memo ->
      # Check if the negative function's domain is a supertype of the positive
      # domain and if the phi function determines emptiness.
      subtype_static?(args_to_domain(neg_arguments), fetch_domain(positives), memo)
      |> memo_and(&phi_starter(neg_arguments, neg_return, positives, &1))
    end)
  end

  # Returns the union of all domains of the arrows in the intersection of positives.
  defp fetch_domain(positives) do
    :lists.foldl(
      fn bdd_leaf(args, _), acc -> bare_union(acc, args_to_domain(args)) end,
      none(),
      positives
    )
  end

  # Implements the Φ (phi) function for determining function subtyping relationships.
  #
  # ## Algorithm
  #
  # For inputs t₁...tₙ, booleans b₁...bₙ, negated return type t, and set of arrow types P:
  #
  # Φ((b₁,t₁)...(bₙ,tₙ), (b,t), ∅) = (∃j ∈ [1,n]. bⱼ and tⱼ ≤ ∅) ∨ (b and t ≤ ∅)
  #
  # Φ((b₁,t₁)...(bₙ,tₙ), (b,t), {(t'₁...t'ₙ) → t'} ∪ P) =
  #       Φ((b₁,t₁)...(bₙ,tₙ), (true,t ∧ t'), P) ∧
  #         ∀j ∈ [1,n]. Φ((b₁,t₁)...(true,tⱼ∖t'ⱼ)...(bₙ,tₙ), (b,t), P)
  #
  # Returns true if the intersection of the positives is a subtype of (t1,...,tn)->(not t).
  #
  # See the Multi-arity Set-Containment theorem in
  # [Castagna and Duboc (2024)](https://arxiv.org/abs/2408.14345).
  defp phi_starter(arguments, return, positives, memo) do
    # Optimization: When all positive functions have non-empty domains,
    # we can simplify the phi function check to a direct subtyping test.
    # This avoids the expensive recursive phi computation by checking only that applying the
    # input to the positive intersection yields a subtype of the return
    case disjoint_non_empty_domains?(arguments, positives, memo) do
      {:disjoint_non_empty, memo} ->
        {result, memo} = apply_disjoint(arguments, positives, memo)
        subtype_static?(result, return, memo)

      {:non_empty, memo} ->
        {result, memo} = fun_apply_static(arguments, [positives], memo)
        subtype_static?(result, return, memo)

      {nil, memo} ->
        # Initialize memoization cache for the recursive phi computation.
        # The cache is local to this call, while the memo is returned.
        arguments = :lists.map(&{false, &1}, arguments)

        {result, _cache, memo} =
          phi(arguments, {false, bare_negation(return)}, positives, %{}, memo)

        {result, memo}
    end
  end

  defp phi(args, {b, t}, [], cache, memo) do
    {result, memo} =
      memo_any(args, memo, fn {bool, typ}, memo ->
        if bool, do: empty_seen?(typ, memo), else: {false, memo}
      end)
      |> memo_or(&if(b, do: empty_seen?(t, &1), else: {false, &1}))

    {result, Map.put(cache, {args, {b, t}, []}, result), memo}
  end

  defp phi(args, {b, ret}, [bdd_leaf(arguments, return) = positive | rest_positive], cache, memo) do
    # Create cache key from function arguments
    cache_key = {args, {b, ret}, [positive | rest_positive]}

    case cache do
      %{^cache_key => value} ->
        {value, cache, memo}

      %{} ->
        # Compute result and cache it. Empty types are never refined back,
        # so branches that reach one are true without recursing.
        meet = bare_intersection(ret, return)

        {result1, cache, memo} =
          case empty_seen?(meet, memo) do
            {true, memo} -> {true, cache, memo}
            {false, memo} -> phi(args, {true, meet}, rest_positive, cache, memo)
          end

        if not result1 do
          cache = Map.put(cache, cache_key, false)
          {false, cache, memo}
        else
          {result, cache, memo} =
            phi_arguments(arguments, 0, args, {b, ret}, rest_positive, cache, memo)

          cache = Map.put(cache, cache_key, result)
          {result, cache, memo}
        end
    end
  end

  # Checks each argument of a positive arrow, stopping at the first false result.
  defp phi_arguments([type | types], index, args, ret, positives, cache, memo) do
    {_, arg} = :lists.nth(index + 1, args)
    diff = bare_difference(arg, type)

    {result, cache, memo} =
      case empty_seen?(diff, memo) do
        {true, memo} ->
          {true, cache, memo}

        {false, memo} ->
          args = List.replace_at(args, index, {true, diff})
          phi(args, ret, positives, cache, memo)
      end

    if result,
      do: phi_arguments(types, index + 1, args, ret, positives, cache, memo),
      else: {false, cache, memo}
  end

  defp phi_arguments([], _index, _args, _ret, _positives, cache, memo), do: {true, cache, memo}

  defp disjoint_non_empty_domains?(arguments, positives, memo) do
    {non_empty?, memo} =
      memo_all(arguments, memo, fn arg, memo -> memo_not(empty_seen?(arg, memo)) end)
      |> memo_and(&all_non_empty_arguments?(positives, &1))

    if non_empty? do
      case all_disjoint_arguments?(positives, memo) do
        {true, memo} -> {:disjoint_non_empty, memo}
        {false, memo} -> {:non_empty, memo}
      end
    else
      {nil, memo}
    end
  end

  defp all_non_empty_arguments?(positives, memo) do
    memo_all(positives, memo, fn bdd_leaf(args, _ret), memo ->
      memo_all(args, memo, fn arg, memo -> memo_not(empty_seen?(arg, memo)) end)
    end)
  end

  # For two arguments to be disjoint, one of their types must be disjoint.
  defp disjoint_arguments?([type1 | args1], [type2 | args2], memo) do
    disjoint_seen?(type1, type2, memo)
    |> memo_or(&disjoint_arguments?(args1, args2, &1))
  end

  defp disjoint_arguments?([], [], memo), do: {false, memo}

  defp all_disjoint_arguments?([], memo), do: {true, memo}

  defp all_disjoint_arguments?([bdd_leaf(args, _) | rest], memo) do
    memo_all(rest, memo, fn bdd_leaf(args_rest, _), memo ->
      disjoint_arguments?(args, args_rest, memo)
    end)
    |> memo_and(&all_disjoint_arguments?(rest, &1))
  end

  defp fun_union({tag1, repr1}, {tag2, repr2}) do
    case {tag1, tag2} do
      {:union, :union} -> {:union, fun_repr_union(repr1, repr2)}
      {:negation, :negation} -> {:negation, fun_repr_intersection(repr1, repr2)}
      {:union, :negation} -> {:negation, fun_repr_difference(repr2, repr1)}
      {:negation, :union} -> {:negation, fun_repr_difference(repr1, repr2)}
    end
  end

  defp fun_intersection({tag1, repr1}, {tag2, repr2}) do
    {tag, repr} =
      case {tag1, tag2} do
        {:union, :union} -> {:union, fun_repr_intersection(repr1, repr2)}
        {:negation, :negation} -> {:negation, fun_repr_union(repr1, repr2)}
        {:union, :negation} -> {:union, fun_repr_difference(repr1, repr2)}
        {:negation, :union} -> {:union, fun_repr_difference(repr2, repr1)}
      end

    if tag == :union and map_size(repr) == 0, do: 0, else: {tag, repr}
  end

  defp fun_difference({tag1, repr1}, {tag2, repr2}) do
    {tag, repr} =
      case {tag1, tag2} do
        {:union, :union} -> {:union, fun_repr_difference(repr1, repr2)}
        {:negation, :negation} -> {:union, fun_repr_difference(repr2, repr1)}
        {:union, :negation} -> {:union, fun_repr_intersection(repr1, repr2)}
        {:negation, :union} -> {:negation, fun_repr_union(repr1, repr2)}
      end

    if tag == :union and map_size(repr) == 0, do: 0, else: {tag, repr}
  end

  defp fun_repr_union(repr1, repr2) do
    symmetrical_merge(repr1, repr2, fn _arity, v1, v2 -> bdd_union(v1, v2) end)
  end

  defp fun_repr_intersection(repr1, repr2) do
    symmetrical_intersection(repr1, repr2, fn _arity, v1, v2 -> bdd_intersection(v1, v2) end)
  end

  defp fun_repr_difference(repr1, repr2) do
    :maps.fold(
      fn arity, bdd2, acc ->
        case acc do
          %{^arity => bdd1} ->
            diff = bdd_difference(bdd1, bdd2)
            if diff in @empty_difference, do: Map.delete(acc, arity), else: %{acc | arity => diff}

          %{} ->
            acc
        end
      end,
      repr1,
      repr2
    )
  end

  # Converts the static and dynamic parts of descr to its quoted
  # representation. The goal here is to do the opposite of fun_descr
  # and put static and dynamic parts back together to improve
  # pretty printing.
  defp fun_denormalize(
         %{fun: {:union, static_repr}} = static,
         %{fun: {:union, dynamic_repr}} = dynamic,
         recur,
         opts
       ) do
    {static_repr, dynamic_repr, acc} =
      :maps.fold(
        fn arity, static_bdd, {statics, dynamics, acc} ->
          with %{^arity => dynamic_bdd} <- dynamics,
               {:ok, quoted} <- fun_denormalize_arity(arity, static_bdd, dynamic_bdd, recur, opts) do
            {Map.delete(statics, arity), Map.delete(dynamics, arity), [quoted | acc]}
          else
            _ -> {statics, dynamics, acc}
          end
        end,
        {static_repr, dynamic_repr, []},
        static_repr
      )

    {fun_replace_arities(static, static_repr), fun_replace_arities(dynamic, dynamic_repr), acc}
  end

  # If not unions of functions, do not try to denormalize.
  defp fun_denormalize(static, dynamic, _recur, _opts) do
    {static, dynamic, []}
  end

  defp fun_replace_arities(descr, arities) when arities == %{}, do: Map.delete(descr, :fun)
  defp fun_replace_arities(descr, arities), do: %{descr | fun: {:union, arities}}

  defp fun_denormalize_arity(arity, static_bdd, dynamic_bdd, recur, opts) do
    static_pos = fun_bdd_to_pos_dnf(arity, static_bdd)
    dynamic_pos = fun_bdd_to_pos_dnf(arity, dynamic_bdd)

    cond do
      static_pos == [] or dynamic_pos == [] ->
        :error

      true ->
        {static_pos, dynamic_pos} = fun_denormalize_pos(static_pos, dynamic_pos)

        quoted =
          case dynamic_pos do
            [] ->
              fun_pos_to_quoted(static_pos, recur, opts)

            _ ->
              {:or, [],
               [
                 {:dynamic, [], [fun_pos_to_quoted(dynamic_pos, recur, opts)]},
                 fun_pos_to_quoted(static_pos, recur, opts)
               ]}
          end

        {:ok, quoted}
    end
  end

  defp fun_denormalize_pos(static_unions, dynamic_unions) do
    Enum.map_reduce(static_unions, dynamic_unions, fn
      # Handle fun() types accordingly
      [], dynamic_unions ->
        {[], List.delete(dynamic_unions, [])}

      static_intersections, dynamic_unions ->
        case pivot(dynamic_unions, [], &fun_denormalize_intersections(static_intersections, &1)) do
          {match, dynamic_unions} -> {match, dynamic_unions}
          :error -> {static_intersections, dynamic_unions}
        end
    end)
  end

  defp fun_denormalize_intersections(statics, dynamics) do
    if length(statics) == length(dynamics) do
      fun_denormalize_intersections(statics, dynamics, [])
    else
      :error
    end
  end

  defp fun_denormalize_intersections(
         [bdd_leaf(static_args, static_return) | statics],
         dynamics,
         acc
       ) do
    dynamics
    |> Enum.split_while(fn bdd_leaf(dynamic_args, dynamic_return) ->
      not arrow_subtype?(static_args, static_return, dynamic_args, dynamic_return)
    end)
    |> case do
      {_dynamics, []} ->
        :error

      {pre, [bdd_leaf(dynamic_args, dynamic_return) | post]} ->
        args =
          Enum.zip_with(static_args, dynamic_args, fn static_arg, dynamic_arg ->
            bare_union(dynamic(static_arg), dynamic_arg)
          end)

        return = bare_union(dynamic(dynamic_return), static_return)
        fun_denormalize_intersections(statics, pre ++ post, [bdd_leaf_new(args, return) | acc])
    end
  end

  defp fun_denormalize_intersections([], [], acc), do: {:ok, acc}

  defp arrow_subtype?(left_args, left_return, right_args, right_return) do
    subtype?(left_return, right_return) and args_subtype?(right_args, left_args)
  end

  defp args_subtype?([left | left_args], [right | right_args]),
    do: subtype?(left, right) and args_subtype?(left_args, right_args)

  defp args_subtype?(_left_args, _right_args), do: true

  defp pivot([head | tail], acc, fun) do
    case fun.(head) do
      {:ok, value} -> {value, acc ++ tail}
      :error -> pivot(tail, [head | acc], fun)
    end
  end

  defp pivot([], _acc, _fun), do: :error

  # Converts a function BDD (Binary Decision Diagram) to its quoted representation
  defp fun_to_quoted({:negation, bdds}, recur, opts) do
    case fun_to_quoted({:union, bdds}, recur, opts) do
      [] ->
        [{:fun, [], []}]

      parts ->
        ors = Enum.reduce(parts, &{:or, [], [&2, &1]})
        [{:and, [], [{:fun, [], []}, {:not, [], [ors]}]}]
    end
  end

  defp fun_to_quoted({:union, bdds}, recur, opts) do
    for {arity, bdd} <- bdds,
        pos = fun_bdd_to_pos_dnf(arity, bdd),
        pos != [],
        do: fun_pos_to_quoted(pos, recur, opts)
  end

  defp fun_bdd_to_pos_dnf(arity, :bdd_top) do
    args = :lists.duplicate(arity, none())
    ret = term()
    [[bdd_leaf_new(args, ret)]]
  end

  # A line without positive arrows holds the functions of its arity that are
  # not in its negative arrows, so it is applied as the top arrow of its arity.
  defp fun_bdd_to_pos_dnf(arity, bdd) do
    :lists.map(
      fn
        {[], _negs} -> [bdd_leaf_new(:lists.duplicate(arity, none()), term())]
        {pos, _negs} -> pos
      end,
      fun_bdd_to_dnf(bdd)
    )
    |> fun_eliminate_unions([])
  end

  defp fun_eliminate_unions([], acc), do: acc

  defp fun_eliminate_unions([[bdd_leaf(args, return) = current] | tail], acc) do
    # If another arrow is a superset of the current one, we skip it
    superset = fn
      [bdd_leaf(other_args, other_return)] ->
        arrow_subtype?(args, return, other_args, other_return)

      _ ->
        false
    end

    if :lists.any(superset, tail) or :lists.any(superset, acc) do
      fun_eliminate_unions(tail, acc)
    else
      fun_eliminate_unions(tail, [[current] | acc])
    end
  end

  defp fun_eliminate_unions([head | tail], acc) do
    fun_eliminate_unions(tail, [head | acc])
  end

  defp fun_pos_to_quoted([_ | _] = pos, recur, opts) do
    opts = Keyword.put(opts, :skip_dynamic_for_indivisible, false)

    pos
    |> Enum.sort()
    |> Enum.map(&fun_intersection_to_quoted(&1, recur, opts))
    |> Enum.reduce(&{:or, [], [&2, &1]})
  end

  defp fun_intersection_to_quoted(intersection, recur, opts) do
    intersection
    |> Enum.sort()
    |> Enum.map(fn bdd_leaf(args, ret) ->
      {:__block__, [], [[{:->, [], [Enum.map(args, &recur.(&1, opts)), recur.(ret, opts)]}]]}
    end)
    |> case do
      [] -> {:fun, [], []}
      multiple -> Enum.reduce(multiple, &{:and, [], [&2, &1]})
    end
  end

  ## List

  # A non-empty list atom is the exact product Cons(head, tail). It shares the
  # closed-pair algorithms with tuples, but remains disjoint under the :list key.
  # Homogeneous lists use the structural equation L(A, T) = T or Cons(A, L(A, T)).
  defp list_descr(head, base, empty?) do
    fallback = if empty?, do: @empty_list, else: @none

    list_pair_descr(head, base, fallback, fn head, base ->
      closure = list_closure_node(head, base)
      if empty?, do: unfold(closure), else: list_cons_static(head, closure)
    end)
  end

  defp list_descr_bdd(head, base), do: list_descr(head, base, false).list

  defp list_pair_descr(head, tail, fallback \\ @none, builder) do
    {dynamic_head, static_head, head_dynamic?} = split_dynamic(head)
    {dynamic_tail, static_tail, tail_dynamic?} = split_dynamic(tail)
    dynamic_descr = builder.(dynamic_head, dynamic_tail)

    cond do
      not head_dynamic? and not tail_dynamic? ->
        dynamic_descr

      static_head == @none or static_tail == @none ->
        Map.put(fallback, :dynamic, dynamic_descr)

      true ->
        builder.(static_head, static_tail)
        |> Map.put(:dynamic, dynamic_descr)
    end
  end

  # A homogeneous list closure is a node without equations, so its key is
  # the one of an empty environment, as for any other node.
  defp list_closure_node(head, base),
    do: {@list_closure_key, {:list_closure, head, base}, %{}}

  defp list_cons_static(head, tail), do: %{list: list_new(head, tail)}
  defp list_new(:term, :term), do: @non_empty_list_top

  defp list_new(head, tail) do
    hash = :erlang.phash2([list_component_hash(head), list_component_hash(tail)])
    {(2 <<< 27) + hash - @closed_offset, :closed, [head, tail]}
  end

  defp list_component_hash(%{dynamic: descr}), do: list_component_hash(descr)
  defp list_component_hash(%{list: bdd}), do: bdd_hash(bdd)
  defp list_component_hash(%{map: bdd}), do: bdd_hash(bdd)
  defp list_component_hash(%{tuple: bdd}), do: bdd_hash(bdd)
  defp list_component_hash(%{fun: _fun}), do: :erlang.phash2(:fun)
  defp list_component_hash({_key, _term, _env}), do: :erlang.phash2(:type_node)
  defp list_component_hash(descr), do: :erlang.phash2(descr)

  # Logical BDD top means the top of the current sort. Restrict it to closed
  # pairs before reusing tuple-product algorithms.
  defp list_product_bdd(bdd),
    do: bdd_intersection(@non_empty_list_top, bdd)

  @doc """
  Returns the element type of a list, assuming the list is proper.

  It returns a two-element tuple. The first element dictates the
  empty list type. The second element returns the value type.

      {true, nil} or {boolean(), t()}

  If the value is `nil`, it means that component is missing.
  Note `{false, nil}` is not a valid return type, instead it
  returns `:badproperlist`.
  """
  def list_of(:term), do: :badproperlist
  def list_of({_, _, _} = node), do: list_of(unfold(node))
  def list_of({:type_variables, _} = descr), do: list_of(monomorphic_descr(descr))

  def list_of(descr) do
    proper = list(term())

    case :maps.take(:dynamic, descr) do
      :error ->
        list_of_static(descr, proper)

      {dynamic_type, static_type} ->
        proper_dynamic = opt_intersection(dynamic_type, proper)

        if (not empty?(static_type) and not subtype?(static_type, proper)) or
             (empty?(static_type) and empty?(proper_dynamic)) do
          :badproperlist
        else
          static_value = list_elements(static_type, %{})
          dynamic_value = list_elements(proper_dynamic, %{})

          value =
            if empty?(dynamic_value),
              do: static_value,
              else: opt_union(static_value, dynamic(dynamic_value))

          list_of_result(
            empty_list_type?(static_type) or empty_list_type?(proper_dynamic),
            value
          )
        end
    end
  end

  defp list_of_static(descr, proper) do
    if empty?(descr) or not subtype?(descr, proper) do
      :badproperlist
    else
      list_of_result(empty_list_type?(descr), list_elements(descr, %{}))
    end
  end

  defp list_of_result(true, value) when value == @none, do: {true, nil}
  defp list_of_result(empty?, value), do: {empty?, value}

  defp list_elements(type, seen) do
    # Tails may have variables at the top level: their elements are
    # projected from the union of the leaves, as in list_of/1.
    type = type |> unfold() |> monomorphic() |> unfold()

    cond do
      empty?(type) ->
        none()

      :erlang.is_map_key(type, seen) ->
        none()

      true ->
        seen = Map.put(seen, type, true)

        case type do
          %{list: bdd} ->
            head = list_project_bdd(bdd, 0)
            tail = list_project_bdd(bdd, 1)
            opt_union(head, list_elements(tail, seen))

          %{} ->
            none()
        end
    end
  end

  defp list_union(bdd1, bdd2) do
    cond do
      bdd1 == @non_empty_list_top -> bdd1
      bdd2 == @non_empty_list_top -> bdd2
      true -> bdd_union(bdd1, bdd2)
    end
  end

  defp list_intersection(bdd1, bdd2) do
    cond do
      bdd1 == @non_empty_list_top -> bdd2
      bdd2 == @non_empty_list_top -> bdd1
      true -> bdd_intersection(bdd1, bdd2)
    end
  end

  defp list_difference(bdd1, bdd2) do
    cond do
      bdd1 == bdd2 -> :bdd_bot
      bdd1 == @non_empty_list_top -> bdd_negation(bdd2)
      true -> bdd_difference(bdd1, bdd2)
    end
  end

  defp list_empty?(@non_empty_list_top, memo), do: {false, memo}
  defp list_empty?(bdd, memo), do: bdd_empty?(:list, bdd, memo)

  defp non_empty_list_only?(descr), do: empty?(Map.delete(descr, :list))

  @doc """
  Returns the head of a list.

  Errors on an empty list.
  On a non empty list of integers, it returns the first integer.
  On a non empty list of integers, with an atom head element, it returns the atom.
  """
  def list_hd(:term), do: :badnonemptylist
  def list_hd({_, _, _} = node), do: list_hd(unfold(node))
  def list_hd({:type_variables, _} = descr), do: list_hd(monomorphic_descr(descr))

  def list_hd(%{} = descr) do
    case :maps.take(:dynamic, descr) do
      :error ->
        static_value = list_hd_static(descr)

        if non_empty_list_only?(descr) and not empty?(static_value) do
          {:ok, static_value}
        else
          :badnonemptylist
        end

      {dynamic, static} ->
        dynamic_value = list_hd_static(dynamic)

        if non_empty_list_only?(static) and not empty?(dynamic_value) do
          {:ok, opt_union(dynamic(dynamic_value), list_hd_static(static))}
        else
          :badnonemptylist
        end
    end
  end

  defp list_hd_static(:term), do: :term

  defp list_hd_static(%{list: bdd}), do: unfold_list_component(list_project_bdd(bdd, 0))

  defp list_hd_static(%{}), do: none()

  @doc """
  Returns the tail of a list.

  For a `non_empty_list(t)`, the tail type is `list(t)`.
  For an improper list `non_empty_list(t, s)`, the tail type is
  `list(t, s) or s` (either the rest of the list or the terminator)
  """
  def list_tl(:term), do: :badnonemptylist
  def list_tl({_, _, _} = node), do: list_tl(unfold(node))
  def list_tl({:type_variables, _} = descr), do: list_tl(monomorphic_descr(descr))

  def list_tl(descr) do
    case :maps.take(:dynamic, descr) do
      :error ->
        static_value = list_tl_static(descr)

        if non_empty_list_only?(descr) and not empty?(static_value) do
          {:ok, static_value}
        else
          :badnonemptylist
        end

      {dynamic, static} ->
        dynamic_value = list_tl_static(dynamic)

        if non_empty_list_only?(static) and not empty?(dynamic_value) do
          {:ok, opt_union(dynamic(dynamic_value), list_tl_static(static))}
        else
          :badnonemptylist
        end
    end
  end

  defp list_tl_static(:term), do: :term

  defp list_tl_static(%{list: bdd}), do: unfold_list_component(list_project_bdd(bdd, 1))

  defp list_tl_static(%{}), do: none()

  # An empty component makes the entire cons cell empty.
  defp list_project_bdd(bdd_leaf(:closed, [head, tail]), 0),
    do: if(empty?(tail), do: @none, else: head)

  defp list_project_bdd(bdd_leaf(:closed, [head, tail]), 1),
    do: if(empty?(head), do: @none, else: tail)

  defp list_project_bdd(bdd, index) do
    {value, false} = tuple_bdd_fetch_static(list_product_bdd(bdd), index)
    value
  end

  defp unfold_list_component(:term), do: :term
  defp unfold_list_component(value) when value == @term, do: :term
  defp unfold_list_component(value), do: unfold(value)

  # Each DNF line is a single cons cell minus some cons cells. A cell whose
  # tail is the list closure of its head prints as non_empty_list/1,2 and,
  # when the empty list is also present, a proper one prints as list/1.
  #
  # A line whose tail is not a stored tail intersects several of them. Such a
  # tail may unfold into a cons cell with the same tail, so the literals are
  # printed instead, as for recursive tuples and maps.
  defp list_to_quoted(bdd, empty?, recur, opts) do
    list_lines_to_quoted(bdd, empty?, recur, opts)
  catch
    :list_literals ->
      top = {:non_empty_list, [], [{:term, [], []}, {:term, [], []}]}
      quoted = boolean_to_quoted(bdd, top, &list_literal_to_quoted(&1, recur, opts))
      if empty?, do: [{:empty_list, [], []} | quoted], else: quoted
  end

  defp list_lines_to_quoted(bdd, empty?, recur, opts) do
    {unions, list_rendered?} =
      bdd
      |> list_product_bdd()
      |> tuple_bdd_to_dnf_with_negations()
      |> Enum.reduce({[], false}, fn {:closed, [head, tail], negs}, {acc, list_rendered?} ->
        negs =
          Enum.filter(negs, fn bdd_leaf(:closed, [neg_head, neg_tail]) ->
            not empty?(bare_intersection(head, neg_head)) and
              not empty?(bare_intersection(tail, neg_tail))
          end)

        case list_line_arguments(head, tail, bdd, negs, recur, opts) do
          :empty ->
            {acc, list_rendered?}

          {name, arguments, negs} ->
            {name, list_rendered?} =
              case {name, arguments} do
                {:non_empty_list, [_]} when empty? -> {:list, true}
                _ -> {name, list_rendered?}
              end

            quoted =
              Enum.reduce(negs, {name, [], arguments}, fn
                bdd_leaf(:closed, [neg_head, neg_tail]), acc ->
                  {neg_name, neg_arguments} =
                    list_pair_arguments(neg_head, neg_tail, recur, opts)

                  {:and, [], [acc, {:not, [], [{neg_name, [], neg_arguments}]}]}
              end)

            {[quoted | acc], list_rendered?}
        end
      end)

    if empty? and not list_rendered? do
      [{:empty_list, [], []} | unions]
    else
      unions
    end
  end

  # A negated list whose element type contains the positive one only removes
  # the lists ending in its base, so it is subtracted from the positive base.
  # Lists with any base are kept as they are, which reads better.
  defp list_line_arguments(head, tail, bdd, negs, recur, opts) do
    case list_pair_base(head, tail) do
      {:ok, base} when negs == [] ->
        {:non_empty_list, list_canonical_to_quoted(head, base, recur, opts), negs}

      {:ok, base} ->
        if subtype?(@not_non_empty_list, base) do
          {:non_empty_list, list_canonical_to_quoted(head, base, recur, opts), negs}
        else
          list_subtract_negative_bases(head, base, negs, recur, opts)
        end

      :error ->
        tails =
          for {pos, _} <- bdd_to_dnf(bdd),
              bdd_leaf(:closed, [_, stored]) <- :lists.reverse(pos),
              do: stored

        case Enum.find(tails, &(&1 == tail or equal?(&1, tail))) do
          nil -> throw(:list_literals)
          stored -> {:list_cons, [recur.(head, opts), recur.(stored, opts)], negs}
        end
    end
  end

  defp list_subtract_negative_bases(head, base, negs, recur, opts) do
    {base, negs} =
      Enum.reduce(negs, {base, []}, fn bdd_leaf(:closed, [neg_head, neg_tail]) = neg,
                                       {base, negs} ->
        with true <- subtype?(head, neg_head),
             {:ok, neg_base} <- list_pair_base(neg_head, neg_tail) do
          {bare_difference(base, neg_base), negs}
        else
          _ -> {base, [neg | negs]}
        end
      end)

    if empty?(base) do
      :empty
    else
      # The new base may make some remaining negations disjoint.
      positive = list_cons_static(head, list_closure_node(head, base))
      negs = Enum.filter(negs, &(not empty?(bare_intersection(positive, %{list: &1}))))
      {:non_empty_list, list_canonical_to_quoted(head, base, recur, opts), Enum.reverse(negs)}
    end
  end

  defp list_pair_arguments(head, tail, recur, opts) do
    case list_pair_base(head, tail) do
      {:ok, base} -> {:non_empty_list, list_canonical_to_quoted(head, base, recur, opts)}
      :error -> {:list_cons, [recur.(head, opts), recur.(tail, opts)]}
    end
  end

  # Returns the base of the tail when it is the list closure of the head.
  defp list_pair_base(head, {_, {:list_closure, head, base}, _}), do: {:ok, base}
  defp list_pair_base(:term, :term), do: {:ok, @not_non_empty_list}

  defp list_pair_base(head, tail) do
    case unfold(tail) do
      %{} = unfolded ->
        base = Map.delete(unfolded, :list)

        if equal?(tail, bare_union(base, list_cons_static(head, list_closure_node(head, base)))),
          do: {:ok, base},
          else: :error

      # A tail with variables at the top level is printed as it is
      {:type_variables, _} ->
        :error
    end
  end

  # Returns the arguments to print a non empty list with the given list and
  # base types. A single argument is returned if the list is proper.
  defp list_canonical_to_quoted(list_type, base, recur, opts) do
    cond do
      subtype?(base, @empty_list) ->
        [recur.(list_type, opts)]

      # The base can only be printed as term() if the list type is also term(),
      # as non_empty_list(list_type, term()) folds the lists in term() into list_type.
      subtype?(@not_non_empty_list, base) ->
        term = {:term, [], []}

        if term_type?(list_type) do
          [term, term]
        else
          [recur.(list_type, opts), {:not, [], [{:non_empty_list, [], [term, term]}]}]
        end

      true ->
        [recur.(list_type, opts), recur.(base, opts)]
    end
  end

  defp list_literal_to_quoted(
         bdd_leaf(:closed, [head, {_, {:list_closure, head, base}, _}]),
         recur,
         opts
       ) do
    args = if base == @empty_list, do: [head], else: [head, base]
    {:non_empty_list, [], Enum.map(args, &recur.(&1, opts))}
  end

  defp list_literal_to_quoted(bdd_leaf(:closed, [head, tail]), recur, opts),
    do: {:list_cons, [], [recur.(head, opts), recur.(tail, opts)]}

  defp list_closure_to_quoted(head, base, recur, opts) when base == @empty_list,
    do: {:list, [], [recur.(head, opts)]}

  defp list_closure_to_quoted(head, base, recur, opts),
    do:
      {:or, [],
       [recur.(base, opts), {:non_empty_list, [], [recur.(head, opts), recur.(base, opts)]}]}

  defp homogeneous_list_bdd(bdd_leaf(:closed, [head, {_, {:list_closure, node_head, base}, _}])) do
    if head == node_head, do: {:ok, head, base}, else: :error
  end

  defp homogeneous_list_bdd(bdd) do
    case list_product_bdd(bdd) |> tuple_bdd_to_dnf_with_negations() do
      [{:closed, [head, {_, {:list_closure, node_head, base}, _}], []}]
      when head == node_head ->
        {:ok, head, base}

      _ ->
        :error
    end
  end

  defp homogeneous_list_leaf(bdd_leaf(:closed, [head, {_, {:list_closure, head, base}, _}])),
    do: {:ok, head, base}

  defp homogeneous_list_leaf(_bdd), do: :error

  ## Dynamic
  #
  # A type with a dynamic component is a gradual type; without, it is a static
  # type. The dynamic component itself is a static type; hence, any gradual type
  # can be written using a pair of static types as the union:
  #
  # `type = (dynamic_component and dynamic()) or static_component`
  #
  # where the `static_component` is simply the rest of the `descr`, and `dynamic()`
  # is the base type that can represent any value at runtime. The dynamic and
  # static parts can be considered separately for a mixed-typed analysis. For
  # example, the type
  #
  # `type = (dynamic() and integer()) or boolean()`
  #
  # denotes an expression that evaluates to booleans or integers; however, there is
  # uncertainty about the source of these integers. In static mode, the
  # type-checker refuses to apply a function of type `boolean() -> boolean()` to
  # this argument (since the argument may turn out to be an integer()), but in
  # dynamic mode, it considers the type obtained by replacing `dynamic()` with
  # `none()` (that is, `boolean()`), accepts the application, but types it with a
  # type that contains `dynamic()`.
  #
  # When pattern matching on an expression of type `type`, the static part (here,
  # booleans) has to be handled exhaustively. In contrast, the dynamic part can
  # produce potential warnings in specific user-induced conditions, such as asking
  # for stronger enforcement of static types.
  #
  # During construction and through set operations, we maintain the invariant that
  # the dynamic component is a supertype of the static one, formally
  # `dynamic_component >= static_component`
  #
  # With this invariant, the dynamic component always represents every value that
  # a given gradual type can take at runtime, allowing us to simplify set operations,
  # compared, for example, to keeping only the extra dynamic type that can obtained
  # on top of the static type. Though, the latter may be used for printing purposes.
  #
  # There are two ways for a descr to represent a static type: either the
  # `:dynamic` field is absent, or it contains a type equal to the static component
  # (that is, there are no extra dynamic values).

  defp dynamic_union(:term, _other, _fun), do: :term
  defp dynamic_union(_other, :term, _fun), do: :term

  defp dynamic_union(left, right, fun), do: symmetrical_merge(left, right, fun)

  defp dynamic_intersection(:term, other, _fun), do: other
  defp dynamic_intersection(other, :term, _fun), do: other

  defp dynamic_intersection(left, right, fun), do: symmetrical_intersection(left, right, fun)

  defp dynamic_difference(left, descr, _fun) when descr == %{}, do: left
  defp dynamic_difference(_left, :term, _fun), do: @none

  defp dynamic_difference(left, right, fun) do
    :maps.fold(
      fn key, v2, map ->
        case map do
          %{^key => v1} ->
            value = fun.(key, v1, v2)

            if value in @empty_difference do
              Map.delete(map, key)
            else
              %{map | key => value}
            end

          %{} ->
            map
        end
      end,
      unfold(left),
      unfold(right)
    )
  end

  defp dynamic_to_quoted(descr, recur, opts) do
    cond do
      # We check for :term literally instead of using term_type?
      # because we check for term_type? in to_quoted before we
      # compute the bare_difference(dynamic, static).
      descr == :term ->
        [{:dynamic, [], []}]

      single = indivisible_bitmap(descr, opts) ->
        [single]

      empty?(descr) ->
        []

      true ->
        case non_term_type_to_quoted(descr, recur, opts) do
          {:none, _meta, []} = none -> [none]
          descr -> [{:dynamic, [], [descr]}]
        end
    end
  end

  defp indivisible_bitmap(descr, opts) do
    with true <- Keyword.get(opts, :skip_dynamic_for_indivisible, true),
         %{bitmap: bitmap} when map_size(descr) == 1 and bitmap != @bit_bitstring <- descr,
         [single] <- bitmap_to_quoted(bitmap) do
      single
    else
      _ -> nil
    end
  end

  ## Map
  #
  # Maps are represented as BDDs whose literals are `bdd_leaf(tag_or_domains, fields)`,
  # where `tag_or_domains` is either :closed or :open, or an orddict from domain keys
  # (@domain_key_types) to types, and `fields` is an orddict of atom keys (:foo, :bar, ...)
  # to `{type, optional?}` pairs.
  #
  # For instance, the type `%{atom() => integer()}` is the type of maps where atom keys
  # map to integers, without any non-atom keys. It is represented using the map literal
  # `bdd_leaf([atom: integer()], [])`, with no defined keys. Domain values are implicitly optional.
  #
  # The type `%{..., atom() => integer()}` represents maps with atom keys bound to integers,
  # and other keys bound to any type. It will be represented using a map domain that maps
  # atom to `integer()`, and every other domain key to `term()`.

  @doc """
  Converts a type into domain keys.
  """
  def to_domain_keys(:term), do: @domain_key_types
  def to_domain_keys({_, _, _} = node), do: to_domain_keys(unfold(node))
  def to_domain_keys({:type_variables, _} = descr), do: to_domain_keys(monomorphic_descr(descr))

  def to_domain_keys(%{dynamic: dynamic}), do: to_domain_keys(dynamic)

  def to_domain_keys(key_descr) do
    :maps.fold(
      fn type_kind, type, acc ->
        cond do
          type_kind == :list and
              match?(%{bitmap: bitmap} when (bitmap &&& @bit_empty_list) != 0, key_descr) ->
            acc

          type_kind == :atom and match?({:union, _}, type) ->
            acc

          type_kind == :bitmap ->
            bitmap_to_domain_keys(type, acc)

          not empty?(%{type_kind => type}) ->
            [type_kind | acc]

          true ->
            acc
        end
      end,
      [],
      key_descr
    )
  end

  defp bitmap_to_domain_keys(bitmap, acc) do
    acc = if (bitmap &&& @bit_binary) != 0, do: [:binary | acc], else: acc

    acc =
      if (bitmap &&& @bit_bitstring_no_binary) != 0, do: [:bitstring_no_binary | acc], else: acc

    acc = if (bitmap &&& @bit_empty_list) != 0, do: [:list | acc], else: acc
    acc = if (bitmap &&& @bit_integer) != 0, do: [:integer | acc], else: acc
    acc = if (bitmap &&& @bit_float) != 0, do: [:float | acc], else: acc
    acc = if (bitmap &&& @bit_pid) != 0, do: [:pid | acc], else: acc
    acc = if (bitmap &&& @bit_port) != 0, do: [:port | acc], else: acc
    acc = if (bitmap &&& @bit_reference) != 0, do: [:reference | acc], else: acc
    acc
  end

  defp domain_key_to_descr(:atom), do: atom()
  defp domain_key_to_descr(:bitstring_no_binary), do: bitstring_no_binary()
  defp domain_key_to_descr(:binary), do: binary()
  defp domain_key_to_descr(:integer), do: integer()
  defp domain_key_to_descr(:float), do: float()
  defp domain_key_to_descr(:pid), do: pid()
  defp domain_key_to_descr(:port), do: port()
  defp domain_key_to_descr(:reference), do: reference()
  defp domain_key_to_descr(:fun), do: fun()
  defp domain_key_to_descr(:tuple), do: tuple()
  defp domain_key_to_descr(:map), do: open_map()
  defp domain_key_to_descr(:list), do: @list_top

  defp map_descr(tag, pairs) do
    {fields, domains, dynamic_fields, dynamic_domains, dynamic?, static_empty?} =
      map_descr_pairs(pairs)

    dynamic_descr = map_descr_static(tag, dynamic_fields, dynamic_domains)

    cond do
      not dynamic? -> dynamic_descr
      static_empty? -> %{dynamic: dynamic_descr}
      true -> Map.put(map_descr_static(tag, fields, domains), :dynamic, dynamic_descr)
    end
  end

  defp map_descr_static(tag, fields, []) do
    %{map: map_new(tag, fields)}
  end

  defp map_descr_static(:open, fields, domains) do
    value = term()
    domains = fields_put_all_new(domains, @domain_key_types, value)
    %{map: map_new(domains, fields)}
  end

  defp map_descr_static(_tag, fields, domains) do
    %{map: map_new(domains, fields)}
  end

  defp map_put_domain(domain, domain_keys, value) when is_list(domain_keys) do
    map_put_domain(domain, :lists.usort(domain_keys), value, value)
  end

  defp map_put_domain([{k1, v1} | t1], [k2 | _] = keys, initial, value) when k1 < k2 do
    [{k1, v1} | map_put_domain(t1, keys, initial, value)]
  end

  defp map_put_domain([{k1, v1} | t1], [k1 | keys], _initial, value) do
    [{k1, bare_union(v1, value)} | map_put_domain(t1, keys, value, value)]
  end

  defp map_put_domain(domain, [k2 | keys], initial, value) do
    [{k2, initial} | map_put_domain(domain, keys, initial, value)]
  end

  defp map_put_domain(domain, [], _initial, _value), do: domain

  defp map_descr_pairs(pairs) do
    {fields, domains, dynamic_fields, dynamic_domains, dynamic?, static_possible?} =
      :lists.foldl(
        fn
          {key, {value, optional?}}, acc when is_atom(key) and is_boolean(optional?) ->
            map_descr_pair(key, value, optional?, acc)

          {key, value}, acc when is_list(key) ->
            map_descr_domain(key, value, acc)
        end,
        {[], @fields_new, [], @fields_new, false, false},
        pairs
      )

    {fields_from_reverse_list(fields), domains, fields_from_reverse_list(dynamic_fields),
     dynamic_domains, dynamic?, static_possible?}
  end

  defp map_descr_domain(
         key,
         value,
         {fields, domains, dynamic_fields, dynamic_domains, dynamic?, static_empty?}
       ) do
    {dynamic_value, static_value, value_dynamic?} = split_dynamic(value)
    dynamic? = dynamic? or value_dynamic?

    {fields, map_put_domain(domains, key, static_value), dynamic_fields,
     map_put_domain(dynamic_domains, key, dynamic_value), dynamic?, static_empty?}
  end

  defp map_descr_pair(
         key,
         value,
         optional?,
         {fields, domains, dynamic_fields, dynamic_domains, dynamic?, static_empty?}
       ) do
    {dynamic_value, static_value, value_dynamic?} = split_dynamic(value)
    dynamic? = dynamic? or value_dynamic?
    static_empty? = static_empty? or (not optional? and static_value == @none)

    {[{key, {static_value, optional?}} | fields], domains,
     [{key, {dynamic_value, optional?}} | dynamic_fields], dynamic_domains, dynamic?,
     static_empty?}
  end

  # Gets the default type associated to atom keys in a map.
  defp map_key_tag_to_field(:open), do: {term(), true}
  defp map_key_tag_to_field(:closed), do: {none(), true}
  defp map_key_tag_to_field(domains), do: {fields_get(domains, :atom, none()), true}

  # Gets the domain type association to a map. Domain values are stored without
  # an optional marker, so no conversion is necessary here.
  @compile {:inline, map_domain_tag_to_type: 2}
  defp map_domain_tag_to_type(:open, _key), do: term()
  defp map_domain_tag_to_type(:closed, _key), do: none()

  defp map_domain_tag_to_type(domain, key) when is_list(domain) do
    fields_get(domain, key, none())
  end

  defp map_new(tag, fields), do: bdd_leaf_new(tag, fields)

  defp map_leaf_empty?(bdd_leaf(tag, fields)), do: map_line_empty?(tag, fields, [])

  defp map_only?(descr), do: empty?(Map.delete(descr, :map))

  defp map_union(bdd_leaf(:open, []) = leaf, _), do: leaf
  defp map_union(_, bdd_leaf(:open, []) = leaf), do: leaf
  defp map_union(bdd1, bdd2), do: bdd_union(bdd1, bdd2)

  defp map_intersection(bdd_leaf(:open, []), bdd), do: bdd
  defp map_intersection(bdd, bdd_leaf(:open, [])), do: bdd
  defp map_intersection(bdd1, bdd2), do: bdd_intersection(bdd1, bdd2)

  defp map_difference(_, bdd_leaf(:open, [])), do: :bdd_bot
  defp map_difference(bdd_leaf(:open, []), bdd2) when is_tuple(bdd2), do: bdd_negation(bdd2)
  defp map_difference(bdd1, bdd2), do: bdd_difference(bdd1, bdd2)

  defp map_literal_intersection(tag1, map1, tag2, map2),
    do: map_literal_intersection(tag1, map1, tag2, map2, &bare_intersection/2, @empty_memo)

  # Intersects two map literals; throws if their intersection is empty.
  #
  # The emptiness checks of fields run inside fields_merge/3 callbacks and
  # may end in a throw, so the memo is only read here: the coinductive
  # assumptions and the results found so far are used, while the results
  # found by these checks are not returned. Forgetting results is sound.
  #
  # Both open: the result is open.
  defp map_literal_intersection(:open, map1, :open, map2, intersection_fun, memo) do
    new_fields =
      fields_merge(
        fn _key, {type1, optional1?}, {type2, optional2?} ->
          optional? = optional1? and optional2?
          type = intersection_fun.(type1, type2)
          if not optional? and memo_drop(empty_seen?(type, memo)), do: throw(:empty)
          {type, optional?}
        end,
        map1,
        map2
      )

    {:open, new_fields}
  end

  # Both closed: the result is closed.
  defp map_literal_intersection(:closed, map1, :closed, map2, intersection_fun, memo) do
    {:closed, map_literal_intersection_closed(map1, map2, intersection_fun, memo)}
  end

  # Open and closed: result is closed, all fields from open should be in closed, except not_set ones.
  defp map_literal_intersection(:open, open, :closed, closed, intersection_fun, memo) do
    {:closed, map_literal_intersection_open_closed(open, closed, intersection_fun, memo)}
  end

  defp map_literal_intersection(:closed, closed, :open, open, intersection_fun, memo) do
    {:closed, map_literal_intersection_open_closed(open, closed, intersection_fun, memo)}
  end

  # At least one tag is a tag-domain pair.
  defp map_literal_intersection(
         tag_or_domains1,
         map1,
         tag_or_domains2,
         map2,
         intersection_fun,
         memo
       ) do
    default1 = map_key_tag_to_field(tag_or_domains1)
    default2 = map_key_tag_to_field(tag_or_domains2)

    # Compute the new domain
    tag_or_domains = map_domain_intersection(tag_or_domains1, tag_or_domains2, memo)

    # Go over all fields in map1 and map2 with default atom types atom1 and atom2
    # 1. If key is in both maps, compute non empty intersection (throws if it is empty)
    # 2. If key is only in map1, compute non empty intersection with atom2
    # 3. If key is only in map2, compute non empty intersection with atom1
    # We do that by computing intersection on all key labels in both map1 and map2,
    # using default values when a key is not present.
    {tag_or_domains,
     fields_merge_with_defaults(map1, default1, map2, default2, fn _key, {v1, o1}, {v2, o2} ->
       optional? = o1 and o2
       type = intersection_fun.(v1, v2)
       if not optional? and memo_drop(empty_seen?(type, memo)), do: throw(:empty)
       {type, optional?}
     end)}
  end

  # Compute the intersection of two tags or tag-domain pairs.
  #
  # The `memo` is the emptiness one: recursive domain values reach this
  # function from within `map_empty?`, and restarting the emptiness check
  # from scratch on such values would never detect the cycle.
  defp map_domain_intersection(:closed, _, _memo), do: :closed
  defp map_domain_intersection(_, :closed, _memo), do: :closed
  defp map_domain_intersection(:open, tag_or_domains, _memo), do: tag_or_domains
  defp map_domain_intersection(tag_or_domains, :open, _memo), do: tag_or_domains

  defp map_domain_intersection(domains1, domains2, memo) do
    # If the explicit domains are empty, use simple atom tags
    case map_domain_intersection_fields(domains1, domains2, memo) do
      [] -> :closed
      new_domains -> new_domains
    end
  end

  defp map_domain_intersection_fields([{k1, _} | t1], [{k2, _} | _] = l2, memo) when k1 < k2 do
    map_domain_intersection_fields(t1, l2, memo)
  end

  defp map_domain_intersection_fields([{k1, _} | _] = l1, [{k2, _} | t2], memo) when k1 > k2 do
    map_domain_intersection_fields(l1, t2, memo)
  end

  defp map_domain_intersection_fields([{k, type1} | t1], [{_, type2} | t2], memo) do
    inter = bare_intersection(type1, type2)

    if memo_drop(empty_seen?(inter, memo)) do
      map_domain_intersection_fields(t1, t2, memo)
    else
      [{k, inter} | map_domain_intersection_fields(t1, t2, memo)]
    end
  end

  defp map_domain_intersection_fields(_, _, _memo), do: []

  defp map_literal_intersection_open_closed(
         [{k1, f1} | t1],
         [{k2, _} | _] = l2,
         intersection_fun,
         memo
       )
       when k1 < k2 do
    {_, optional1?} = f1

    # If the type in the open map is optional, we continue
    if optional1?,
      do: map_literal_intersection_open_closed(t1, l2, intersection_fun, memo),
      else: throw(:empty)
  end

  defp map_literal_intersection_open_closed(
         [{k1, _} | _] = l1,
         [{k2, f2} | t2],
         intersection_fun,
         memo
       )
       when k1 > k2 do
    # Anything in the closed map not in open is preserved
    [{k2, f2} | map_literal_intersection_open_closed(l1, t2, intersection_fun, memo)]
  end

  defp map_literal_intersection_open_closed(
         [{key, f1} | t1],
         [{_, f2} | t2],
         intersection_fun,
         memo
       ) do
    {v1, optional1?} = f1
    {v2, optional2?} = f2
    optional? = optional1? and optional2?
    type = intersection_fun.(v1, v2)
    if not optional? and memo_drop(empty_seen?(type, memo)), do: throw(:empty)

    [
      {key, {type, optional?}}
      | map_literal_intersection_open_closed(t1, t2, intersection_fun, memo)
    ]
  end

  defp map_literal_intersection_open_closed(t1, t2, _intersection_fun, _memo) do
    if :lists.all(fn {_, {_, optional?}} -> optional? end, t1) do
      t2
    else
      throw(:empty)
    end
  end

  defp map_literal_intersection_closed(
         [{k1, f1} | t1],
         [{k2, _} | _] = l2,
         intersection_fun,
         memo
       )
       when k1 < k2 do
    {_, optional1?} = f1

    if optional1? do
      map_literal_intersection_closed(t1, l2, intersection_fun, memo)
    else
      throw(:empty)
    end
  end

  defp map_literal_intersection_closed(
         [{k1, _} | _] = l1,
         [{k2, f2} | t2],
         intersection_fun,
         memo
       )
       when k1 > k2 do
    {_, optional2?} = f2

    if optional2? do
      map_literal_intersection_closed(l1, t2, intersection_fun, memo)
    else
      throw(:empty)
    end
  end

  defp map_literal_intersection_closed([{key, f1} | t1], [{_, f2} | t2], intersection_fun, memo) do
    {v1, optional1?} = f1
    {v2, optional2?} = f2
    optional? = optional1? and optional2?
    type = intersection_fun.(v1, v2)
    if not optional? and memo_drop(empty_seen?(type, memo)), do: throw(:empty)
    [{key, {type, optional?}} | map_literal_intersection_closed(t1, t2, intersection_fun, memo)]
  end

  defp map_literal_intersection_closed(t1, t2, _intersection_fun, _memo) do
    if :lists.any(fn {_, {_, optional?}} -> not optional? end, t1) or
         :lists.any(fn {_, {_, optional?}} -> not optional? end, t2) do
      throw(:empty)
    end

    []
  end

  defp non_empty_intersection!(type1, type2, intersection_fun) do
    type = intersection_fun.(type1, type2)
    if empty?(type), do: throw(:empty), else: type
  end

  defp map_bdd_to_dnf_remove_empty(bdd) do
    :lists.foldl(
      fn {tag, fields, negs} = line, acc ->
        if map_line_empty?(tag, fields, negs), do: acc, else: [line | acc]
      end,
      [],
      bdd_lines_to_dnf(:map, [], {:open, []}, [], bdd, @empty_memo)
    )
  end

  defp map_bdd_to_dnf_with_empty(bdd) do
    bdd_lines_to_dnf(:map, [], {:open, []}, [], bdd, @empty_memo) |> Enum.reverse()
  end

  # The memo is only read, see map_literal_intersection/6.
  defp map_line_intersection({tag, fields}, bdd_leaf(next_tag, next_fields), memo) do
    try do
      map_literal_intersection(tag, fields, next_tag, next_fields, &bare_intersection/2, memo)
    catch
      :empty -> :empty
    end
  end

  ## Map key functions

  @doc """
  Fetches the type of the value returned by accessing `key` on `map`
  with the assumption that the descr is exclusively a map (or dynamic).

  It returns a two element tuple, `:badkey`, or `:badmap`. The first
  element says if the type is dynamically optional or not, the second
  element is the type. In static mode, optional keys are not allowed.

  Being dynamically optional means that the field may be present
  (while statically optional means we need to consider the field as
  both present and absent).
  """
  def map_fetch_key(:term, _key), do: :badmap

  def map_fetch_key({_, _, _} = node, key),
    do: map_fetch_key(unfold(node), key)

  def map_fetch_key({:type_variables, _} = descr, key),
    do: map_fetch_key(monomorphic_descr(descr), key)

  def map_fetch_key(%{} = descr, key) when is_atom(key) do
    case :maps.take(:dynamic, descr) do
      :error ->
        with true <- descr_key?(descr, :map) and map_only?(descr),
             {static_type, static_optional?} <- map_fetch_key_static(descr, key, true) do
          if static_optional? or empty?(static_type) do
            :badkey
          else
            {false, static_type}
          end
        else
          false -> :badmap
          :badmap -> :badmap
        end

      {dynamic, static} ->
        with true <- descr_key?(dynamic, :map) and map_only?(static),
             {dynamic_type, dynamic_optional?} <- map_fetch_key_static(dynamic, key, true) do
          {static_type, static_optional?} = map_fetch_key_static(static, key, false)

          if static_optional? or empty?(dynamic_type) do
            :badkey
          else
            {dynamic_optional?, opt_union(dynamic(dynamic_type), static_type)}
          end
        else
          false -> :badmap
          :badmap -> :badmap
        end
    end
  end

  # Optimization for bdd leafs
  defp map_fetch_key_static(%{map: bdd_leaf(tag, fields) = leaf}, key, badmap_when_empty?) do
    if map_leaf_empty?(leaf) do
      if badmap_when_empty?, do: :badmap, else: {none(), false}
    else
      map_fetch_field(tag, fields, key)
    end
  end

  defp map_fetch_key_static(%{map: bdd}, key, badmap_when_empty?) do
    case map_bdd_to_dnf_remove_empty(bdd) do
      [] -> if badmap_when_empty?, do: :badmap, else: {none(), false}
      dnf -> map_dnf_fetch_static(dnf, key)
    end
  end

  defp map_fetch_key_static(%{}, _key, _badmap_when_empty?), do: {none(), false}
  defp map_fetch_key_static(:term, _key, _badmap_when_empty?), do: {term(), true}

  # Takes a map DNF with non-empty lines and returns the union of
  # present-value types a key can take and whether the key is optional.
  defp map_dnf_fetch_static(dnf, key) do
    :lists.foldl(
      fn {tag, fields, negs}, acc ->
        case map_split_key_line(tag, fields, negs, key, acc) do
          {acc, _field, _bdd, _negative} -> acc
          :empty -> acc
        end
      end,
      {none(), false},
      dnf
    )
  end

  # Add the possible old field to acc, and keep the split for updating the map.
  # The DNF lines are non-empty, so without negatives the field is kept as is.
  defp map_split_key_line(tag, fields, [], key, acc) do
    {field, bdd} = map_pop_key_bdd(tag, fields, key)
    {field_opt_union(field, acc, %{}), field, bdd, []}
  end

  defp map_split_key_line(tag, fields, negs, key, acc) do
    {field, bdd} = map_pop_key_bdd(tag, fields, key)

    case map_split_negative_pairs_key(negs, key) do
      :empty ->
        :empty

      negative ->
        # Negatives can only remove values from the field, so if adding
        # the whole field does not change acc, there is nothing to remove
        full_acc = field_opt_union(field, acc, %{})

        acc =
          cond do
            full_acc == acc ->
              acc

            map_pair_projection_keeps_full_fst?(negative, bdd) ->
              full_acc

            true ->
              :lists.foldl(
                fn {field, _}, acc -> field_opt_union(field, acc, %{}) end,
                acc,
                map_remove_negative(negative, field, bdd)
              )
          end

        {acc, field, bdd, negative}
    end
  end

  defp map_split_negative_pairs_key(negs, key), do: map_split_negative_pairs_key(negs, key, [])

  defp map_split_negative_pairs_key([bdd_leaf(:open, []) | _negs], _key, _acc), do: :empty

  defp map_split_negative_pairs_key([bdd_leaf(tag, fields) | negs], key, acc),
    do: map_split_negative_pairs_key(negs, key, [map_pop_key_bdd(tag, fields, key) | acc])

  defp map_split_negative_pairs_key([], _key, acc), do: acc

  # Projection shortcuts for the pair-shaped map split below. These are
  # existential checks: if at least one remaining-map sample avoids all negative
  # remaining maps, the full key-value side survives; dually, if at least one
  # key-value sample avoids all negative key values, the full map-shape side
  # survives. If neither shortcut applies, we fall back to the regular split.
  #
  # As the lines are not empty, if every negative remaining map requires a key
  # the remaining map may not have, the remaining map without those keys avoids
  # them all, so we can skip computing the union of the negatives.
  defp map_pair_projection_keeps_full_fst?(negative, bdd_leaf(_, fields) = bdd) do
    :lists.all(
      fn {_neg_value, bdd_leaf(_, neg_fields)} -> map_line_avoids_neg?(fields, neg_fields) end,
      negative
    ) or map_pair_projection_keeps_full_fst_union?(negative, bdd)
  end

  defp map_pair_projection_keeps_full_fst_union?(negative, bdd) do
    neg_bdd =
      :lists.foldl(
        fn {_neg_value, neg_bdd}, acc -> map_union(neg_bdd, acc) end,
        :bdd_bot,
        negative
      )

    not map_empty?(map_difference(bdd, neg_bdd))
  end

  defp map_pair_projection_keeps_full_snd?(negative, field) do
    neg_field =
      :lists.foldl(
        fn {neg_field, _neg_bdd}, acc -> field_union(neg_field, acc) end,
        {none(), false},
        negative
      )

    not field_empty?(field_difference(field, neg_field))
  end

  # Remove negatives:
  # {t, s} \ {t₁, s₁} = {t \ t₁, s} ∪ {t ∩ t₁, s \ s₁}
  defp map_remove_negative(negative, value, bdd) do
    :lists.foldl(
      fn {neg_field, neg_bdd}, acc ->
        :lists.foldl(
          fn {field, bdd}, acc ->
            # If the negative tag is closed, then they are likely disjoint,
            # so we can drastically cut down the amount of operations.
            if match?(bdd_leaf(:closed, _), neg_bdd) and
                 map_empty?(map_intersection(bdd, neg_bdd)) do
              [{field, bdd} | acc]
            else
              intersection_field = field_intersection(field, neg_field)

              if field_empty?(intersection_field) do
                [{field, bdd} | acc]
              else
                diff_bdd = map_difference(bdd, neg_bdd)

                if map_empty?(diff_bdd) do
                  prepend_map_pair_unless_empty_diff(field, neg_field, bdd, acc)
                else
                  acc = [{intersection_field, diff_bdd} | acc]
                  prepend_map_pair_unless_empty_diff(field, neg_field, bdd, acc)
                end
              end
            end
          end,
          [],
          acc
        )
      end,
      [{value, bdd}],
      negative
    )
  catch
    :empty -> []
  end

  defp map_pop_key_bdd(tag, fields, key) do
    case fields_take(key, fields) do
      {field, fields} -> {field, map_new(tag, fields)}
      :error -> {map_key_tag_to_field(tag), map_new(tag, fields)}
    end
  end

  defp prepend_map_pair_unless_empty_diff(field, neg_field, bdd, acc) do
    diff_field = field_difference(field, neg_field)
    if field_empty?(diff_field), do: acc, else: [{diff_field, bdd} | acc]
  end

  @doc """
  Returns the map converted into a list.
  """
  def map_to_list(descr, fun \\ &tuple([&1, &2]))

  def map_to_list(:term, _fun), do: :badmap
  def map_to_list({_, _, _} = node, fun), do: map_to_list(unfold(node), fun)

  def map_to_list({:type_variables, _} = descr, fun),
    do: map_to_list(monomorphic_descr(descr), fun)

  def map_to_list(descr, fun) do
    case :maps.take(:dynamic, descr) do
      :error ->
        if map_only?(descr) do
          map_to_list_static(descr, fun)
        else
          :badmap
        end

      {dynamic, static} ->
        if map_only?(static) do
          with {:ok, dynamic_type} <- map_to_list_static(dynamic, fun) do
            # The static part may hold no map, even if it has a map BDD
            case map_to_list_static(static, fun) do
              {:ok, static_type} -> {:ok, opt_union(static_type, dynamic(dynamic_type))}
              :badmap -> {:ok, dynamic(dynamic_type)}
            end
          end
        else
          :badmap
        end
    end
  end

  defp map_to_list_static(%{map: bdd}, fun) do
    case map_bdd_to_dnf_remove_empty(bdd) do
      [] ->
        :badmap

      dnf ->
        case map_to_list_static(bdd, dnf, fun) do
          value when value == @none ->
            {:ok, empty_list()}

          inner ->
            if has_empty_map?(dnf) do
              {:ok, list(inner)}
            else
              {:ok, non_empty_list(inner)}
            end
        end
    end
  end

  defp map_to_list_static(%{}, _fun) do
    :badmap
  end

  defp map_to_list_static(:term, fun) do
    {:ok, list(fun.(term(), term()))}
  end

  defp has_empty_map?(dnf) do
    :lists.any(
      fn {_, fields, negs} ->
        :lists.all(fn {_key, {_value, optional?}} -> optional? end, fields_to_list(fields)) and
          :lists.all(
            fn bdd_leaf(_, fields) ->
              not :lists.all(
                fn {_key, {_value, optional?}} -> optional? end,
                fields_to_list(fields)
              )
            end,
            negs
          )
      end,
      dnf
    )
  end

  defp map_to_list_static(bdd, dnf, fun) do
    try do
      # Check if any line in the DNF represents an open map or compute the union of domain keys types
      :lists.foldl(
        fn
          {tag_or_domains, _fields, _negs}, acc ->
            case tag_or_domains do
              :open ->
                # A negation cannot make an open map closed without cancelling it completely,
                # which is filtered by `map_bdd_to_dnf_*/1`.
                throw(:open)

              domains when is_list(domains) ->
                fields_fold(domains, acc, fn domain_key, value, acc ->
                  if empty?(value) do
                    acc
                  else
                    opt_union(acc, fun.(domain_key_to_descr(domain_key), value))
                  end
                end)

              _ ->
                acc
            end
        end,
        none(),
        dnf
      )
    catch
      :open -> fun.(term(), term())
    else
      domain_keys_type ->
        {_seen, acc} =
          bdd_reduce(bdd, {%{}, domain_keys_type}, fn bdd_leaf(_tag, fields), seen_acc ->
            fields_fold(fields, seen_acc, fn key, {_type, _optional?}, {seen, acc} ->
              if Map.has_key?(seen, key) do
                {seen, acc}
              else
                {value, _optional?} = map_dnf_fetch_static(dnf, key)
                seen = Map.put(seen, key, [])

                if empty?(value) do
                  {seen, acc}
                else
                  {seen, opt_union(acc, fun.(atom([key]), value))}
                end
              end
            end)
          end)

        acc
    end
  end

  @doc """
  Updates `key_descr` in `descr` with `type`.

  `key_descr` is split into optional and required keys and tracked accordingly.
  The gradual aspect of `key_descr` does not impact the return type.

  `type` may also be `:delete`, which removes the key.

  `on_missing` says what to do when the key may be absent:

    * `:force` - forces the key into existence
    * `:keep` - leaves the map unchanged
    * `:reject` - excludes that case from the result,
      as the key is expected to exist

  The `return_type?` flag is used for optimizations purposes. If set to false,
  the returned `type` should not be used, as it will be imprecise.

  It returns `{type, descr, errors}`, `:badmap`, `{:error, errors}`.
  The list of `errors` may be empty, which implies a bad domain.
  """
  def map_update(descr, key_descr, type, on_missing, return_type?)
      when on_missing in [:force, :keep, :reject] and is_boolean(return_type?) do
    {descr, field} =
      case type do
        :delete -> {descr, {none(), true}}
        %{dynamic: dynamic} -> {map_gradual(descr), {dynamic, false}}
        {:type_variables, _} -> map_gradual_value(descr, type)
        _ -> {descr, {type, false}}
      end

    split_keys = map_split_keys_and_domains(key_descr)
    map_update_unchecked(descr, split_keys, {{:constant, field}, on_missing}, return_type?)
  end

  @doc """
  Updates `key_descr` in `descr` with `type_fun`.

  This is a more general version of `map_update/5`: the third argument is an
  anonymous function that receives the current value and whether it is optional.
  For a gradual map, the value passed to the callback is gradual too. A returned
  dynamic wrapper is removed before rebuilding the map; the map's gradual component
  is handled by the update itself.
  """
  def map_update_fun(descr, key_descr, type_fun, on_missing, return_type?)
      when on_missing in [:force, :keep, :reject] and is_boolean(return_type?) do
    gradual? = gradual?(descr)

    type_fun = fn value, optional? ->
      value = if gradual?, do: dynamic(value), else: value
      {new_value, new_optional?} = type_fun.(value, optional?)

      new_value = upper_bound(new_value)

      {new_value, new_optional?}
    end

    split_keys = map_split_keys_and_domains(key_descr)
    map_update_unchecked(descr, split_keys, {{:callback, type_fun}, on_missing}, return_type?)
  end

  defp map_gradual_value(descr, type) do
    if gradual?(type),
      do: {map_gradual(descr), {upper_bound(type), false}},
      else: {descr, {type, false}}
  end

  # A gradual value makes the whole map gradual. If the static part may
  # hold something other than maps, we return term(), which is a badmap.
  defp map_gradual(:term), do: :term
  defp map_gradual({_, _, _} = node), do: map_gradual(unfold(node))
  defp map_gradual({:type_variables, _} = descr), do: map_gradual(monomorphic_descr(descr))

  defp map_gradual(descr) do
    if map_only?(Map.delete(descr, :dynamic)), do: dynamic(descr), else: :term
  end

  defp map_update_unchecked(:term, _split_keys, _operation, _return_type?), do: :badmap

  defp map_update_unchecked({_, _, _} = node, split_keys, operation, return_type?),
    do: map_update_unchecked(unfold(node), split_keys, operation, return_type?)

  defp map_update_unchecked({:type_variables, _} = descr, split_keys, operation, return_type?),
    do: map_update_unchecked(monomorphic_descr(descr), split_keys, operation, return_type?)

  defp map_update_unchecked(descr, split_keys, operation, return_type?) do
    case :maps.take(:dynamic, descr) do
      :error ->
        with true <- descr_key?(descr, :map) and map_only?(descr),
             {type, descr, errors, found?} <-
               map_update_static(descr, split_keys, operation, return_type?, true) do
          if found? do
            {type, descr, errors}
          else
            {:error, errors}
          end
        else
          false -> :badmap
          :badmap -> :badmap
        end

      {dynamic, static} ->
        with true <- descr_key?(dynamic, :map) and map_only?(static),
             {dynamic_value, dynamic_descr, dynamic_errors, dynamic_found?} <-
               map_update_static(dynamic, split_keys, operation, return_type?, false) do
          {static_value, static_descr, static_errors, _static_found?} =
            case map_update_static(static, split_keys, operation, return_type?, true) do
              :badmap -> {none(), none(), [], false}
              result -> result
            end

          # We can exceptionally check for none() here because
          # we already check for empty downstream
          if dynamic_found? do
            {opt_union(static_value, dynamic(dynamic_value)),
             opt_union(static_descr, dynamic(dynamic_descr)), static_errors ++ dynamic_errors}
          else
            {:error, static_errors ++ dynamic_errors}
          end
        else
          false -> :badmap
          :badmap -> :badmap
        end
    end
  end

  # Update leaf case
  defp map_update_static(
         %{map: bdd_leaf(tag, fields) = leaf},
         split_keys,
         operation,
         return_type?,
         static?
       ) do
    if map_leaf_empty?(leaf) do
      :badmap
    else
      map_update_static_dnf(
        leaf,
        [{tag, fields, []}],
        split_keys,
        operation,
        return_type?,
        static?
      )
    end
  end

  defp map_update_static(%{map: bdd}, split_keys, operation, return_type?, static?) do
    case map_bdd_to_dnf_remove_empty(bdd) do
      [] -> :badmap
      dnf -> map_update_static_dnf(bdd, dnf, split_keys, operation, return_type?, static?)
    end
  end

  defp map_update_static(%{}, _split_keys, _operation, _return_type?, _static?) do
    {none(), none(), [], false}
  end

  defp map_update_static(:term, split_keys, operation, return_type?, static?) do
    map_update_static(%{map: @map_top}, split_keys, operation, return_type?, static?)
  end

  defp map_update_static_dnf(bdd, dnf, split_keys, operation, return_type?, static?) do
    {required_keys, optional_keys, maybe_negated_set, required_domains, optional_domains} =
      split_keys

    {_, on_missing} = operation
    force? = on_missing == :force
    accepts_missing? = on_missing != :reject

    optional_keys =
      ((map_keys_from_negated_set(maybe_negated_set, bdd) -- optional_keys) -- required_keys) ++
        optional_keys

    {found?, value, domains, errors} =
      if force? and not return_type? do
        {false, none(), required_domains ++ optional_domains, []}
      else
        # The named keys are only checked for existence, their values are
        # accumulated by map_update_named_keys/8 below
        callback = fn -> map_update_any_named_key?(dnf, required_keys ++ optional_keys) end

        # Required domains must be found
        {found_required?, matched_required_domains, missing_domains, value} =
          map_update_get_domains(dnf, required_domains, none(), return_type?, callback)

        # Optional domains can be missing
        {found_optional?, matched_optional_domains, _, value} =
          map_update_get_domains(dnf, optional_domains, value, return_type?, callback)

        errors = :lists.map(&{:baddomain, domain_key_to_descr(&1)}, missing_domains)

        domains =
          if accepts_missing?,
            do: required_domains ++ optional_domains,
            else: matched_required_domains ++ matched_optional_domains

        {found_required? or found_optional?, value, domains, errors}
      end

    update_domains? = domains != [] and (found? or accepts_missing?)
    found? = if update_domains?, do: found? or force?, else: found?

    # Named keys are updated below and unioned into the updated domains
    {descr, build_optional?} =
      cond do
        maybe_negated_set ->
          # The key may be any atom outside of a finite set, so it may hit any
          # of the named keys and the atom domain, which we update all at once.
          # A key is either an atom or not, so other domains are updated
          # separately and unioned. However, when putting a key that may be in
          # any domain, we update all of them at once, as the union of both
          # grows on chained puts. This is not necessary when absent keys are
          # kept, as keys are not added.
          atom_keys = :lists.usort(optional_keys ++ :sets.to_list(maybe_negated_set))
          domains = if update_domains?, do: :lists.usort(domains), else: []

          {box_domains, widen_domains} =
            if elem(operation, 1) != :keep and length(domains) == length(@domain_key_types),
              do: {domains, []},
              else: :lists.partition(&(&1 == :atom), domains)

          descr = map_update_box(bdd, dnf, optional_keys, box_domains, operation, atom_keys)

          descr =
            if widen_domains == [],
              do: descr,
              else: opt_union(descr, map_update_widen(dnf, widen_domains, operation))

          {descr, false}

        update_domains? ->
          {map_update_widen(dnf, :lists.usort(domains), operation), true}

        true ->
          {none(), true}
      end

    {value, bdds, errors, found?} =
      {value, if(descr == @none, do: [], else: [descr.map]), errors, found?}
      |> map_update_named_keys(dnf, required_keys, operation, true, static?, return_type?, true)
      |> map_update_named_keys(
        dnf,
        optional_keys,
        operation,
        false,
        static?,
        return_type?,
        build_optional?
      )

    # The updated maps are accumulated in a list as their pairwise union is faster
    case map_union_all(bdds) do
      :bdd_bot -> {value, none(), errors, found?}
      bdd -> {value, %{map: bdd}, errors, found?}
    end
  end

  # For each possible key, starting from the original map:
  # 1. Rebuild the maps with the new field, if build? is true.
  # 2. Accumulate the old values and handle missing-key errors.
  #
  # Forced updates put the key in every map, so their old values are only
  # computed when the return type is required.
  defp map_update_named_keys(
         acc,
         dnf,
         keys,
         operation,
         required_key?,
         static?,
         return_type?,
         build?
       ) do
    force? = elem(operation, 1) == :force
    old_value? = return_type? or not force?

    :lists.foldl(
      fn key, {acc_value, acc_bdds, acc_errors, acc_found?} ->
        {bdds, old_field} = map_update_named_key(dnf, key, operation, build?, old_value?)
        acc_bdds = bdds ++ acc_bdds

        case old_field do
          nil ->
            {acc_value, acc_bdds, acc_errors, true}

          {value, optional?} ->
            if not force? and empty?(value) do
              acc_errors = if required_key?, do: [{:badkey, key} | acc_errors], else: acc_errors
              {acc_value, acc_bdds, acc_errors, acc_found?}
            else
              acc_value = opt_union(value, acc_value)
              missing? = not force? and static? and optional?

              if required_key? and missing? do
                {acc_value, acc_bdds, [{:badkey, key} | acc_errors], acc_found?}
              else
                {acc_value, acc_bdds, acc_errors, acc_found? or not missing?}
              end
            end
        end
      end,
      acc,
      keys
    )
  end

  # Returns the updated maps for a key and its old field, if requested.
  defp map_update_named_key(dnf, key, _operation, false, old_value?) do
    {[], if(old_value?, do: map_dnf_fetch_static(dnf, key))}
  end

  # Forced constants replace the field regardless of its old value,
  # so we remove the key from every map and put it back.
  defp map_update_named_key(dnf, key, {{:constant, {type, optional?}}, :force}, true, old_value?) do
    bdds =
      case map_dnf_pop_key(dnf, key) do
        :bdd_bot -> []
        bdd -> [map_put_key_bdd(bdd, key, type, optional?, false)]
      end

    {bdds, if(old_value?, do: map_dnf_fetch_static(dnf, key))}
  end

  # Otherwise, we split the maps into the old field and the rest, remove the
  # negations, and apply the callback if any. Pairs often share the same new
  # field, so we union their rests before putting the key only once.
  defp map_update_named_key(dnf, key, operation, true, _old_value?) do
    {pairs, old_field} =
      case dnf do
        # Optimization: for one open map with no exclusions, read the field and rest directly
        [{:open, fields, []}] ->
          {field, rest} = map_pop_key_bdd(:open, fields, key)
          {map_update_prepare_pairs([], field, rest, operation), field}

        _ ->
          {pairs, old_field} =
            :lists.foldl(
              fn {tag, fields, negs}, {pairs, acc} ->
                case map_split_key_line(tag, fields, negs, key, acc) do
                  :empty ->
                    {pairs, acc}

                  {acc, field, rest, negatives} ->
                    new_pairs = map_update_prepare_pairs(negatives, field, rest, operation)
                    {:lists.reverse(new_pairs, pairs), acc}
                end
              end,
              {[], {none(), false}},
              dnf
            )

          {:lists.reverse(pairs), old_field}
      end

    pairs = map_update_maybe_apply_callback(pairs, operation)

    # Group the rests by their new field, in reverse order
    groups =
      :lists.foldl(
        fn {field, rest}, groups ->
          case groups do
            %{^field => rests} -> %{groups | field => [rest | rests]}
            %{} -> Map.put(groups, field, [rest])
          end
        end,
        %{},
        pairs
      )

    bdds =
      :lists.map(
        fn {{new_type, new_optional?}, rests} ->
          map_put_key_bdd(map_union_all(rests), key, new_type, new_optional?, false)
        end,
        :maps.to_list(groups)
      )

    {bdds, old_field}
  end

  # Each pair links a key's field {value_type, optional?} to the rest of its map.
  # Constant updates return pairs with the NEW field already attached.
  # Callbacks return OLD fields; map_update_maybe_apply_callback applies the callback later.
  defp map_update_prepare_pairs(negative, field, rest, {{:constant, new}, mode}) do
    case mode do
      :force ->
        # Update both present and absent keys.
        map_update_project_pair(negative, field, rest, new)

      :reject ->
        # Only maps where the key is present can produce a result.
        map_update_project_pair(negative, field, rest, new, false)

      :keep ->
        # Update present keys; keep maps with an absent key unchanged.
        map_update_project_pair(negative, field, rest, new, true)
    end
  end

  defp map_update_prepare_pairs(negative, field, rest, {{:callback, _fun}, _mode}) do
    map_remove_negative(negative, field, rest)
  end

  # Find which remaining maps survive the exclusions, then put the new field.
  defp map_update_project_pair(negative, field, rest, new) do
    cond do
      field_empty?(field) or field_empty?(new) ->
        []

      map_pair_projection_keeps_full_snd?(negative, field) ->
        # Some old value, or absence, avoids all exclusions; every map in rest survives.
        [{new, rest}]

      true ->
        :lists.map(fn {_old, rest} -> {new, rest} end, map_remove_negative(negative, field, rest))
    end
  end

  # Update present keys, preserving absent keys only when keep_absent? is true.
  defp map_update_project_pair(negative, field, rest, new, keep_absent?) do
    {old_type, optional?} = field
    old_type = if field_empty?(new), do: none(), else: old_type
    optional? = keep_absent? and optional?

    # Emit each shortcut's result and remove that case from further processing.
    {old_type, pairs} =
      if not empty?(old_type) and
           map_pair_projection_keeps_full_snd?(negative, {old_type, false}) do
        {none(), [{new, rest}]}
      else
        {old_type, []}
      end

    {optional?, pairs} =
      if optional? and map_pair_projection_keeps_full_snd?(negative, {none(), true}) do
        {false, [{{none(), true}, rest} | pairs]}
      else
        {optional?, pairs}
      end

    # Eliminate negatives once for the cases neither shortcut handled.
    field = {old_type, optional?}

    if field_empty?(field) do
      pairs
    else
      :lists.foldl(
        fn {{old_type, optional?}, rest}, acc ->
          acc = if empty?(old_type), do: acc, else: [{new, rest} | acc]
          if optional?, do: [{{none(), true}, rest} | acc], else: acc
        end,
        pairs,
        map_remove_negative(negative, field, rest)
      )
    end
  end

  # Constant updates already attached the new fields in map_update_prepare_pairs
  defp map_update_maybe_apply_callback(pairs, {{:constant, _new}, _mode}), do: pairs

  defp map_update_maybe_apply_callback(pairs, {{:callback, fun}, mode}) do
    # Apply the callback to each pair separately. Many pairs share the same
    # old field, so we cache the callback results by field.
    {pairs, _cache} =
      :lists.foldl(
        fn {field, rest}, {pairs, cache} ->
          {new, cache} =
            case cache do
              %{^field => new} ->
                {new, cache}

              %{} ->
                new = map_update_apply_callback(field, fun, mode)
                {new, Map.put(cache, field, new)}
            end

          if field_empty?(new), do: {pairs, cache}, else: {[{new, rest} | pairs], cache}
        end,
        {[], %{}},
        pairs
      )

    :lists.reverse(pairs)
  end

  # Computes the new field from the old one, when there are no negatives.
  # Constants are callbacks that ignore the old value.
  defp map_update_field(old_field, {{:constant, new}, mode}),
    do: map_update_apply_callback(old_field, fn _, _ -> new end, mode)

  defp map_update_field(old_field, {{:callback, fun}, mode}),
    do: map_update_apply_callback(old_field, fun, mode)

  defp map_update_apply_callback({old_type, optional?}, fun, mode) do
    present = if empty?(old_type), do: {none(), false}, else: fun.(old_type, false)

    absent =
      case {optional?, mode} do
        {true, :force} -> fun.(none(), true)
        {true, :keep} -> {none(), true}
        _ -> {none(), false}
      end

    field_opt_union(present, absent, %{})
  end

  # Directly inserts a key of a given type into every positive and negative map.
  #
  # The open map without fields is the same as :bdd_top, so BDD operations may
  # omit it. Therefore paths without a positive map, such as
  # `map() and not %{a: integer()}`, end in an implicit open map, which must
  # also receive the key. `positive?` tracks if the current path has a positive
  # map and must be false on the initial call.
  #
  # Storing the key changes the literals and therefore their leaf keys, which
  # may break the BDD order. We rebuild each node as is if its literal still
  # comes before the literals of its branches, otherwise we compute it as
  # (lit and c) or u or (d and not lit) using BDD operations, which keep the
  # order. In practice, the remaining maps are often a single literal, so
  # few nodes are visited.
  defp map_put_key_bdd(:bdd_bot, _key, _value, _optional?, _positive?), do: :bdd_bot
  defp map_put_key_bdd(:bdd_top, _key, _value, _optional?, true), do: :bdd_top

  defp map_put_key_bdd(:bdd_top, key, value, optional?, false),
    do: map_put_key_leaf(@map_top, key, value, optional?)

  defp map_put_key_bdd(bdd_leaf(_, _) = leaf, key, value, optional?, _positive?),
    do: map_put_key_leaf(leaf, key, value, optional?)

  defp map_put_key_bdd({_, lit, c, u, d}, key, value, optional?, positive?) do
    lit = map_put_key_leaf(lit, key, value, optional?)
    c = map_put_key_bdd(c, key, value, optional?, true)
    u = map_put_key_bdd(u, key, value, optional?, positive?)
    d = map_put_key_bdd(d, key, value, optional?, positive?)

    if map_put_key_before?(lit, c) and map_put_key_before?(lit, u) and
         map_put_key_before?(lit, d) do
      bdd_node_new(lit, c, u, d)
    else
      bdd_intersection(lit, c)
      |> bdd_union(u)
      |> bdd_union(bdd_difference(d, lit))
    end
  end

  defp map_put_key_leaf(bdd_leaf(:closed, _) = leaf, _key, value, true) when value == @none,
    do: leaf

  defp map_put_key_leaf(bdd_leaf(tag, fields), key, value, optional?),
    do: bdd_leaf_new(tag, fields_store(key, {value, optional?}, fields))

  defp map_put_key_before?(_lit, bdd) when bdd in [:bdd_top, :bdd_bot], do: true
  defp map_put_key_before?(lit, bdd), do: lit < bdd_head(bdd)

  # Removes a key from all lines in a map DNF, returning the remaining maps.
  #
  # Lines without negatives directly remove the key. Otherwise, the negatives
  # are split into {field, rest_of_map} pairs and removed from the line, unless
  # some field avoids all negatives, in which case the full rest survives.
  defp map_dnf_pop_key(dnf, key) do
    :lists.flatmap(
      fn
        {tag, fields, []} ->
          {_field, rest} = map_pop_key_bdd(tag, fields, key)
          [rest]

        {tag, fields, negs} ->
          {field, rest} = map_pop_key_bdd(tag, fields, key)

          case map_split_negative_pairs_key(negs, key) do
            :empty ->
              []

            negative ->
              if map_pair_projection_keeps_full_snd?(negative, field),
                do: [rest],
                else: :lists.map(&elem(&1, 1), map_remove_negative(negative, field, rest))
          end
      end,
      dnf
    )
    |> map_union_all()
  end

  defp map_update_any_named_key?(dnf, keys) do
    :lists.any(
      fn key ->
        {value, _optional?} = map_dnf_fetch_static(dnf, key)
        not empty?(value)
      end,
      keys
    )
  end

  # For each domain key, check if it exists in the map DNF and classify it
  # as valid (matched) or invalid (missing). Accumulates the value type if require_type? is set.
  # Returns {found?, valid_domains, invalid_domains, accumulated_value_type},
  # where found? tracks whether at least one domain key was matched in the map.
  defp map_update_get_domains(dnf, domain_keys, acc, require_type?, any_atom_key) do
    :lists.foldl(
      fn domain_key, {found?, valid, invalid, acc} ->
        value = map_get_domain(dnf, domain_key, none())

        cond do
          # Atom domains are special: we also check for individually named atom keys
          domain_key == :atom ->
            cond do
              # Domain has a direct match: valid, union the domain value
              not empty?(value) ->
                acc = if require_type?, do: opt_union(acc, value), else: acc
                {true, [:atom | valid], invalid, acc}

              # No direct match, but individual atom keys exist: found but domain is invalid
              any_atom_key.() ->
                {true, valid, [:atom | invalid], acc}

              # No match at all
              true ->
                {found?, valid, [:atom | invalid], acc}
            end

          # Non-atom domain key has a match: mark as valid
          not empty?(value) ->
            acc = if require_type?, do: opt_union(acc, value), else: acc
            {true, [domain_key | valid], invalid, acc}

          # Non-atom domain key not found: mark as invalid
          true ->
            {found?, valid, [domain_key | invalid], acc}
        end
      end,
      {false, [], [], acc},
      domain_keys
    )
  end

  # Domain updates accumulate the updated maps separately from the unchanged
  # ones, so the empty map is excluded from the updated ones only once at the end.
  # Updated maps with a required key are never empty, so they are accumulated
  # with the unchanged ones. Maps are accumulated in lists, as their pairwise
  # union is faster than adding each map to an ever-growing union.
  defp map_update_domains_add(output, fields, {updated, unchanged}) do
    if :lists.any(fn {_key, {_type, optional?}} -> not optional? end, fields),
      do: {updated, [output | unchanged]},
      else: {[output | updated], unchanged}
  end

  defp map_update_domains_result({updated, unchanged}) do
    updated =
      case map_union_all(updated) do
        :bdd_bot -> none()
        bdd -> opt_difference(%{map: bdd}, empty_map())
      end

    case map_union_all(unchanged) do
      :bdd_bot -> updated
      bdd -> opt_union(%{map: bdd}, updated)
    end
  end

  defp map_union_all([]), do: :bdd_bot
  defp map_union_all([bdd]), do: bdd
  defp map_union_all(bdds), do: map_union_all(map_union_pairs(bdds))

  defp map_union_pairs([bdd1, bdd2 | bdds]),
    do: [opt_map_union(bdd1, bdd2, %{}) | map_union_pairs(bdds)]

  defp map_union_pairs(bdds), do: bdds

  # When the key may be any atom outside of a finite set, it may hit any named
  # key and the atom domain, and computing one alternative per key makes the
  # number of lines grow exponentially on chained updates. Instead of updating
  # each line, we build a single map from the values of each key and domain over
  # the whole type, where each updated key and domain may keep its old value or
  # have the new one. Since every field is computed from the whole type, equal
  # types give equal results, regardless of how they are written, and the result
  # never grows on chained updates. This loses the correlation between keys,
  # which is weak anyway, as any of them may have been updated.
  #
  # Widening each line instead, as done for other domains in map_update_widen/3,
  # is not enough for atoms: a line's negatives may relate the values of different
  # named keys, which cannot be kept when the keys are updated independently.
  #
  # The named keys include the ones mentioned only by negatives, as their
  # values may be narrower than the domains, and the atom keys outside of
  # the key type, so their values are kept when the atom domain is updated.
  defp map_update_box(bdd, dnf, keys, domains, operation, atom_keys) do
    named_keys =
      :lists.foldl(
        fn {_tag, fields, negs}, acc ->
          acc = fields_fold(fields, acc, fn key, _field, acc -> [key | acc] end)

          :lists.foldl(
            fn bdd_leaf(_, neg_fields), acc ->
              fields_fold(neg_fields, acc, fn key, _field, acc -> [key | acc] end)
            end,
            acc,
            negs
          )
        end,
        atom_keys,
        dnf
      )
      |> :lists.usort()

    {fields, key_updates} =
      :lists.foldr(
        fn key, {fields, key_updates} ->
          old_field = map_dnf_fetch_static(dnf, key)

          case :lists.member(key, keys) and map_update_field(old_field, operation) do
            false ->
              {[{key, old_field} | fields], key_updates}

            new_field ->
              {[{key, old_field} | fields], [{key, old_field, new_field} | key_updates]}
          end
        end,
        {[], []},
        named_keys
      )

    key_updates =
      :lists.filter(fn {_, _, new_field} -> not field_empty?(new_field) end, key_updates)

    {tag, domain_updates} =
      :lists.foldl(
        fn domain, {tag, domain_updates} ->
          old_type = map_get_domain(dnf, domain, none())

          {type, domain_updates} =
            with true <- :lists.member(domain, domains),
                 {new_type, _} = field = map_update_field({old_type, true}, operation),
                 false <- field_empty?(field) do
              {opt_union(old_type, new_type), [{domain, old_type, new_type} | domain_updates]}
            else
              _ -> {old_type, domain_updates}
            end

          {map_replace_domain(tag, domain, type), domain_updates}
        end,
        {:closed, []},
        @domain_key_types
      )

    updates =
      :lists.map(fn {_, {old, _}, {new, _}} -> {old, new} end, key_updates) ++
        :lists.map(fn {_, old, new} -> {old, new} end, domain_updates)

    cond do
      updates == [] ->
        none()

      # Absent keys are kept and no key or domain is present, so the maps are unchanged
      elem(operation, 1) == :keep and
          :lists.all(fn {old, new} -> empty?(old) and empty?(new) end, updates) ->
        %{map: bdd}

      true ->
        # If the key must exist and there is a single candidate, it is the one updated
        replace? = match?({[_], [], :reject}, {key_updates, domain_updates, elem(operation, 1)})

        fields =
          :lists.foldl(
            fn {key, old_field, new_field}, fields ->
              field = if replace?, do: new_field, else: field_opt_union(old_field, new_field, %{})
              fields_store(key, field, fields)
            end,
            fields,
            key_updates
          )

        tag = if tag == fields_from_keys(@domain_key_types, term()), do: :open, else: tag
        output = map_new(tag, fields)

        # The box contains the original maps, see map_update_present?/3
        present? = map_update_present?(operation, dnf, updates)

        case operation do
          _ when not present? ->
            %{map: output}

          # A value is put in one of the keys or domains, so we remove the maps without it.
          # When all domains are updated, we do not, as smaller keys are widened in their
          # non-atom domains, which does not remove them, and their results must be smaller.
          {{:constant, {type, false}}, mode}
          when mode != :keep and length(domains) != length(@domain_key_types) ->
            unset = map_update_box_unset(keys, domains, atom_keys, type)
            opt_difference(%{map: output}, %{map: unset})

          _ ->
            map_update_domains_add(output, fields, {[], []}) |> map_update_domains_result()
        end
    end
  end

  # Maps where all keys and domains of the key type are unset or hold
  # a value outside of type. The atom keys outside of the key type are
  # unconstrained.
  defp map_update_box_unset(keys, domains, atom_keys, type) do
    not_type = opt_negation(type)
    tag = :lists.foldl(&map_replace_domain(&2, &1, not_type), :open, domains)

    fields =
      :lists.foldl(
        fn key, fields ->
          field = if :lists.member(key, keys), do: {not_type, true}, else: {term(), true}
          fields_store(key, field, fields)
        end,
        @fields_new,
        :lists.usort(keys ++ atom_keys)
      )

    map_new(tag, fields)
  end

  # Updates the given domains at once in each line, where each domain may keep
  # its old value or have the new one. When the key may hit several domains,
  # this is a supertype of the union of the per-domain updates, which would
  # make the number of lines grow exponentially on chained updates.
  #
  # A negative is kept only if, for every updated domain, it already contains
  # the old values of the line. In this case, a map excluded by the negative is
  # excluded because of a key we do not update, so it remains excluded. Other
  # negatives are discarded, as done by the projection shortcut in
  # map_update_project_pair/4, which is sound. Since domain keys are never
  # required, the discarded negatives only lose facts about some key existing
  # in the updated domains, such as two negatives implying there are at least
  # two keys in them.
  defp map_update_widen(dnf, domains, operation) do
    :lists.foldl(
      fn {tag, fields, negs}, acc ->
        domain_updates =
          :lists.flatmap(
            fn domain ->
              old_type = map_domain_tag_to_type(tag, domain)
              {new_type, _} = field = map_update_field({old_type, true}, operation)
              if field_empty?(field), do: [], else: [{domain, old_type, new_type}]
            end,
            domains
          )

        if domain_updates == [] do
          acc
        else
          output = map_new(map_widen_domains(tag, domain_updates, false), fields)

          output =
            :lists.foldl(
              fn bdd_leaf(neg_tag, neg_fields), output ->
                case map_widen_domains(neg_tag, domain_updates, true) do
                  :discard -> output
                  neg_tag -> map_difference(output, map_new(neg_tag, neg_fields))
                end
              end,
              output,
              negs
            )

          # The widened line contains the original line, see map_update_present?/3
          updates = :lists.map(fn {_, old, new} -> {old, new} end, domain_updates)
          present? = map_update_present?(operation, [{tag, fields, negs}], updates)

          if present? do
            map_update_domains_add(output, fields, acc)
          else
            {updated, unchanged} = acc
            {updated, [output | unchanged]}
          end
        end
      end,
      {[], []},
      dnf
    )
    |> map_update_domains_result()
  end

  # Returns true if the updated maps are not empty, given the old and new types
  # of the updated keys and domains. When a key is set, the updated maps are not
  # empty. Unless absent keys are kept: then the keys of the original maps are
  # kept, unless a value is removed, so an update that contains the original maps
  # is only empty if one of the original lines may be empty. A line may be empty
  # if all of its fields are optional and each negative has a required field.
  defp map_update_present?({_, :keep}, dnf, updates) do
    not :lists.any(fn {old, new} -> empty?(new) and not empty?(old) end, updates) and
      :lists.all(
        fn {_tag, fields, negs} ->
          :lists.any(fn {_key, {_type, optional?}} -> not optional? end, fields) or
            :lists.any(
              fn bdd_leaf(_tag, neg_fields) ->
                :lists.all(fn {_key, {_type, optional?}} -> optional? end, neg_fields)
              end,
              negs
            )
        end,
        dnf
      )
  end

  defp map_update_present?(_operation, _dnf, updates),
    do: :lists.any(fn {_old, new} -> not empty?(new) end, updates)

  defp map_fetch_field(tag, fields, key) do
    case fields_find(key, fields) do
      {:ok, field} -> field
      :error -> map_key_tag_to_field(tag)
    end
  end

  # Widens the domains of a literal. Negatives are discarded, returning
  # :discard, unless they contain the old values of the line for every
  # updated domain (see map_update_widen/3).
  defp map_widen_domains(tag, domain_updates, negative?) do
    :lists.foldl(
      fn {domain, old_type, new_type}, acc_tag ->
        type = map_domain_tag_to_type(tag, domain)
        if negative? and not subtype?(old_type, type), do: throw(:discard)
        map_replace_domain(acc_tag, domain, opt_union(type, new_type))
      end,
      tag,
      domain_updates
    )
  catch
    :discard -> :discard
  end

  # Stores the given atom keys explicitly, so they are not affected by atom domain updates
  defp map_replace_domain(:open, _domain_key, :term), do: :open

  defp map_replace_domain(:open, domain_key, type) do
    fields_store(domain_key, type, fields_from_keys(@domain_key_types, term()))
  end

  defp map_replace_domain(:closed, domain_key, type) do
    if type == @none, do: :closed, else: fields_from_keys([domain_key], type)
  end

  defp map_replace_domain(domains, domain_key, type) when is_list(domains) do
    if type == @none,
      do: :orddict.erase(domain_key, domains),
      else: fields_store(domain_key, type, domains)
  end

  @doc """
  Puts a static key into `descr`.

  Shortcut around `map_put/3`.
  """
  def map_put_key(:term, key, _) when is_atom(key),
    do: :badmap

  def map_put_key({_, _, _} = node, key, type) when is_atom(key),
    do: map_put_key(unfold(node), key, type)

  def map_put_key(descr, key, type) when is_atom(key) and is_polymorphic(descr),
    do: map_put_key(monomorphic_descr(descr), key, type)

  def map_put_key(descr, key, type) when is_atom(key),
    do: map_put_shared(descr, {[key], [], nil, [], []}, type)

  @doc """
  Puts the `key_descr` with `type`.

  `key_descr` is split into optional and required keys and tracked accordingly.

  Returns `{:ok, descr}` or `:badmap`.
  """
  def map_put(:term, _, _), do: :badmap

  def map_put({_, _, _} = node, key_descr, type),
    do: map_put(unfold(node), key_descr, type)

  def map_put({:type_variables, _} = descr, key_descr, type),
    do: map_put(monomorphic_descr(descr), key_descr, type)

  def map_put(descr, key_descr, type) do
    map_put_shared(descr, map_split_keys_and_domains(key_descr), type)
  end

  # Putting is a forced update that does not compute the old values
  defp map_put_shared(descr, split_keys, type) do
    {descr, type} =
      case type do
        %{dynamic: dynamic} ->
          {map_gradual(descr), dynamic}

        {:type_variables, _} ->
          {descr, {type, false}} = map_gradual_value(descr, type)
          {descr, type}

        _ ->
          {descr, type}
      end

    case map_update_unchecked(descr, split_keys, {{:constant, {type, false}}, :force}, false) do
      {_type, descr, _errors} -> {:ok, descr}
      {:error, _errors} -> {:ok, none()}
      :badmap -> :badmap
    end
  end

  @doc """
  Computes the union of types for keys matching `key_type` within the `map_type`.

  Returns `{:ok, descr}`, `:error` (if no value across the whole domain is found),
  or `:badmap`.

  This is called `map_get/2` but it can be used to power `Map.fetch`, `Map.fetch!`,
  `Map.get`, etc. except `map.key`.
  """
  def map_get(:term, _key_descr), do: :badmap

  def map_get({_, _, _} = node, key_descr),
    do: map_get(unfold(node), key_descr)

  def map_get({:type_variables, _} = descr, key_descr),
    do: map_get(monomorphic_descr(descr), key_descr)

  def map_get(%{} = descr, key_descr) do
    split_keys = map_split_keys_and_domains(key_descr)

    case :maps.take(:dynamic, descr) do
      :error ->
        with true <- descr_key?(descr, :map) and map_only?(descr),
             {:ok, type_selected} <- map_get_static(descr, split_keys) do
          if empty?(type_selected),
            do: :error,
            else: {:ok, type_selected}
        else
          false -> :badmap
          :badmap -> :badmap
        end

      {dynamic, static} ->
        with true <- descr_key?(dynamic, :map) and map_only?(static),
             {:ok, dynamic_type} <- map_get_static(dynamic, split_keys) do
          static_type =
            case map_get_static(static, split_keys) do
              :badmap -> none()
              {:ok, type} -> type
            end

          if empty?(dynamic_type),
            do: :error,
            else: {:ok, opt_union(dynamic(dynamic_type), static_type)}
        else
          false -> :badmap
          :badmap -> :badmap
        end
    end
  end

  defp map_get_static(%{map: bdd_leaf(tag, fields) = leaf}, split_keys) do
    if map_leaf_empty?(leaf) do
      :badmap
    else
      {:ok, map_get_static_dnf(leaf, [{tag, fields, []}], split_keys)}
    end
  end

  defp map_get_static(%{map: bdd}, split_keys) do
    case map_bdd_to_dnf_remove_empty(bdd) do
      [] -> :badmap
      dnf -> {:ok, map_get_static_dnf(bdd, dnf, split_keys)}
    end
  end

  defp map_get_static(%{}, _split_keys), do: {:ok, none()}
  defp map_get_static(:term, split_keys), do: map_get_static(%{map: @map_top}, split_keys)

  defp map_get_static_dnf(bdd, dnf, split_keys) do
    {required_keys, optional_keys, maybe_negated_set, required_domains, optional_domains} =
      split_keys

    acc = none()
    acc = map_get_keys(dnf, required_keys, acc)
    acc = map_get_keys(dnf, optional_keys, acc)
    acc = map_get_keys(dnf, map_keys_from_negated_set(maybe_negated_set, bdd), acc)
    acc = :lists.foldl(&map_get_domain(dnf, &1, &2), acc, required_domains)
    acc = :lists.foldl(&map_get_domain(dnf, &1, &2), acc, optional_domains)
    acc
  end

  defp map_get_keys(dnf, keys, acc) do
    :lists.foldl(
      fn atom, acc ->
        {value, _optional?} = map_dnf_fetch_static(dnf, atom)
        opt_union(value, acc)
      end,
      acc,
      keys
    )
  end

  # The DNF lines are already nonempty, so every value allowed by their domain
  # can occur at a fresh key, even when the line has negatives.
  defp map_get_domain(dnf, domain_key, acc) when is_atom(domain_key) do
    :lists.foldl(
      fn {tag_or_domains, _fields, _negs}, acc ->
        map_domain_tag_to_type(tag_or_domains, domain_key) |> opt_union(acc)
      end,
      acc,
      dnf
    )
  end

  defp map_keys_from_negated_set(nil, _bdd), do: []

  defp map_keys_from_negated_set(set, bdd) do
    bdd
    |> bdd_reduce(%{}, fn bdd_leaf(_, fields), acc ->
      fields_fold(fields, acc, fn atom, {_type, _optional?}, acc ->
        if :sets.is_element(atom, set), do: acc, else: Map.put(acc, atom, true)
      end)
    end)
    |> Map.keys()
  end

  # Compute which keys are optional, which ones are required, as well as domain keys
  defp map_split_keys_and_domains(:term), do: map_split_keys_and_domains(unfolded_term())

  defp map_split_keys_and_domains({:type_variables, _} = key_descr),
    do: map_split_keys_and_domains(monomorphic_descr(key_descr))

  defp map_split_keys_and_domains({_, _, _} = node),
    do: map_split_keys_and_domains(unfold(node))

  defp map_split_keys_and_domains(%{dynamic: dynamic} = static) do
    {required_keys, optional_keys, maybe_negated_set} =
      case {static, unfold(dynamic)} do
        {%{atom: {:union, static_union}}, %{atom: {:union, dynamic_union}}} ->
          # The static union is required, extract them from optional
          {:sets.to_list(static_union),
           :sets.to_list(:sets.subtract(dynamic_union, static_union)), nil}

        {%{atom: {:union, static_union}}, %{atom: {:negation, dynamic_negation}}} ->
          # The static union will already be checked, merge them into the negation
          {:sets.to_list(static_union), [], :sets.union(dynamic_negation, static_union)}

        {%{atom: {:union, static_union}}, _} ->
          {:sets.to_list(static_union), [], nil}

        {%{atom: {:negation, static_negation}}, %{atom: {:union, dynamic_union}}} ->
          # The dynamic union will already be checked, merge them into the negation
          {[], :sets.to_list(dynamic_union), :sets.union(static_negation, dynamic_union)}

        {%{atom: {:negation, static_negation}}, %{atom: {:negation, dynamic_negation}}} ->
          # The key may be any atom outside of either negation
          {[], [], :sets.intersection(dynamic_negation, static_negation)}

        {%{}, %{atom: {:union, dynamic_union}}} ->
          {[], :sets.to_list(dynamic_union), nil}

        {%{}, %{atom: {:negation, dynamic_negation}}} ->
          {[], [], dynamic_negation}

        {%{}, %{}} ->
          {[], [], nil}
      end

    required_domains = to_domain_keys(Map.delete(static, :dynamic))
    optional_domains = to_domain_keys(dynamic) -- required_domains
    {required_keys, optional_keys, maybe_negated_set, required_domains, optional_domains}
  end

  defp map_split_keys_and_domains(%{atom: {:union, atoms}} = key_descr) do
    {:sets.to_list(atoms), [], nil, to_domain_keys(key_descr), []}
  end

  defp map_split_keys_and_domains(%{atom: {:negation, atoms}} = key_descr) do
    {[], [], atoms, to_domain_keys(key_descr), []}
  end

  defp map_split_keys_and_domains(key_descr) do
    {[], [], nil, to_domain_keys(key_descr), []}
  end

  # Short-circuits if it finds a non-empty map line in the union.
  defp map_empty?(bdd), do: memo_drop(map_empty?(bdd, @empty_memo))
  defp map_empty?(bdd, memo), do: bdd_empty?(:map, bdd, memo)

  defp map_line_empty?(tag, fields, negs),
    do: memo_drop(map_line_empty?(tag, fields, negs, @empty_memo))

  defp map_line_empty?(tag, fields, negs, memo) do
    memo_any(fields_to_list(fields), memo, fn {_key, {type, optional?}}, memo ->
      if optional?, do: {false, memo}, else: empty_seen?(type, memo)
    end)
    |> memo_or(fn memo ->
      if map_line_avoids_negs?(fields, negs),
        do: {false, memo},
        else: map_line_negs_empty?(tag, fields, negs, memo)
    end)
  end

  # If every negative requires a key that the positive may not have,
  # the positive without all of those keys is not in any negative,
  # so the line is not empty. This avoids splitting the line on each
  # negative, which is common when subtracting previous clauses.
  defp map_line_avoids_negs?(_fields, []), do: false

  defp map_line_avoids_negs?(fields, negs) do
    :lists.all(
      fn bdd_leaf(_neg_tag, neg_fields) -> map_line_avoids_neg?(fields, neg_fields) end,
      negs
    )
  end

  # Walks the sorted fields of the positive and of the negative at once,
  # looking for a key required by the negative which the positive may lack.
  defp map_line_avoids_neg?([{k1, _} | t1], [{k2, _} | _] = l2) when k1 < k2,
    do: map_line_avoids_neg?(t1, l2)

  defp map_line_avoids_neg?([{k, {_, optional?}} | t1], [{k, {_, neg_optional?}} | t2]),
    do: (optional? and not neg_optional?) or map_line_avoids_neg?(t1, t2)

  # The key is only in the negative, so the positive may lack it
  defp map_line_avoids_neg?(l1, [{_, {_, neg_optional?}} | t2]),
    do: not neg_optional? or map_line_avoids_neg?(l1, t2)

  defp map_line_avoids_neg?(_l1, []), do: false

  # These positives get checked once when calling map_line_empty?, and then every time
  # an intersection or difference is computed, its emptiness is checked again.
  # So they are all necessarily non-empty.
  defp map_line_negs_empty?(_, _pos, [], memo), do: {false, memo}

  defp map_line_negs_empty?(_, _, [bdd_leaf(:open, []) | _], memo), do: {true, memo}

  defp map_line_negs_empty?(:open, fs, [bdd_leaf(:closed, _) | negs], memo),
    do: map_line_negs_empty?(:open, fs, negs, memo)

  defp map_line_negs_empty?(tag, fields, [bdd_leaf(neg_tag, neg_fields) | negs], memo) do
    try do
      case map_check_domain_keys?(tag, neg_tag, memo) do
        {true, memo} ->
          if tag == :closed or neg_tag == :open do
            # This implements the same map line check as tuples
            case map_line_disjoint(fields, neg_fields, tag, neg_tag, [], memo) do
              {:disjoint, memo} -> map_line_negs_empty?(tag, fields, negs, memo)
              {entries, memo} -> map_line_meet_empty?(entries, tag, [], negs, memo)
            end
          else
            map_line_fields_empty?(fields, neg_fields, tag, neg_tag, fields, negs, memo)
          end

        {false, memo} ->
          map_line_negs_empty?(tag, fields, negs, memo)
      end
    catch
      # The memo goes back to the one of the try: forgetting the results
      # found since then is sound, see map_literal_intersection/6.
      :closed -> map_line_negs_empty?(tag, fields, negs, memo)
    end
  end

  # Aligns the fields of the positive and negative maps, checking upfront if
  # any field is disjoint. If so, the negative map is disjoint from the line,
  # so we skip it before splitting the line on earlier fields. Meets are only
  # computed later, on the fields we split.
  defp map_line_disjoint([{k1, f1} | t1], [{k2, _} | _] = l2, tag, neg_tag, acc, memo)
       when k1 < k2 do
    {_, optional1?} = f1

    cond do
      # The key is only in the positive map, which means the difference
      # with a negative open tag (all possible types) tag will surely be empty.
      neg_tag == :open ->
        map_line_disjoint(t1, l2, tag, neg_tag, [{k1, f1, :covered, t1} | acc], memo)

      # The key is required in the positive map but not in the closed negative map.
      neg_tag == :closed and not optional1? ->
        {:disjoint, memo}

      true ->
        f2 = map_key_tag_to_field(neg_tag)
        map_line_disjoint(k1, f1, f2, t1, l2, tag, neg_tag, acc, memo)
    end
  end

  defp map_line_disjoint([{k1, _} | _] = l1, [{k2, f2} | t2], tag, neg_tag, acc, memo)
       when k1 > k2 do
    # The keys is only in the negative map and the positive map is closed,
    # in that case, this field is not_set(), and it is disjoint from the
    # negative map type if the negative type is required.
    {_, optional2?} = f2

    if tag == :closed and not optional2? do
      {:disjoint, memo}
    else
      f1 = map_key_tag_to_field(tag)
      map_line_disjoint(k2, f1, f2, l1, t2, tag, neg_tag, acc, memo)
    end
  end

  defp map_line_disjoint([{k, f1} | t1], [{_, f2} | t2], tag, neg_tag, acc, memo) do
    map_line_disjoint(k, f1, f2, t1, t2, tag, neg_tag, acc, memo)
  end

  defp map_line_disjoint([{k1, f1} | t1], [], tag, neg_tag, acc, memo) do
    f2 = map_key_tag_to_field(neg_tag)
    map_line_disjoint(k1, f1, f2, t1, [], tag, neg_tag, acc, memo)
  end

  defp map_line_disjoint([], [{k2, f2} | t2], tag, neg_tag, acc, memo) do
    f1 = map_key_tag_to_field(tag)
    map_line_disjoint(k2, f1, f2, [], t2, tag, neg_tag, acc, memo)
  end

  defp map_line_disjoint([], [], _tag, _neg_tag, acc, memo) do
    {:lists.reverse(acc), memo}
  end

  defp map_line_disjoint(
         key,
         {type, optional?} = f1,
         {neg_type, neg_optional?} = f2,
         t1,
         t2,
         tag,
         neg_tag,
         acc,
         memo
       ) do
    # Two fields are disjoint if their types are disjoint and not both optional
    disjoint =
      if optional? and neg_optional?,
        do: {false, memo},
        else: disjoint_seen?(type, neg_type, memo)

    case disjoint do
      {true, memo} ->
        {:disjoint, memo}

      {false, memo} ->
        map_line_disjoint(t1, t2, tag, neg_tag, [{key, f1, f2, t1} | acc], memo)
    end
  end

  # Walks the aligned fields, where t1 are the positive fields after each key.
  defp map_line_meet_empty?([{key, f1, :covered, _t1} | entries], tag, acc_meet, negs, memo) do
    map_line_meet_empty?(entries, tag, [{key, f1} | acc_meet], negs, memo)
  end

  defp map_line_meet_empty?(
         [{key, {type, optional?} = f1, {neg_type, neg_optional?}, t1} | entries],
         tag,
         acc_meet,
         negs,
         memo
       ) do
    diff = bare_difference(type, neg_type)
    diff_optional? = optional? and not neg_optional?

    case field_empty_seen?(diff, diff_optional?, memo) do
      {true, memo} ->
        # The field is a subtype of the negative field, so their intersection is the field.
        map_line_meet_empty?(entries, tag, [{key, f1} | acc_meet], negs, memo)

      {false, memo} ->
        reverse_meet = :lists.reverse(acc_meet, [{key, {diff, diff_optional?}} | t1])

        # The meet is only computed if the difference is empty
        case map_line_negs_empty?(tag, reverse_meet, negs, memo) do
          {true, memo} ->
            meet = {bare_intersection(type, neg_type), optional? and neg_optional?}
            map_line_meet_empty?(entries, tag, [{key, meet} | acc_meet], negs, memo)

          {false, _memo} = result ->
            result
        end
    end
  end

  defp map_line_meet_empty?([], _tag, _acc_meet, _negs, memo), do: {true, memo}

  defp map_line_fields_empty?(
         [{k1, f1} | t1],
         [{k2, _} | _] = l2,
         tag,
         neg_tag,
         fields,
         negs,
         memo
       )
       when k1 < k2 do
    {_, optional1?} = f1

    cond do
      # The key is only in the positive map, which means the difference
      # with a negative open tag (all possible types) tag will surely be empty.
      neg_tag == :open ->
        map_line_fields_empty?(t1, l2, tag, neg_tag, fields, negs, memo)

      # In this case the difference will never be empty, so we can skip ahead.
      neg_tag == :closed and not optional1? ->
        throw(:closed)

      true ->
        f2 = map_key_tag_to_field(neg_tag)

        map_line_fields_empty_recur?(k1, f1, f2, tag, fields, negs, memo)
        |> memo_and(&map_line_fields_empty?(t1, l2, tag, neg_tag, fields, negs, &1))
    end
  end

  defp map_line_fields_empty?(
         [{k1, _} | _] = l1,
         [{k2, f2} | t2],
         tag,
         neg_tag,
         fields,
         negs,
         memo
       )
       when k1 > k2 do
    # The keys is only in the negative map and the positive map is closed,
    # in that case, this field is not_set(), and its difference with the
    # negative map type is empty iff the negative type is optional.
    {_, optional2?} = f2

    if tag == :closed do
      if optional2? do
        map_line_fields_empty?(l1, t2, tag, neg_tag, fields, negs, memo)
      else
        throw(:closed)
      end
    else
      f1 = map_key_tag_to_field(tag)

      map_line_fields_empty_recur?(k2, f1, f2, tag, fields, negs, memo)
      |> memo_and(&map_line_fields_empty?(l1, t2, tag, neg_tag, fields, negs, &1))
    end
  end

  defp map_line_fields_empty?([{key, f1} | t1], [{_, f2} | t2], tag, neg_tag, fields, negs, memo) do
    map_line_fields_empty_recur?(key, f1, f2, tag, fields, negs, memo)
    |> memo_and(&map_line_fields_empty?(t1, t2, tag, neg_tag, fields, negs, &1))
  end

  defp map_line_fields_empty?(t1, t2, tag, neg_tag, fields, negs, memo) do
    map_line_fields_pos_empty?(t1, map_key_tag_to_field(neg_tag), tag, fields, negs, memo)
    |> memo_and(&map_line_fields_neg_empty?(t2, map_key_tag_to_field(tag), tag, fields, negs, &1))
  end

  # The remaining positive fields against the default field of the negative map.
  defp map_line_fields_pos_empty?([{key, f1} | t1], f2, tag, fields, negs, memo) do
    map_line_fields_empty_recur?(key, f1, f2, tag, fields, negs, memo)
    |> memo_and(&map_line_fields_pos_empty?(t1, f2, tag, fields, negs, &1))
  end

  defp map_line_fields_pos_empty?([], _f2, _tag, _fields, _negs, memo), do: {true, memo}

  # The remaining negative fields against the default field of the positive map.
  defp map_line_fields_neg_empty?([{key, f2} | t2], f1, tag, fields, negs, memo) do
    map_line_fields_empty_recur?(key, f1, f2, tag, fields, negs, memo)
    |> memo_and(&map_line_fields_neg_empty?(t2, f1, tag, fields, negs, &1))
  end

  defp map_line_fields_neg_empty?([], _f1, _tag, _fields, _negs, memo), do: {true, memo}

  defp map_line_fields_empty_recur?(
         key,
         {v1, optional1?},
         {v2, optional2?},
         tag,
         fields,
         negs,
         memo
       ) do
    diff = bare_difference(v1, v2)
    optional? = optional1? and not optional2?

    field_empty_seen?(diff, optional?, memo)
    |> memo_or(&map_line_negs_empty?(tag, fields_store(key, {diff, optional?}, fields), negs, &1))
  end

  # Verify the domain condition from equation (22) in paper ICFP'23 https://www.irif.fr/~gc/papers/icfp23.pdf
  # which is that every domain key type in the positive map is a subtype
  # of the corresponding domain key type in the negative map.
  defp map_check_domain_keys?(:closed, _, memo), do: {true, memo}
  defp map_check_domain_keys?(_, :open, memo), do: {true, memo}

  # An open map is a subtype iff the negative domains all accept term().
  defp map_check_domain_keys?(:open, neg_domains, memo) do
    if fields_size(neg_domains) == length(@domain_key_types) do
      memo_all(fields_to_list(neg_domains), memo, fn {_domain_key, type}, memo ->
        subtype_static?(term(), type, memo)
      end)
    else
      {false, memo}
    end
  end

  # A positive domain is smaller than a closed map iff all its value types are empty.
  defp map_check_domain_keys?(pos_domains, :closed, memo) do
    memo_all(fields_to_list(pos_domains), memo, fn {_domain_key, type}, memo ->
      empty_seen?(type, memo)
    end)
  end

  # Component-wise comparison of domains
  defp map_check_domain_keys?(pos_domains, neg_domains, memo) do
    memo_all(fields_to_list(pos_domains), memo, fn {domain_key, type}, memo ->
      subtype_static?(type, fields_get(neg_domains, domain_key, none()), memo)
    end)
  end

  defp map_to_quoted(bdd, recur, opts) do
    bdd
    |> map_bdd_to_dnf_with_empty()
    |> Enum.flat_map(fn {tag, fields, negs} ->
      opt_map_eliminate_while_negs_decrease(tag, fields, negs)
    end)
    |> opt_map_fusion()
    |> Enum.map(&map_each_to_quoted(&1, recur, opts))
  end

  defp map_each_to_quoted({tag, positive_map, negative_maps}, recur, opts) do
    case negative_maps do
      [] ->
        map_literal_to_quoted({tag, positive_map}, recur, opts)

      _ ->
        negative_maps
        |> non_empty_map_or(&map_literal_to_quoted(&1, recur, opts))
        |> Kernel.then(
          &{:and, [], [map_literal_to_quoted({tag, positive_map}, recur, opts), {:not, [], [&1]}]}
        )
    end
  end

  defp map_literal_to_quoted({:closed, []}, _recur, _opts) do
    {:empty_map, [], []}
  end

  defp map_literal_to_quoted({:open, []}, _recur, _opts) do
    {:map, [], []}
  end

  defp map_literal_to_quoted({hash, tag, fields}, recur, opts) when is_integer(hash) do
    map_literal_to_quoted({tag, fields}, recur, opts)
  end

  defp map_literal_to_quoted({[], []}, _recur, _opts) do
    {:empty_map, [], []}
  end

  defp map_literal_to_quoted({:open, [{:__struct__, {@not_atom, true}}]}, _recur, _opts) do
    {:non_struct_map, [], []}
  end

  defp map_literal_to_quoted({domains, fields}, recur, opts) when is_list(domains) do
    domains = fields_to_list(domains)

    # When all domains are given, the ones with any value are written as ...
    {prefix, tag, domains} =
      with true <- length(domains) == length(@domain_key_types),
           [_ | _] = open <- :lists.filter(fn {_, type} -> term_type?(type) end, domains) do
        tag = if :lists.keymember(:atom, 1, open), do: :open, else: :closed
        {[{:..., [], nil}], tag, domains -- open}
      else
        _ -> {[], :closed, domains}
      end

    domain_fields = map_domain_fields_to_quoted(domains, recur, opts)
    regular_fields_quoted = map_fields_to_quoted(tag, fields, recur, opts)
    {:%{}, [], prefix ++ domain_fields ++ regular_fields_quoted}
  end

  defp map_literal_to_quoted({tag, fields}, recur, opts) do
    case tag do
      :closed ->
        with {:ok, {struct_descr, false}} <- fields_find(:__struct__, fields),
             {:finite, [struct]} <- atom_fetch(struct_descr),
             info when is_list(info) <- maybe_struct(struct),
             true <- fields_size(fields) == length(info) + 1,
             true <- Enum.all?(info, &fields_is_key(&1.field, fields)) do
          collapse? = Keyword.get(opts, :collapse_structs, true)

          fields =
            for %{field: field} <- info,
                {type, optional?} = fields_fetch!(field, fields),
                # TODO: This should consider the struct default type
                not collapse? or optional? or type != term(),
                do: {field, {type, optional?}}

          {:%, [],
           [
             literal_to_quoted(struct),
             {:%{}, [], map_fields_to_quoted(tag, fields, recur, opts)}
           ]}
        else
          _ ->
            {:%{}, [], map_fields_to_quoted(tag, fields, recur, opts)}
        end

      :open ->
        {:%{}, [], [{:..., [], nil} | map_fields_to_quoted(tag, fields, recur, opts)]}
    end
  end

  defp map_domain_fields_to_quoted(
         [{:binary, value_type}, {:bitstring_no_binary, value_type} | fields],
         recur,
         opts
       ) do
    [
      map_domain_field_to_quoted(:bitstring, value_type, recur, opts)
      | map_domain_fields_to_quoted(fields, recur, opts)
    ]
  end

  defp map_domain_fields_to_quoted([{domain_key, value_type} | fields], recur, opts) do
    [
      map_domain_field_to_quoted(domain_key, value_type, recur, opts)
      | map_domain_fields_to_quoted(fields, recur, opts)
    ]
  end

  defp map_domain_fields_to_quoted([], _recur, _opts) do
    []
  end

  defp map_domain_field_to_quoted(domain_key, value_type, recur, opts) do
    value_quoted =
      if empty?(value_type) do
        {:not_set, [], []}
      else
        recur.(value_type, opts)
      end

    {map_domain_key_to_quoted(domain_key), value_quoted}
  end

  defp map_domain_key_to_quoted(:bitstring_no_binary),
    do: {:and, [], [{:bitstring, [], []}, {:not, [], [{:binary, [], []}]}]}

  defp map_domain_key_to_quoted(domain_key), do: {domain_key, [], []}

  defp maybe_struct(struct) do
    try do
      struct.__info__(:struct)
    rescue
      _ -> nil
    end
  end

  defp map_fields_to_quoted(tag, sorted, recur, opts) do
    keyword? = Inspect.List.keyword?(sorted)

    for {key, {type, optional?}} <- sorted,
        not (tag == :open and optional? and term_type?(type)) do
      key =
        if keyword? do
          {:__block__, [format: :keyword], [key]}
        else
          literal_to_quoted(key)
        end

      {key, map_value_to_quoted(type, optional?, recur, opts)}
    end
  end

  defp map_value_to_quoted(type, optional?, recur, opts) do
    cond do
      not optional? -> recur.(type, opts)
      empty?(type) -> {:not_set, [], []}
      true -> {:if_set, [], [recur.(type, opts)]}
    end
  end

  ## Map fields helpers
  #
  # Map fields and domains are stored as orddicts (sorted key-value lists).
  # These helpers wrap :orddict operations so the representation
  # can be changed without modifying every call site.

  @compile {:inline,
            fields_from_reverse_list: 1,
            fields_from_keys: 2,
            fields_to_list: 1,
            fields_fold: 3,
            fields_keys: 1,
            fields_store: 3,
            fields_find: 2,
            fields_take: 2,
            fields_get: 3,
            fields_fetch!: 2,
            fields_is_key: 2,
            fields_merge: 3,
            fields_map: 2}

  defp fields_from_reverse_list(list), do: :lists.ukeysort(1, list)
  defp fields_from_keys(keys, value), do: :lists.map(&{&1, value}, :lists.usort(keys))
  defp fields_to_list(fields), do: fields
  defp fields_fold(fields, acc, fun), do: :orddict.fold(fun, acc, fields)
  defp fields_keys(fields), do: :orddict.fetch_keys(fields)
  defp fields_store(key, value, fields), do: :orddict.store(key, value, fields)
  defp fields_find(key, fields), do: :orddict.find(key, fields)
  defp fields_take(key, fields), do: :orddict.take(key, fields)
  defp fields_fetch!(key, fields), do: :orddict.fetch(key, fields)
  defp fields_is_key(key, fields), do: :orddict.is_key(key, fields)

  defp fields_merge(fun, fields1, fields2), do: :orddict.merge(fun, fields1, fields2)
  defp fields_map(fun, fields), do: :orddict.map(fun, fields)

  defp fields_get(fields, key, default) do
    case :orddict.find(key, fields) do
      {:ok, value} -> value
      :error -> default
    end
  end

  defp fields_put_all_new(fields, [], _value), do: fields
  defp fields_put_all_new([], keys, value), do: :lists.map(&{&1, value}, keys)

  defp fields_put_all_new([{k1, _} = h | t1], [k2 | _] = keys, value) when k1 < k2 do
    [h | fields_put_all_new(t1, keys, value)]
  end

  defp fields_put_all_new([{k1, _} | _] = fields, [k2 | keys], value) when k1 > k2 do
    [{k2, value} | fields_put_all_new(fields, keys, value)]
  end

  defp fields_put_all_new([h | t1], [_ | keys], value) do
    [h | fields_put_all_new(t1, keys, value)]
  end

  defp fields_merge_with_defaults([{k1, v1} | rest1] = f1, d1, [{k2, v2} | rest2] = f2, d2, fun) do
    cond do
      k1 < k2 ->
        [{k1, fun.(k1, v1, d2)} | fields_merge_with_defaults(rest1, d1, f2, d2, fun)]

      k1 > k2 ->
        [{k2, fun.(k2, d1, v2)} | fields_merge_with_defaults(f1, d1, rest2, d2, fun)]

      true ->
        [{k1, fun.(k1, v1, v2)} | fields_merge_with_defaults(rest1, d1, rest2, d2, fun)]
    end
  end

  defp fields_merge_with_defaults([], d1, [{k2, v2} | rest2], d2, fun),
    do: [{k2, fun.(k2, d1, v2)} | fields_merge_with_defaults([], d1, rest2, d2, fun)]

  defp fields_merge_with_defaults([{k1, v1} | rest1], d1, [], d2, fun),
    do: [{k1, fun.(k1, v1, d2)} | fields_merge_with_defaults(rest1, d1, [], d2, fun)]

  defp fields_merge_with_defaults([], _d1, [], _d2, _fun), do: []

  defp field_union({value1, optional1?}, {value2, optional2?}) do
    {bare_union(value1, value2), optional1? or optional2?}
  end

  defp field_intersection({value1, optional1?}, {value2, optional2?}) do
    {bare_intersection(value1, value2), optional1? and optional2?}
  end

  defp field_difference({value1, optional1?}, {value2, optional2?}) do
    {bare_difference(value1, value2), optional1? and not optional2?}
  end

  defp field_opt_union({value1, optional1?}, {value2, optional2?}, seen) do
    {opt_union(value1, value2, seen), optional1? or optional2?}
  end

  defp field_opt_intersection({value1, optional1?}, {value2, optional2?}, seen) do
    {opt_intersection(value1, value2, seen), optional1? and optional2?}
  end

  defp field_opt_difference({value1, optional1?}, {value2, optional2?}, seen) do
    {opt_difference(value1, value2, seen), optional1? and not optional2?}
  end

  defp field_subtype?({value1, optional1?}, {value2, optional2?}) do
    (not optional1? or optional2?) and subtype?(value1, value2)
  end

  # A cheaper version of field_subtype?/2 which only returns true when the
  # second field is term(). It is used when unioning a leaf into a union of
  # leaves (see opt_map_union_leaf/2), where the leaf is compared against
  # each of them and most comparisons fail, so computing actual subtyping
  # would be expensive.
  defp field_term_subtype?(_, {:term, true}), do: true
  defp field_term_subtype?({_, optional?}, {:term, false}), do: not optional?
  defp field_term_subtype?(_, _), do: false

  defp field_disjoint?({value1, optional1?}, {value2, optional2?}) do
    (not optional1? or not optional2?) and disjoint?(value1, value2)
  end

  defp field_empty?({_value, true}), do: false
  defp field_empty?({value, false}), do: empty?(value)

  defp field_empty_seen?(_value, true, memo), do: {false, memo}
  defp field_empty_seen?(value, false, memo), do: empty_seen?(value, memo)

  ## Tuple

  # Represents tuple types as a BDD with nodes of the following forms:
  # 1. Closed tuples: Fixed-length tuples with specific element types
  #    Example: {integer(), atom()}
  # 2. Open tuples: Variable-length tuples with a minimum set of element types
  #    Example: {atom(), boolean(), ...}
  #
  # Internal representation:
  # - Closed tuple: {:closed, [element_type, ...]}
  # - Open tuple:   {:open, [element_type, ...]}
  #
  # Examples:
  # - {integer(), atom()} is encoded as {:closed, [integer(), atom()]}
  # - {atom(), boolean(), ...} is encoded as {:open, [atom(), boolean()]}

  defp tuple_descr(tag, fields) do
    {static_fields, dynamic_fields, dynamic?, static_empty?} =
      tuple_descr_fields(fields, [], [], false, false)

    dynamic_descr = tuple_descr_static(tag, dynamic_fields)

    cond do
      not dynamic? -> dynamic_descr
      static_empty? -> %{dynamic: dynamic_descr}
      true -> Map.put(tuple_descr_static(tag, static_fields), :dynamic, dynamic_descr)
    end
  end

  defp tuple_descr_static(tag, fields), do: %{tuple: tuple_new(tag, :lists.reverse(fields))}

  defp tuple_descr_fields([value | rest], acc, dynamic_acc, dynamic?, static_empty?) do
    {dynamic_value, static_value, value_dynamic?} = split_dynamic(value)

    tuple_descr_fields(
      rest,
      [static_value | acc],
      [dynamic_value | dynamic_acc],
      dynamic? or value_dynamic?,
      static_empty? or static_value == @none
    )
  end

  defp tuple_descr_fields([], acc, dynamic_acc, dynamic?, static_empty?) do
    {acc, dynamic_acc, dynamic?, static_empty?}
  end

  defp tuple_new(tag, elements), do: bdd_leaf_new(tag, elements)

  defp tuple_intersection(bdd_leaf(:open, []), bdd), do: bdd
  defp tuple_intersection(bdd, bdd_leaf(:open, [])), do: bdd
  defp tuple_intersection(bdd1, bdd2), do: bdd_intersection(bdd1, bdd2)

  defp tuple_literal_intersection(
         tag1,
         elements1,
         tag2,
         elements2,
         intersection_fun
       ) do
    case tuple_sizes_strategy(tag1, length(elements1), tag2, length(elements2)) do
      :disjoint ->
        :empty

      _ ->
        try do
          zip_non_empty_intersection!(elements1, elements2, [], intersection_fun)
        catch
          :empty -> :empty
        else
          elements when tag1 == :open and tag2 == :open -> {:open, elements}
          elements -> {:closed, elements}
        end
    end
  end

  # Intersects two lists of types, and _appends_ the extra elements to the result.
  defp zip_non_empty_intersection!([], types2, acc, _intersection_fun),
    do: :lists.reverse(acc, types2)

  defp zip_non_empty_intersection!(types1, [], acc, _intersection_fun),
    do: :lists.reverse(acc, types1)

  defp zip_non_empty_intersection!([type1 | rest1], [type2 | rest2], acc, intersection_fun) do
    zip_non_empty_intersection!(
      rest1,
      rest2,
      [non_empty_intersection!(type1, type2, intersection_fun) | acc],
      intersection_fun
    )
  end

  defp zip_empty_intersection?([], _types2), do: false
  defp zip_empty_intersection?(_types1, []), do: false

  defp zip_empty_intersection?([type1 | rest1], [type2 | rest2]) do
    case empty?(bare_intersection(type1, type2)) do
      true -> true
      false -> zip_empty_intersection?(rest1, rest2)
    end
  end

  defp tuple_sizes_strategy(:closed, n1, :closed, n2) when n1 != n2, do: :disjoint
  defp tuple_sizes_strategy(:closed, n1, :closed, n2) when n1 == n2, do: :left_subtype_of_right
  defp tuple_sizes_strategy(:closed, n1, :open, n2) when n1 < n2, do: :disjoint
  defp tuple_sizes_strategy(_, n1, :open, n2) when n1 >= n2, do: :left_subtype_of_right
  defp tuple_sizes_strategy(:open, n1, :closed, n2) when n1 > n2, do: :disjoint
  defp tuple_sizes_strategy(_, _, _, _), do: :none

  defp tuple_difference(_, bdd_leaf(:open, [])),
    do: :bdd_bot

  defp tuple_difference(bdd_leaf(:open, entries) = open, bdd_leaf(:closed, [])),
    do: if(entries == [], do: bdd_leaf_new(:open, [:term]), else: open)

  defp tuple_difference(bdd_leaf(:open, []), bdd2) when is_tuple(bdd2),
    do: bdd_negation(bdd2)

  defp tuple_difference(bdd1, bdd2),
    do: bdd_difference(bdd1, bdd2)

  defp tuple_line_empty?(tag, elements, negs, memo) do
    case tuple_line_elements_empty?(elements, memo) do
      {true, memo} -> {true, memo}
      {false, memo} when negs == [] -> {false, memo}
      {false, memo} -> tuple_line_negs_empty?(tag, elements, negs, memo)
    end
  end

  defp tuple_line_intersection({tag1, elements1}, bdd_leaf(tag2, elements2), _seen) do
    case tuple_sizes_strategy(tag1, length(elements1), tag2, length(elements2)) do
      :disjoint ->
        :empty

      _ ->
        tag = if tag1 == :open and tag2 == :open, do: :open, else: :closed
        {tag, zip_intersection(elements1, elements2, [], &bare_intersection/2)}
    end
  end

  defp tuple_line_elements_empty?(elements),
    do: memo_drop(tuple_line_elements_empty?(elements, @empty_memo))

  defp tuple_line_elements_empty?(elements, memo),
    do: memo_any(elements, memo, &empty_seen?/2)

  defp zip_intersection([], types2, acc, _intersection_fun), do: :lists.reverse(acc, types2)
  defp zip_intersection(types1, [], acc, _intersection_fun), do: :lists.reverse(acc, types1)

  defp zip_intersection([type1 | rest1], [type2 | rest2], acc, intersection_fun) do
    zip_intersection(rest1, rest2, [intersection_fun.(type1, type2) | acc], intersection_fun)
  end

  defp tuple_empty?(bdd), do: memo_drop(tuple_empty?(bdd, @empty_memo))

  defp tuple_empty?(bdd, memo), do: bdd_empty?(:tuple, bdd, memo)

  defp tuple_line_negs_empty?(tag, elements, negs),
    do: memo_drop(tuple_line_negs_empty?(tag, elements, negs, @empty_memo))

  defp tuple_line_negs_empty?(_, _, [], memo), do: {false, memo}

  # Open empty negation makes it empty
  defp tuple_line_negs_empty?(_, _, [bdd_leaf(:open, []) | _], memo), do: {true, memo}
  # Open positive can't be emptied by a single closed negative
  defp tuple_line_negs_empty?(:open, _pos, [bdd_leaf(:closed, _)], memo), do: {false, memo}

  defp tuple_line_negs_empty?(tag, elements, [bdd_leaf(neg_tag, neg_elements) | negs], memo) do
    n = length(elements)
    m = length(neg_elements)

    # Scenarios where the difference is guaranteed to be empty:
    # 1. When removing larger tuples from a fixed-size positive tuple
    # 2. When removing smaller tuples from larger tuples
    if (tag == :closed and n < m) or (neg_tag == :closed and n > m) do
      tuple_line_negs_empty?(tag, elements, negs, memo)
    else
      # Compute all meets upfront. If any of them is empty, the negative tuple
      # is disjoint from the line, so we skip it before splitting the line on
      # earlier elements.
      case tuple_elements_meets(elements, neg_elements, [], memo) do
        {:disjoint, memo} ->
          tuple_line_negs_empty?(tag, elements, negs, memo)

        {meets, memo} ->
          tuple_elements_empty?([], tag, elements, neg_elements, meets, negs, memo)
          |> memo_and(&tuple_empty_arity?(n, m, tag, elements, neg_tag, negs, &1))
      end
    end
  end

  defp tuple_elements_meets(_elements, [], acc, memo), do: {:lists.reverse(acc), memo}

  defp tuple_elements_meets(elements, [neg_type | neg_elements], acc, memo) do
    # Handles the case where {tag, elements} is an open tuple, like {:open, []}
    {ty, elements} =
      case elements do
        [ty | elements] -> {ty, elements}
        [] -> {term(), []}
      end

    meet = bare_intersection(ty, neg_type)

    case empty_seen?(meet, memo) do
      {true, memo} -> {:disjoint, memo}
      {false, memo} -> tuple_elements_meets(elements, neg_elements, [meet | acc], memo)
    end
  end

  # Recursively check elements for emptiness
  defp tuple_elements_empty?(_, _, _, [], _, _, memo), do: {true, memo}

  defp tuple_elements_empty?(
         acc_meet,
         tag,
         elements,
         [neg_type | neg_elements],
         [meet | meets],
         negs,
         memo
       ) do
    # Handles the case where {tag, elements} is an open tuple, like {:open, []}
    {ty, elements} =
      case elements do
        [ty | elements] -> {ty, elements}
        [] -> {term(), []}
      end

    diff = bare_difference(ty, neg_type)

    case empty_seen?(diff, memo) do
      {true, memo} ->
        # The element is a subtype of the negative element, so their intersection is ty.
        tuple_elements_empty?([ty | acc_meet], tag, elements, neg_elements, meets, negs, memo)

      {false, memo} ->
        tuple_line_negs_empty?(tag, :lists.reverse(acc_meet, [diff | elements]), negs, memo)
        |> memo_and(
          &tuple_elements_empty?([meet | acc_meet], tag, elements, neg_elements, meets, negs, &1)
        )
    end
  end

  # Determines if the set difference is empty when:
  # - Positive tuple: {tag, elements} of size n
  # - Negative tuple: open or closed tuples of size m
  defp tuple_empty_arity?(_n, _m, :closed, _elements, _neg_tag, _negs, memo), do: {true, memo}

  defp tuple_empty_arity?(n, m, _tag, elements, neg_tag, negs, memo) do
    # The tuples to consider are all those of size n to m - 1, and if the negative tuple is
    # closed, we also need to consider tuples of size at least m + 1.
    tuple_empty_sizes?(n, m, elements, negs, memo)
    |> memo_and(fn memo ->
      if neg_tag == :open,
        do: {true, memo},
        else: tuple_line_negs_empty?(:open, tuple_fill(elements, m + 1), negs, memo)
    end)
  end

  # Checks the closed tuples of sizes n to m - 1.
  defp tuple_empty_sizes?(n, m, elements, negs, memo) when n < m do
    tuple_line_negs_empty?(:closed, tuple_fill(elements, n), negs, memo)
    |> memo_and(&tuple_empty_sizes?(n + 1, m, elements, negs, &1))
  end

  defp tuple_empty_sizes?(_n, _m, _elements, _negs, memo), do: {true, memo}

  defp tuple_eliminate_negations(tag, elements, negs) do
    :lists.foldl(
      fn bdd_leaf(neg_tag, neg_elements), acc ->
        :lists.flatmap(
          fn {tag, elements} ->
            tuple_eliminate_single_negation(tag, elements, {neg_tag, neg_elements})
          end,
          acc
        )
      end,
      [{tag, elements}],
      negs
    )
  end

  # Returns tuples whose union is the difference. The size and content
  # branches may overlap.
  defp tuple_eliminate_single_negation(tag, elements, {neg_tag, neg_elements}) do
    n = length(elements)
    m = length(neg_elements)

    # Scenarios where the tuples are disjoint, so the positive tuple is unchanged:
    # 1. When removing larger tuples from a fixed-size positive tuple
    # 2. When removing smaller fixed-size tuples from larger tuples
    # 3. When there is no intersection between the elements of the two tuples
    if (tag == :closed and n < m) or (neg_tag == :closed and n > m) or
         zip_empty_intersection?(elements, neg_elements) do
      [{tag, elements}]
    else
      tuple_elim_size(n, m, tag, elements, neg_tag) ++
        tuple_elim_content([], tag, elements, neg_elements)
    end
  end

  # Build a disjoint disjunction for {t1,...,tn} /\ not {u1,...,un}
  # by splitting on the *earliest* index where they differ.
  #
  # Invariant:
  # - `acc` holds the prefix we've already forced to *match* the negative tuple,
  #   stored in reverse order (so we can `:lists.reverse/2` at the end when we emit).
  # - `elements` are the yet-unprocessed positive tuple element types.
  # - `neg_elements` are the corresponding negative tuple element types.
  #
  # For position i:
  #   - One branch mismatches here:  (ti \ ui), with earlier positions fixed to bare_intersection(tj, uj).
  #   - The other recursive path forces match here: bare_intersection(ti, ui) and continues to i+1.
  #
  # This yields disjoint branches like:
  #   {t1 /\ not u1, t2, t3, ...} OR {t1 /\ u1, t2 /\ not u2, t3, ...} OR {t1/\u1, t2/\u2, t3/\ not u3, ...} ...
  defp tuple_elim_content(acc, tag, elements, [neg_type | neg_elements]) do
    # If `elements` is shorter (an open tuple), default to top type `term()`.
    [ty | rest] =
      case elements do
        [] -> [term()]
        [_ | _] -> elements
      end

    # ti \ ui  (i.e., ti and not ui)
    diff = bare_difference(ty, neg_type)
    # ti /\ ui
    meet = bare_intersection(ty, neg_type)

    # Branch where the earliest difference is *here*.
    # Earlier positions are the accumulated matches in `acc`;
    # later positions remain unconstrained (`rest` as-is).
    here_branch =
      if empty?(diff) do
        []
      else
        [{tag, :lists.reverse(acc, [diff | rest])}]
      end

    # Branches where we force equality here and defer the first difference to later positions.
    later_branches =
      if empty?(meet) do
        []
      else
        tuple_elim_content([meet | acc], tag, rest, neg_elements)
      end

    here_branch ++ later_branches
  end

  # No more negative elements to process: there is no "all-equal" branch to add,
  # because we're constructing {t} and not {u}, which must differ somewhere.
  defp tuple_elim_content(_acc, _tag, _elements, []) do
    []
  end

  # Eliminates negations according to size
  # Example: {integer(), ...} and not {term(), term(), ...} contains {integer()}
  # The tuples to consider are all those of size n to m - 1, and if the negative tuple is
  # closed, we also need to consider tuples of size at least m + 1.
  defp tuple_elim_size(_, _, :closed, _, _), do: []

  defp tuple_elim_size(n, m, :open, elements, neg_tag) do
    acc =
      if neg_tag == :open do
        []
      else
        [{:open, tuple_fill(elements, m + 1)}]
      end

    tuple_elim_sizes(n, m, elements, acc)
  end

  defp tuple_elim_sizes(i, m, elements, acc) when i < m,
    do: tuple_elim_sizes(i + 1, m, elements, [{:closed, tuple_fill(elements, i)} | acc])

  defp tuple_elim_sizes(_i, _m, _elements, acc), do: acc

  defp tuple_union(bdd_leaf(:open, []) = leaf, _), do: leaf
  defp tuple_union(_, bdd_leaf(:open, []) = leaf), do: leaf
  defp tuple_union(bdd1, bdd2), do: bdd_union(bdd1, bdd2)

  defp tuple_to_quoted(bdd, recur, opts) do
    tuple_bdd_to_dnf_with_negations(bdd)
    |> opt_tuple_fusion()
    |> Enum.map(&tuple_literal_to_quoted(&1, recur, opts))
  end

  # Transforms a bdd into a union of tuples with no negations.
  defp tuple_bdd_to_dnf_no_negations(bdd) do
    :lists.flatmap(
      fn {tag, elements, negs} ->
        if tuple_line_elements_empty?(elements),
          do: [],
          else: tuple_eliminate_negations(tag, elements, negs)
      end,
      bdd_lines_to_dnf(:tuple, [], {:open, []}, [], bdd, @empty_memo)
    )
    # We want to avoid each_singleton? from failing,
    # so we remove contiguous duplicates (cheaper than uniq)
    |> dedup_contiguous()
  end

  defp dedup_contiguous([x, x | rest]), do: dedup_contiguous([x | rest])
  defp dedup_contiguous([x | rest]), do: [x | dedup_contiguous(rest)]
  defp dedup_contiguous([]), do: []

  defp tuple_bdd_to_dnf_with_negations(bdd) do
    :lists.foldl(
      fn {tag, elements, negs} = line, acc ->
        if tuple_line_elements_empty?(elements) or tuple_line_negs_empty?(tag, elements, negs),
          do: acc,
          else: [line | acc]
      end,
      [],
      bdd_lines_to_dnf(:tuple, [], {:open, []}, [], bdd, @empty_memo)
    )
  end

  defp tuple_literal_to_quoted({:closed, [], []}, _recur, _opts), do: {:{}, [], []}

  defp tuple_literal_to_quoted({tag, elements, negs}, recur, opts) do
    pos = tuple_fields_to_quoted(tag, elements, recur, opts)

    Enum.reduce(negs, pos, fn bdd_leaf(tag, elements), acc ->
      {:and, [], [acc, {:not, [], [tuple_fields_to_quoted(tag, elements, recur, opts)]}]}
    end)
  end

  defp tuple_fields_to_quoted(tag, elements, recur, opts) do
    case tag do
      :closed -> {:{}, [], Enum.map(elements, &recur.(&1, opts))}
      :open -> {:{}, [], Enum.map(elements, &recur.(&1, opts)) ++ [{:..., [], nil}]}
    end
  end

  # Pads a list of elements with term().
  defp tuple_fill(elements, desired_length) do
    pad_length = desired_length - length(elements)

    if pad_length < 0 do
      raise ArgumentError, "tuple_fill: elements are longer than the desired length"
    else
      elements ++ :lists.duplicate(pad_length, term())
    end
  end

  @doc """
  Fetches the type of the value returned by accessing `index` on `tuple`
  with the assumption that the descr is exclusively a tuple (or dynamic).

  Returns one of:

  - `{false, type}` if the element is always accessible and has the given `type`.
  - `{true, type}` if the element is dynamically optional and has the given `type`.
  - `:badindex` if the index is never accessible in the tuple type.
  - `:badtuple` if the descr is not a tuple type.

  ## Examples

      iex> tuple_fetch(tuple([integer(), atom()]), 0)
      {false, integer()}

      iex> tuple_fetch(dynamic(), 0)
      {true, dynamic()}

      iex> tuple_fetch(bare_union(tuple([integer()]), tuple([integer(), atom()])), 1)
      :badindex

      iex> tuple_fetch(integer(), 0)
      :badtuple

  """
  def tuple_fetch(_, index) when index < 0, do: :badindex
  def tuple_fetch(:term, _key), do: :badtuple

  def tuple_fetch({_, _, _} = node, key),
    do: tuple_fetch(unfold(node), key)

  def tuple_fetch({:type_variables, _} = descr, key),
    do: tuple_fetch(monomorphic_descr(descr), key)

  def tuple_fetch(%{} = descr, key) when is_integer(key) do
    case :maps.take(:dynamic, descr) do
      :error ->
        if descr_key?(descr, :tuple) and non_empty_tuple_only?(descr) do
          {static_type, static_optional?} = tuple_fetch_static(descr, key)

          # If I access a static tuple at a "open position", we have two options:
          #
          # 1. Do not allow the access and return :badindex,
          #    you must use dynamic for these cases (this is what we chose for maps)
          #
          # 2. Allow the access and return the static type
          #
          # The trouble with allowing the access is that it is a potential runtime
          # error not being caught by the type system.
          #
          # This applies when checking a concrete index. Non-literal element/elem
          # calls use tuple_values/1 instead, since no inaccessible index has been
          # selected statically.
          if static_optional? or empty?(static_type) do
            :badindex
          else
            {false, static_type}
          end
        else
          :badtuple
        end

      {dynamic, static} ->
        if descr_key?(dynamic, :tuple) and tuple_only?(static) do
          {dynamic_type, dynamic_optional?} = tuple_fetch_static(dynamic, key)
          {static_type, static_optional?} = tuple_fetch_static(static, key)

          if empty?(dynamic_type) do
            :badindex
          else
            {static_optional? or dynamic_optional?, opt_union(dynamic(dynamic_type), static_type)}
          end
        else
          :badtuple
        end
    end
  end

  defp tuple_only?(descr), do: empty?(Map.delete(descr, :tuple))

  defp non_empty_tuple_only?(descr) do
    case :maps.take(:tuple, descr) do
      :error -> false
      {tuple_bdd, rest} -> empty?(rest) and not tuple_empty?(tuple_bdd)
    end
  end

  defp tuple_fetch_static(descr, index) when is_integer(index) do
    case descr do
      :term -> {term(), true}
      %{tuple: bdd_leaf(tag, elements)} -> tuple_fetch_leaf(tag, elements, index)
      %{tuple: bdd} -> tuple_bdd_fetch_static(bdd, index)
      %{} -> {none(), false}
    end
  end

  # An empty literal, such as one with a none() element, has no elements
  # to fetch, as done for the lines of tuple_bdd_fetch_static/2.
  defp tuple_fetch_leaf(tag, elements, index) do
    if tuple_line_elements_empty?(elements),
      do: {none(), false},
      else: tuple_fetch_element(elements, index, tag)
  end

  defp tuple_bdd_fetch_static(bdd, index) do
    {descr, optional?} =
      tuple_bdd_fetch_lines(tuple_bdd_to_dnf_with_negations(bdd), index, {none(), false})

    {descr, optional? or not tuple_of_size_at_least_static?(%{tuple: bdd}, index + 1)}
  end

  # Stops once the lines hold every element and an optional one.
  defp tuple_bdd_fetch_lines(_lines, _index, {:term, true} = acc), do: acc
  defp tuple_bdd_fetch_lines([], _index, acc), do: acc

  # Optimization: if there are no negatives
  defp tuple_bdd_fetch_lines([{tag, elements, []} | lines], index, {acc_descr, acc_optional?}) do
    {descr, optional?} = tuple_fetch_element(elements, index, tag)
    acc = {opt_union(descr, acc_descr), optional? or acc_optional?}
    tuple_bdd_fetch_lines(lines, index, acc)
  end

  defp tuple_bdd_fetch_lines(
         [{tag, elements, negs} | lines],
         index,
         {acc_descr, acc_optional?} = acc
       ) do
    acc =
      case tuple_take_element(elements, index, tag) do
        :empty ->
          acc

        {value, bdd} ->
          # Negatives can only remove values from the element, so if adding
          # the whole element does not change acc, there is nothing to remove
          full_descr = opt_union(value, acc_descr)

          if full_descr == acc_descr do
            acc
          else
            negative = tuple_split_negative_pairs(negs, index)

            if tuple_pair_projection_keeps_full_fst?(negative, bdd) do
              {full_descr, acc_optional?}
            else
              descr =
                :lists.foldl(
                  fn {field, _}, acc -> opt_union(field, acc) end,
                  acc_descr,
                  tuple_project_negative_pairs(negative, value, bdd)
                )

              {descr, acc_optional?}
            end
          end
      end

    tuple_bdd_fetch_lines(lines, index, acc)
  end

  # Projects a difference of field/remainder products. The literals
  # have been mapped through the inverse image of tuple insertion, so
  # no optional-field cases remain.
  # Removal formula is {t, s} \ {t₁, s₁} = {t \ t₁, s} ∪ {t ∩ t₁, s \ s₁}
  defp tuple_project_negative_pairs(negative, value, bdd) do
    :lists.foldl(
      fn {neg_value, neg_bdd}, acc ->
        :lists.foldl(
          fn {field, bdd}, acc ->
            # If the negative tag is closed, then they are likely disjoint,
            # so we can drastically cut down the amount of operations.
            if match?(bdd_leaf(:closed, _), neg_bdd) and
                 tuple_empty?(tuple_intersection(bdd, neg_bdd)) do
              [{field, bdd} | acc]
            else
              intersection_field = opt_intersection(field, neg_value)

              if empty?(intersection_field) do
                [{field, bdd} | acc]
              else
                diff_bdd = tuple_difference(bdd, neg_bdd)

                if tuple_empty?(diff_bdd) do
                  prepend_tuple_pair_unless_empty_diff(field, neg_value, bdd, acc)
                else
                  acc = [{intersection_field, diff_bdd} | acc]
                  prepend_tuple_pair_unless_empty_diff(field, neg_value, bdd, acc)
                end
              end
            end
          end,
          [],
          acc
        )
      end,
      [{value, bdd}],
      negative
    )
  end

  defp prepend_tuple_pair_unless_empty_diff(value, neg_value, bdd, acc) do
    diff = opt_difference(value, neg_value)
    if empty?(diff), do: acc, else: [{diff, bdd} | acc]
  end

  # Splits every negative tuple literal into its value/remainder pair at `index`.
  defp tuple_split_negative_pairs(negs, index) do
    :lists.foldl(
      fn bdd_leaf(tag, elements), acc ->
        case tuple_take_element(elements, index, tag) do
          :empty -> acc
          pair -> [pair | acc]
        end
      end,
      [],
      negs
    )
  end

  # Projection shortcuts for the pair-shaped tuple split below. These are
  # existential checks: if at least one remaining-tuple sample avoids all
  # negative remaining tuples, the full value side survives; dually, if at least
  # one value sample avoids all negative values, the full remaining-tuple side
  # survives. If neither shortcut applies, we fall back to the regular split.
  defp tuple_pair_projection_keeps_full_fst?(negative, bdd) do
    neg_bdd =
      :lists.foldl(
        fn {_neg_value, neg_bdd}, acc -> tuple_union(neg_bdd, acc) end,
        :bdd_bot,
        negative
      )

    not tuple_empty?(tuple_difference(bdd, neg_bdd))
  end

  defp tuple_pair_projection_keeps_full_snd?(negative, value) do
    neg_values =
      :lists.foldl(
        fn {neg_value, _neg_bdd}, acc -> opt_union(neg_value, acc) end,
        none(),
        negative
      )

    not empty?(opt_difference(value, neg_values))
  end

  defp tuple_fetch_element([], _, :open), do: {term(), true}
  defp tuple_fetch_element([], _, :closed), do: {none(), true}
  defp tuple_fetch_element([h | _], 0, _tag), do: {h, false}
  defp tuple_fetch_element([_ | t], i, tag), do: tuple_fetch_element(t, i - 1, tag)

  # Computes the inverse image of a tuple literal under insertion at `index`:
  # {value, remainder} represents all pairs whose insertion belongs to the
  # literal.
  defp tuple_take_element(elements, index, tag) do
    case do_tuple_take_element(elements, index, []) do
      :error when tag == :closed -> :empty
      :error -> {term(), tuple_new(:open, tuple_fill(elements, index))}
      {value, elements} -> {value, tuple_new(tag, elements)}
    end
  end

  defp do_tuple_take_element([], _, _), do: :error
  defp do_tuple_take_element([h | t], 0, acc), do: {h, :lists.reverse(acc, t)}
  defp do_tuple_take_element([h | t], i, acc), do: do_tuple_take_element(t, i - 1, [h | acc])

  @doc """
  Returns all of the values that are part of a tuple.

  Returns `:badtuple` if the projection is invalid or the tuple descriptor is uninhabited.
  """
  def tuple_values(:term), do: :badtuple
  def tuple_values({_, _, _} = node), do: tuple_values(unfold(node))
  def tuple_values({:type_variables, _} = descr), do: tuple_values(monomorphic_descr(descr))
  def tuple_values(descr) when descr == %{}, do: :badtuple

  def tuple_values(descr) do
    case :maps.take(:dynamic, descr) do
      :error ->
        if non_empty_tuple_only?(descr) do
          process_tuples_values(Map.get(descr, :tuple, :bdd_bot))
        else
          :badtuple
        end

      {dynamic, static} ->
        with true <- tuple_only?(static) and descr_key?(dynamic, :tuple),
             %{tuple: bdd} = unfold(dynamic),
             false <- tuple_empty?(bdd) do
          dynamic(process_tuples_values(bdd))
          |> opt_union(process_tuples_values(Map.get(static, :tuple, :bdd_bot)))
        else
          _ -> :badtuple
        end
    end
  end

  defp process_tuples_values(bdd) do
    :lists.foldl(
      fn {tag, elements}, acc ->
        cond do
          :lists.any(&empty?/1, elements) -> none()
          tag == :open -> term()
          tag == :closed -> :lists.foldl(&opt_union/2, none(), elements)
        end
        |> opt_union(acc)
      end,
      none(),
      tuple_bdd_to_dnf_no_negations(bdd)
    )
  end

  @doc """
  Delete an element from the tuple.

  Returns the new type, `:badindex`, or `:badtuple`.
  """
  def tuple_delete_at(:term, _key), do: :badtuple

  def tuple_delete_at({_, _, _} = node, index),
    do: tuple_delete_at(unfold(node), index)

  def tuple_delete_at({:type_variables, _} = descr, index),
    do: tuple_delete_at(monomorphic_descr(descr), index)

  def tuple_delete_at(descr, index) when is_integer(index) and index >= 0 do
    case :maps.take(:dynamic, descr) do
      :error ->
        # Note: the empty type is not a valid input
        is_proper_tuple? = descr_key?(descr, :tuple) and non_empty_tuple_only?(descr)
        is_proper_size? = tuple_of_size_at_least_static?(descr, index + 1)

        cond do
          is_proper_tuple? and is_proper_size? -> tuple_delete_static(descr, index)
          is_proper_tuple? -> :badindex
          true -> :badtuple
        end

      {dynamic, static} ->
        is_proper_tuple? = descr_key?(dynamic, :tuple) and tuple_only?(static)
        is_proper_size? = tuple_of_size_at_least_static?(static, index + 1)

        cond do
          is_proper_tuple? and is_proper_size? ->
            static_result = tuple_delete_static(static, index)

            # Prune for dynamic values that make the operation succeed.
            dynamic_input = opt_intersection(dynamic, tuple_of_size_at_least(index + 1))

            if empty?(dynamic_input) and empty?(static) do
              :badindex
            else
              dynamic_result = tuple_delete_static(dynamic_input, index)
              opt_union(dynamic(dynamic_result), static_result)
            end

          # Highlight the case where the issue is an index out of range from the tuple
          is_proper_tuple? ->
            :badindex

          true ->
            :badtuple
        end
    end
  end

  def tuple_delete_at(_, _), do: :badindex

  # Takes a static tuple type and removes an index from it.
  defp tuple_delete_static(%{tuple: bdd}, index) do
    bdd =
      :lists.foldl(
        fn
          {tag, elements, []}, acc ->
            case tuple_take_element(elements, index, tag) do
              :empty ->
                acc

              {_value, bdd} ->
                opt_tuple_union(bdd, acc)
            end

          {tag, elements, negs}, acc ->
            case tuple_take_element(elements, index, tag) do
              :empty ->
                acc

              {value, bdd} ->
                negative = tuple_split_negative_pairs(negs, index)

                if tuple_pair_projection_keeps_full_snd?(negative, value) do
                  opt_tuple_union(bdd, acc)
                else
                  :lists.foldl(
                    fn {_, bdd}, acc -> opt_tuple_union(bdd, acc) end,
                    acc,
                    tuple_project_negative_pairs(negative, value, bdd)
                  )
                end
            end
        end,
        :bdd_bot,
        tuple_bdd_to_dnf_with_negations(bdd)
      )

    %{tuple: bdd}
  end

  # If there is no tuple part to this static type, there is nothing to delete.
  defp tuple_delete_static(_type, _key), do: none()

  @doc """
  Insert an element at the tuple.

  Returns the new type, `:badindex`, or `:badtuple`.
  Notice, however, the range for indexes is inclusive.
  """
  def tuple_insert_at(:term, _key, _type), do: :badtuple

  def tuple_insert_at({_, _, _} = node, index, type),
    do: tuple_insert_at(unfold(node), index, type)

  def tuple_insert_at({:type_variables, _} = descr, index, type),
    do: tuple_insert_at(monomorphic_descr(descr), index, type)

  def tuple_insert_at(descr, index, type) when is_integer(index) and index >= 0 do
    case split_dynamic(unfold(type)) do
      {_dynamic_type, _static_type, false} ->
        tuple_insert_at_checked(descr, index, type)

      {dynamic_type, static_type, true} ->
        case tuple_insert_at_checked(descr, index, dynamic_type) do
          dynamic_result when is_descr(dynamic_result) ->
            dynamic_result = dynamic(dynamic_result)

            if empty?(static_type) do
              dynamic_result
            else
              case tuple_insert_at_checked(descr, index, static_type) do
                static_result when is_descr(static_result) ->
                  opt_union(dynamic_result, static_result)

                error ->
                  error
              end
            end

          error ->
            error
        end
    end
  end

  def tuple_insert_at(_, _, _), do: :badindex

  defp tuple_insert_at_checked(descr, index, type) do
    case :maps.take(:dynamic, descr) do
      :error ->
        # Note: the empty type is not a valid input
        is_proper_tuple? = descr_key?(descr, :tuple) and non_empty_tuple_only?(descr)
        is_proper_size? = index == 0 or tuple_of_size_at_least_static?(descr, index)

        cond do
          is_proper_tuple? and is_proper_size? -> tuple_insert_static(descr, index, type)
          is_proper_tuple? -> :badindex
          true -> :badtuple
        end

      {dynamic, static} ->
        is_proper_tuple? = descr_key?(dynamic, :tuple) and tuple_only?(static)
        is_proper_size? = index == 0 or tuple_of_size_at_least_static?(static, index)

        cond do
          is_proper_tuple? and is_proper_size? ->
            static_result = tuple_insert_static(static, index, type)

            # Prune for dynamic values that make the intersection succeed
            dynamic_input = opt_intersection(dynamic, tuple_of_size_at_least(index))

            if empty?(dynamic_input) and empty?(static) do
              :badindex
            else
              dynamic_result = tuple_insert_static(dynamic_input, index, type)
              opt_union(dynamic(dynamic_result), static_result)
            end

          # Highlight the case where the issue is an index out of range from the tuple
          is_proper_tuple? ->
            :badindex

          true ->
            :badtuple
        end
    end
  end

  defp tuple_insert_static(%{tuple: bdd} = descr, index, type) do
    %{
      descr
      | tuple:
          if tuple_bdd_positive?(bdd) do
            # A pure disjunction of leaves: the insert distributes over the union.
            # The inserted leaves get new keys, so they are united again to keep the
            # literals of the bdd ordered.
            tuple_insert_leaves(bdd, index, type, :bdd_bot)
          else
            # The bdd carries negations and/or implicit `:bdd_top` positive paths
            # (e.g. from `tuple_difference(open_tuple([]), _) -> bdd_negation`).
            # Inserting into its leaves would skip the implicit top (losing the insert)
            # and wrongly transform negated leaves. Expand to the exact negation-free
            # positive DNF first, then insert into each leaf.
            :lists.foldl(
              fn {tag, elements}, acc ->
                tuple_union(tuple_insert_leaf(tag, elements, index, type), acc)
              end,
              :bdd_bot,
              tuple_bdd_to_dnf_no_negations(bdd)
            )
          end
    }
  end

  defp tuple_insert_static(_descr, _index, _type), do: none()

  defp tuple_insert_leaves(:bdd_bot, _index, _type, acc), do: acc

  defp tuple_insert_leaves(bdd_leaf(tag, elements), index, type, acc),
    do: tuple_union(tuple_insert_leaf(tag, elements, index, type), acc)

  defp tuple_insert_leaves(
         {_, bdd_leaf(tag, elements), :bdd_top, union, :bdd_bot},
         index,
         type,
         acc
       ) do
    acc = tuple_union(tuple_insert_leaf(tag, elements, index, type), acc)
    tuple_insert_leaves(union, index, type, acc)
  end

  # Inserts `type` at `index` into a single tuple literal. If the tuple is open,
  # it is filled with `term()` up to `index` first.
  # Closed tuples shorter than `index` are empty after the input is guarded with
  # `tuple_of_size_at_least` (such as `{none()}`, which has every size), so they
  # are skipped.
  defp tuple_insert_leaf(:closed, elements, index, _type) when length(elements) < index,
    do: :bdd_bot

  defp tuple_insert_leaf(tag, elements, index, type) do
    elements =
      if tag == :open and length(elements) < index do
        tuple_fill(elements, index)
      else
        elements
      end

    {before, after_index} = :lists.split(index, elements)
    bdd_leaf_new(tag, before ++ [type | after_index])
  end

  # Inserting into the leaves of a BDD is exact only on a pure positive disjunction
  # of leaves (every node keeps its literal on the constrained-top branch with no
  # dual branch). Any dual branch (or implicit `:bdd_top` in negated position)
  # would be transformed incorrectly or skipped.
  defp tuple_bdd_positive?(:bdd_bot), do: true
  defp tuple_bdd_positive?(bdd_leaf(_, _)), do: true
  defp tuple_bdd_positive?({_, _lit, :bdd_top, u, :bdd_bot}), do: tuple_bdd_positive?(u)
  defp tuple_bdd_positive?(_), do: false

  @doc """
  Replace an element in the tuple at the given (0-based) index.

  Returns the new type, `:badindex`, or `:badtuple`.
  """
  def tuple_replace_at(descr, index, type) when is_integer(index) and index >= 0 do
    case tuple_delete_at(descr, index) do
      descr when is_descr(descr) -> tuple_insert_at(descr, index, type)
      error -> error
    end
  end

  def tuple_replace_at(_, _, _), do: :badindex

  defp tuple_of_size_at_least(n) when is_integer(n) and n >= 0 do
    %{tuple: tuple_new(:open, :lists.duplicate(n, term()))}
  end

  defp tuple_of_size_at_least_static?(descr, index) do
    case descr do
      %{tuple: bdd} ->
        tuple_bdd_positive_size_at_least?(bdd, index) or
          tuple_empty?(tuple_difference(bdd, tuple_new(:open, :lists.duplicate(index, term()))))

      %{} ->
        true
    end
  end

  # This is a cheap proof that a tuple type has a size lower bound.
  #
  # In an intersection of tuples, the size is lower-bounded by each tuple literal
  # we encounter. So we can find a lower bound on the size by making sure that all
  # paths in the bdd have at least one tuple literal with a size >= to index.
  #
  # We don't need to check that the elements are not equivalent to none(), since in
  # that case the intersection will be equivalent to none() and will disappear.
  #
  # This misses the case where the lower bound is proven by negations. For instance,
  # the type "{...} and not {}" has a size of at least 1.
  defp tuple_bdd_positive_size_at_least?(_bdd, 0), do: true

  defp tuple_bdd_positive_size_at_least?(bdd, index),
    do: tuple_bdd_positive_size_at_least?(bdd, index, false)

  defp tuple_bdd_positive_size_at_least?(_bdd, _index, true), do: true
  defp tuple_bdd_positive_size_at_least?(:bdd_bot, _index, _guaranteed?), do: true
  defp tuple_bdd_positive_size_at_least?(:bdd_top, _index, guaranteed?), do: guaranteed?

  defp tuple_bdd_positive_size_at_least?(bdd_leaf(_tag, elements), index, _guaranteed?) do
    length(elements) >= index
  end

  defp tuple_bdd_positive_size_at_least?(
         {_, bdd_leaf(_tag, elements), c, u, d},
         index,
         guaranteed?
       ) do
    literal_guaranteed? = length(elements) >= index

    tuple_bdd_positive_size_at_least?(u, index, guaranteed?) and
      tuple_bdd_positive_size_at_least?(c, index, literal_guaranteed?) and
      tuple_bdd_positive_size_at_least?(d, index, guaranteed?)
  end

  ## BDD helpers

  # Some of our operations rely on eliminating closed tuples/maps,
  # so we make sure they always come first.
  #
  # Leaves are ordered by their key, which is the size of the leaf
  # (such as the number of fields in maps and elements in tuples)
  # followed by its hash (which fits in 27 bits). Smaller leaves come
  # first, so when intersecting a small type (such as a refinement)
  # with a large one, the large one is kept as is under the small one,
  # instead of the small one being pushed into all of its branches.
  #
  # Sizes are capped at 2^31 - 1 and hashes fit in 27 bits, so keys
  # fit in 58 bits, which keeps all keys within the VM's small integers.
  # See @closed_offset at the top for the offset of closed leaves.
  @max_leaf_size (1 <<< 31) - 1

  defp bdd_leaf_new(:closed, arg2),
    do: {bdd_leaf_key(arg2, :erlang.phash2(bdd_hash_term(arg2))) - @closed_offset, :closed, arg2}

  defp bdd_leaf_new(arg1, arg2),
    do: {bdd_leaf_key(arg2, :erlang.phash2(bdd_hash_term([arg1 | arg2]))), arg1, arg2}

  # Reuse nested BDD hashes instead of traversing shared recursive-list heads.
  # Hash collisions still compare the complete original literals.
  defp bdd_hash_term({hash, _, _}) when is_integer(hash), do: {:bdd, hash}
  defp bdd_hash_term({hash, _, _, _, _}) when is_integer(hash), do: {:bdd, hash}
  defp bdd_hash_term({_, _, _}), do: :type_node

  defp bdd_hash_term(term) when is_map(term),
    do: Map.new(term, fn {key, value} -> {bdd_hash_term(key), bdd_hash_term(value)} end)

  defp bdd_hash_term(term) when is_tuple(term),
    do: term |> Tuple.to_list() |> Enum.map(&bdd_hash_term/1) |> List.to_tuple()

  defp bdd_hash_term([head | tail]), do: [bdd_hash_term(head) | bdd_hash_term(tail)]
  defp bdd_hash_term(term), do: term

  defp bdd_leaf_key(arg, hash) when is_list(arg),
    do: (min(length(arg), @max_leaf_size) <<< 27) + hash

  defp bdd_leaf_key(_arg, hash), do: hash

  defp bdd_node_new(lit, c, u, d),
    do: {bdd_compute_hash(lit, c, u, d), lit, c, u, d}

  # Boost-style hash_combine for four already-hashed integers.
  # Cheaper than :erlang.phash2({lit, c, u, d}) and good enough for ruling out equality.
  defp bdd_compute_hash(lit, c, u, d) do
    h1 = bdd_combine_hash(bdd_hash(lit), bdd_hash(c))
    h2 = bdd_combine_hash(h1, bdd_hash(u))
    bdd_combine_hash(h2, bdd_hash(d)) &&& 0xFFFFFFFF
  end

  @compile {:inline, bdd_combine_hash: 2, bdd_hash: 1}
  defp bdd_combine_hash(acc, x) do
    bxor(acc, x + 0x9E3779B9 + (acc <<< 6) + (acc >>> 2))
  end

  @bdd_bot_hash :erlang.phash2(:bdd_bot)
  @bdd_top_hash :erlang.phash2(:bdd_top)

  defp bdd_hash(:bdd_bot), do: @bdd_bot_hash
  defp bdd_hash(:bdd_top), do: @bdd_top_hash
  defp bdd_hash({key, _, _}), do: key &&& 0xFFFFFFFF
  defp bdd_hash({hash, _, _, _, _}), do: hash

  def bdd_union(bdd, bdd), do: bdd

  def bdd_union(bdd1, bdd2) do
    case {bdd1, bdd2} do
      {:bdd_top, _bdd} ->
        :bdd_top

      {_bdd, :bdd_top} ->
        :bdd_top

      {:bdd_bot, bdd} ->
        bdd

      {bdd, :bdd_bot} ->
        bdd

      _ ->
        case bdd_compare(bdd1, bdd2) do
          {:lt, {_, lit1, c1, u1, d1}, bdd2} ->
            bdd_node_new(lit1, bdd_remove(c1, bdd2), bdd_union(u1, bdd2), bdd_remove(d1, bdd2))

          {:gt, bdd1, {_, lit2, c2, u2, d2}} ->
            bdd_node_new(lit2, bdd_remove(c2, bdd1), bdd_union(bdd1, u2), bdd_remove(d2, bdd1))

          {:eq, {_, lit, c1, u1, d1}, {_, _, c2, u2, d2}} ->
            bdd_node_new(lit, bdd_union(c1, c2), bdd_union(u1, u2), bdd_union(d1, d2))

          {:eq, {_, lit, _, u1, d1}, _} ->
            bdd_node_new(lit, :bdd_top, u1, d1)

          {:eq, _, {_, lit, _, u2, d2}} ->
            bdd_node_new(lit, :bdd_top, u2, d2)

          {:eq, _, _} ->
            bdd1
        end
        |> case do
          {_, _, bdd, u, bdd} -> bdd_union(bdd, u)
          other -> other
        end
    end
  end

  # When doing BDD1 v BDD2, BDD2 is likely stored as a lazy union.
  # However, if BDD2 appears in the constrained or dual nodes of BDD1,
  # we want to remove them, to avoid carrying unnecessary information.
  # This function does precisely so.
  defp bdd_remove(_bdd, :bdd_top), do: :bdd_bot
  defp bdd_remove(bdd, :bdd_bot), do: bdd
  defp bdd_remove(bdd, bdd_leaf(_, _) = leaf), do: bdd_remove_leaf(bdd, leaf)
  defp bdd_remove(bdd1, bdd2), do: bdd_remove_bdd(bdd1, bdd2)

  # (a and C) or U or (not a and D) or a
  #
  # is equivalent to:
  #
  # U or a or D
  #
  # Because:
  # (a and C) or a => a
  # (not a and D) or a => a or D
  defp bdd_remove_leaf({_, leaf, _c, u, d}, leaf), do: leaf |> bdd_union(u) |> bdd_union(d)
  defp bdd_remove_leaf(leaf, leaf), do: :bdd_bot
  defp bdd_remove_leaf(bdd, _), do: bdd

  defp bdd_remove_bdd(bdd, bdd), do: :bdd_bot

  defp bdd_remove_bdd({_, lit1, c1, u1, d1} = bdd1, {_, lit2, c2, u2, d2} = bdd2) do
    cond do
      lit1 < lit2 ->
        bdd_node_new(
          lit1,
          bdd_remove_bdd(c1, bdd2),
          bdd_remove_bdd(u1, bdd2),
          bdd_remove_bdd(d1, bdd2)
        )

      lit1 > lit2 ->
        bdd_remove(bdd1, u2)

      true ->
        bdd_node_new(
          lit1,
          bdd_remove(bdd_remove(c1, c2), u2),
          u1,
          bdd_remove(bdd_remove(d1, d2), u2)
        )
    end
  end

  # A leaf is a node with a single constrained branch, so it can only be
  # removed if it is the head literal of an always constrained node or if
  # it appears in the union of a node with a smaller literal.
  defp bdd_remove_bdd(bdd_leaf(_, _) = leaf, {_, lit, c, u, _d}) do
    cond do
      leaf > lit -> bdd_remove(leaf, u)
      leaf == lit and c == :bdd_top -> :bdd_bot
      true -> leaf
    end
  end

  defp bdd_remove_bdd(bdd, _), do: bdd

  def bdd_difference(bdd, bdd), do: :bdd_bot

  def bdd_difference(bdd1, bdd2) do
    case {bdd1, bdd2} do
      {_bdd, :bdd_top} ->
        :bdd_bot

      {:bdd_bot, _bdd} ->
        :bdd_bot

      {bdd, :bdd_bot} ->
        bdd

      {:bdd_top, bdd} ->
        bdd_negation(bdd)

      _ ->
        case bdd_compare(bdd1, bdd2) do
          {:lt, {_, lit1, c1, u1, d1}, bdd2} ->
            bdd_node_new(
              lit1,
              bdd_difference(c1, bdd2),
              bdd_difference(u1, bdd2),
              bdd_difference(d1, bdd2)
            )

          {:gt, bdd1, {_, lit2, c2, u2, d2}} ->
            # The proper formula is:
            #
            #     b1 and not (c2 or u2) : bdd_bot : b1 and not (d2 or u2)
            #
            # Both extremes have (b1 and not u2), so we compute it once.
            bdd1_minus_u2 = bdd_difference(bdd1, u2)

            bdd_node_new(
              lit2,
              bdd_difference(bdd1_minus_u2, c2),
              :bdd_bot,
              bdd_difference(bdd1_minus_u2, d2)
            )

          {:eq, {_, lit, c1, u1, d1}, {_, _, c2, u2, d2}} ->
            # The formula is:
            # {a1, (C1 or U1) and not (C2 or U2), :bdd_bot, (D1 or U1) and not (D2 or U2)} when a1 == a2
            #
            # Constrained: (C1 and not C2 and not U2) or (U1 and not C2 and not U2)
            # Dual: (D1 and not D2 and not U2) or (U1 and not D2 and not U2)
            #
            # We can optimize the cases below.
            if u1 == :bdd_bot or u1 == u2 do
              # Constrained = (C1 and not C2 and not U2)
              # Dual = (D1 and not D2 and not U2)
              # Hence:

              bdd_node_new(
                lit,
                bdd_difference_union(c1, c2, u2),
                :bdd_bot,
                bdd_difference_union(d1, d2, u2)
              )
            else
              c =
                if c2 == :bdd_top,
                  do: :bdd_bot,
                  else: bdd_difference(bdd_union(c1, u1), bdd_union(c2, u2))

              d =
                if d2 == :bdd_top,
                  do: :bdd_bot,
                  else: bdd_difference(bdd_union(d1, u1), bdd_union(d2, u2))

              bdd_node_new(lit, c, :bdd_bot, d)
            end

          {:eq, _, {_, lit, c2, u2, _d2}} ->
            bdd_node_new(lit, bdd_negation_union(c2, u2), :bdd_bot, :bdd_bot)

          {:eq, {_, lit, _c1, u1, d1}, _} ->
            bdd_node_new(lit, :bdd_bot, :bdd_bot, bdd_union(d1, u1))

          {:eq, _, _} ->
            :bdd_bot
        end
        |> case do
          {_, _, bdd, u, bdd} -> bdd_union(bdd, u)
          other -> other
        end
    end
  end

  # Version of i \ (u1 v u2) that only computes the union if i is not bottom
  defp bdd_difference_union(:bdd_bot, _u1, _u2),
    do: :bdd_bot

  defp bdd_difference_union(i, u1, u2),
    do: bdd_difference(i, bdd_union(u1, u2))

  # We avoid bdd_negation(bdd_union(u1, u2)) because the negation
  # would spread the unions across constrained and dual parts anyway.
  defp bdd_negation_union(u1, u2) do
    bdd_intersection(bdd_negation(u1), bdd_negation(u2))
  end

  ## Optimize differences

  defp bdd_difference(bdd_leaf(_, _) = a1, bdd_leaf(_, _) = a2, leaf_compare) do
    case leaf_compare.(a1, a2, :none) do
      :disjoint -> a1
      :subtype -> :bdd_bot
      {:one_key_difference, a_diff, _} -> a_diff
      :none -> bdd_difference(a1, a2)
    end
  end

  # We have two formulas for differences.
  #
  # ## When D1 = bottom
  #
  #     (((a_diff and not D2) or (a_int and not C2)) and C1 and not U2) or (U1 and not B2)
  #
  # If disjoint, a_diff is a1 and a_int is none:
  #
  #     (a1 and C1 and not D2 and not U2) or (U1 and not B2)
  #
  # If subtype, a_diff is none and a_int is a1:
  #
  #     (a1 and C1 and not C2 and not U2) or (U1 and not B2)
  #
  # In the snippet below we also enforce that C1 is top for simplicity.
  #
  # ## When C2 = top
  #
  #     ((a_diff and C1) or (U1 and not a2) or (not a_union and D1)) and not U2 and not D2
  #
  # If disjoint, a_diff is a1 and a_union is a1 or a2:
  #
  #     ((a1 and C1) or (U1 and not a2) or (not a1 and D1 and not a2)) and not U2 and not D2
  #
  # If subtype, a_diff is none and a_union is a2:
  #
  #     ((U1 and not a2) or (D1 and not a2)) and not U2 and not D2
  #
  defp bdd_difference(bdd_leaf(_, _) = a1, {_, a2, c2, u2, d2} = bdd2, leaf_compare) do
    type = if c2 == :bdd_top, do: :none, else: :intersection

    case leaf_compare.(a1, a2, type) do
      :disjoint ->
        a1
        |> bdd_difference(d2, leaf_compare)
        |> bdd_difference(u2, leaf_compare)

      :subtype ->
        a1
        |> bdd_difference(c2, leaf_compare)
        |> bdd_difference(u2, leaf_compare)

      {:one_key_difference, a_diff, a_int} ->
        bdd_union(
          a_diff |> bdd_difference(d2, leaf_compare) |> bdd_difference(u2, leaf_compare),
          a_int |> bdd_difference(c2, leaf_compare) |> bdd_difference(u2, leaf_compare)
        )

      :none ->
        bdd_difference(a1, bdd2)
    end
  end

  defp bdd_difference({_, a1, c1, u1, d1} = bdd1, bdd_leaf(_, _) = a2, leaf_compare) do
    type = if d1 == :bdd_bot, do: :none, else: :union

    case leaf_compare.(a1, a2, type) do
      :disjoint ->
        bdd_difference(u1, a2, leaf_compare)
        |> bdd_union(bdd_difference(bdd_node_new(a1, c1, :bdd_bot, d1), a2))

      :subtype ->
        bdd_union(
          bdd_difference(u1, a2, leaf_compare),
          bdd_difference(d1, a2, leaf_compare)
        )

      {:one_key_difference, a_diff, a_union} ->
        bdd_intersection(a_diff, c1)
        |> bdd_union(bdd_difference(u1, a2, leaf_compare))
        |> bdd_union(bdd_difference(d1, a_union, leaf_compare))

      :none ->
        bdd_difference(bdd1, a2)
    end
  end

  defp bdd_difference(bdd1, bdd2, _leaf_compare),
    do: bdd_difference(bdd1, bdd2)

  def bdd_intersection(bdd, bdd), do: bdd

  def bdd_intersection(bdd1, bdd2) do
    case {bdd1, bdd2} do
      {:bdd_top, bdd} ->
        bdd

      {bdd, :bdd_top} ->
        bdd

      {:bdd_bot, _bdd} ->
        :bdd_bot

      {_, :bdd_bot} ->
        :bdd_bot

      _ ->
        case bdd_compare(bdd1, bdd2) do
          {:lt, {_, lit1, c1, u1, d1}, bdd2} ->
            bdd_node_new(
              lit1,
              bdd_intersection(c1, bdd2),
              bdd_intersection(u1, bdd2),
              bdd_intersection(d1, bdd2)
            )

          {:gt, bdd1, {_, lit2, c2, u2, d2}} ->
            bdd_node_new(
              lit2,
              bdd_intersection(bdd1, c2),
              bdd_intersection(bdd1, u2),
              bdd_intersection(bdd1, d2)
            )

          # Notice that (a, c1, u1, d1) and (a, c2, u2, d2) is described as:
          #
          #     {a, (C1 or U1) and (C2 or U2), :bdd_bot, (D1 or U1) and (D2 or U2)}
          #
          # When both union branches are equal, keep the common union and apply
          # absorption to the constrained and dual branches.
          {:eq, {_, lit, c1, u, d1}, {_, _, c2, u, d2}} ->
            bdd_node_new(lit, bdd_intersection(c1, c2), u, bdd_intersection(d1, d2))

          {:eq, {_, lit, c1, u1, d1}, {_, _, c2, u2, d2}} ->
            # The intersection can be factored as:
            #
            #     {a,
            #      (C1 and (C2 or U2)) or (U1 and C2),
            #      U1 and U2,
            #      (D1 and (D2 or U2)) or (U1 and D2)}
            #
            # This form preserves U1 and U2 in a common union branch. It is
            # beneficial when C1-C2 or D1-D2 start with the same literal, as
            # at least one pair of equal-head BDDs can be combined immediately.
            #
            # Doing this allows us to optimize open_api_spex compilation,
            # version 3.22.2 (f2c71bf320045b76c4bc2ea9a7a056c8d9092197).
            #
            # Otherwise keep the union branch empty: duplicating U1 and U2 is
            # cheaper than carrying a shared union through subsequent
            # equal-head intersections, where it can grow exponentially.
            if same_lit?(c1, c2) or same_lit?(d1, d2) do
              bdd_node_new(
                lit,
                bdd_intersection_eq(c1, c2, u1, u2),
                bdd_intersection(u1, u2),
                bdd_intersection_eq(d1, d2, u1, u2)
              )
            else
              bdd_node_new(
                lit,
                bdd_intersection(bdd_union(c1, u1), bdd_union(c2, u2)),
                :bdd_bot,
                bdd_intersection(bdd_union(d1, u1), bdd_union(d2, u2))
              )
            end

          {:eq, {_, lit, c1, u1, _}, _} ->
            bdd_node_new(lit, bdd_union(c1, u1), :bdd_bot, :bdd_bot)

          {:eq, _, {_, lit, c2, u2, _}} ->
            bdd_node_new(lit, bdd_union(c2, u2), :bdd_bot, :bdd_bot)

          {:eq, bdd, _} ->
            bdd
        end
        |> case do
          {_, _, bdd, u, bdd} -> bdd_union(bdd, u)
          other -> other
        end
    end
  end

  defp same_lit?({_, lit, _, _, _}, {_, lit, _, _, _}), do: true
  defp same_lit?(_, _), do: false

  defp bdd_intersection_eq(cd1, cd2, u1, u2) do
    case bdd_intersection(cd1, cd2) do
      :bdd_top ->
        :bdd_top

      cd ->
        bdd_union(cd, bdd_union(bdd_intersection(cd1, u2), bdd_intersection(u1, cd2)))
    end
  end

  # Intersects a BDD with an open leaf by pushing the leaf down the BDD,
  # where closed literals which are subtypes of the open leaf are kept as
  # is, instead of nesting the leaf under them. `subtype?` receives the
  # contents of the closed literal and of the open leaf.
  #
  # Since literals are never changed, nodes are only rebuilt if any of their
  # branches changed, and literals are kept shared with other types (such as
  # the domain of the functions a variable is given to), which allows their
  # intersections to be computed cheaply later on. Computing new literals,
  # on the other hand, has proven to be expensive (see #15285).
  #
  # Closed literals come before open ones, so pushing an open leaf below
  # closed literals keeps the BDD ordered. Once we find a literal that is
  # not closed, we fall back to bdd_intersection/2.
  defp bdd_open_leaf_intersection(:bdd_bot, _leaf, _subtype?), do: :bdd_bot
  defp bdd_open_leaf_intersection(:bdd_top, leaf, _subtype?), do: leaf

  defp bdd_open_leaf_intersection(
         bdd_leaf(:closed, closed) = lit,
         bdd_leaf(:open, open) = leaf,
         subtype?
       ) do
    if subtype?.(closed, open), do: lit, else: bdd_intersection(lit, leaf)
  end

  # {lit, c, u, d} = (lit and c) or u or (not lit and d)
  #
  # If the literal is a subtype of the leaf, (lit and c and leaf)
  # is the same as (lit and c), so the leaf is not pushed into c.
  defp bdd_open_leaf_intersection(
         {_, bdd_leaf(:closed, closed) = lit, c, u, d} = bdd,
         bdd_leaf(:open, open) = leaf,
         subtype?
       ) do
    new_c =
      if subtype?.(closed, open),
        do: c,
        else: bdd_open_leaf_intersection(c, leaf, subtype?)

    new_u = bdd_open_leaf_intersection(u, leaf, subtype?)
    new_d = bdd_open_leaf_intersection(d, leaf, subtype?)

    if new_c == c and new_u == u and new_d == d,
      do: bdd,
      else: bdd_node_new(lit, new_c, new_u, new_d)
  end

  defp bdd_open_leaf_intersection(bdd, leaf, _subtype?), do: bdd_intersection(bdd, leaf)

  # Intersects a BDD with a closed leaf (or any list leaf) by pushing the
  # leaf down the BDD and intersecting it eagerly with the literals it meets.
  # Unlike open leaves, closed leaves are often disjoint from most literals
  # (for example, a struct against open maps requiring keys the struct does
  # not have), so the eager intersection prunes those branches instead of
  # carrying all literals around in later operations.
  #
  # Take B = {a, C, U, D} = (a and C) or U or (not a and D), then:
  #
  #     B and leaf = (a and leaf and C) or (U and leaf) or ((D and leaf) and not a)
  #
  # When C = :bdd_top, (a and leaf and C) is (a and leaf), which
  # `intersection` computes eagerly. When C = :bdd_bot, it is empty.
  # Otherwise, we fall back to bdd_intersection/2.
  #
  # `intersection` is the optimized intersection of the given kind, so it
  # checks for recursive types when intersecting leaves. Since eager
  # intersections compute new literals, which are not shared with other
  # types (see bdd_open_leaf_intersection/3), we fall back to
  # bdd_intersection/2 whenever the leaf is the literal itself.
  defp bdd_closed_leaf_intersection(bdd_leaf(_, _) = lit, leaf, intersection),
    do: intersection.(lit, leaf)

  defp bdd_closed_leaf_intersection({_, leaf, _, _, _} = bdd, leaf, _intersection),
    do: bdd_intersection(bdd, leaf)

  defp bdd_closed_leaf_intersection({_, a, c, u, d}, leaf, intersection)
       when c in [:bdd_top, :bdd_bot] do
    result = bdd_closed_leaf_intersection(u, leaf, intersection)

    result =
      if c == :bdd_top,
        do: bdd_union(intersection.(a, leaf), result),
        else: result

    if d == :bdd_bot do
      result
    else
      d
      |> bdd_closed_leaf_intersection(leaf, intersection)
      |> bdd_difference(a)
      |> bdd_union(result)
    end
  end

  defp bdd_closed_leaf_intersection(bdd, leaf, _intersection), do: bdd_intersection(bdd, leaf)

  # Unions a leaf into a BDD which is a union of leaves, such as `a or b or c`,
  # by walking down the union. `union` receives each literal and the leaf and
  # returns the literal if the leaf is a subtype of it (so the union is kept as is),
  # the leaf if the literal is a subtype of the leaf (so the literal is removed),
  # or nil. Nodes are only rebuilt if their union changed.
  defp bdd_union_leaf({_, lit, :bdd_top, u, :bdd_bot} = bdd, leaf, union) do
    case union.(lit, leaf) do
      nil ->
        case bdd_union_leaf(u, leaf, union) do
          ^u -> bdd
          new_u when lit < leaf -> bdd_node_new(lit, :bdd_top, new_u, :bdd_bot)
          new_u -> bdd_union(lit, new_u)
        end

      ^lit ->
        bdd

      ^leaf ->
        bdd_union_leaf(u, leaf, union)
    end
  end

  defp bdd_union_leaf(bdd_leaf(_, _) = lit, leaf, union),
    do: union.(lit, leaf) || bdd_union(lit, leaf)

  defp bdd_union_leaf(bdd, leaf, _union), do: bdd_union(bdd, leaf)

  # {lit, c, u, d} = (lit and c) or u or (not lit and d),
  # so its negation is ((lit and not c) or (not lit and not d)) and not u.
  def bdd_negation(:bdd_top), do: :bdd_bot
  def bdd_negation(:bdd_bot), do: :bdd_top
  def bdd_negation(bdd_leaf(_, _) = pair), do: bdd_node_new(pair, :bdd_bot, :bdd_bot, :bdd_top)

  def bdd_negation({_, lit, c, u, d}) do
    inner =
      bdd_node_new(lit, bdd_negation(c), :bdd_bot, bdd_negation(d))

    case bdd_intersection(inner, bdd_negation(u)) do
      # Full simplification necessary for e.g. formatter.ex compilation
      {_, _lit, c, u, c} -> bdd_union(u, c)
      x -> x
    end
  end

  def bdd_to_dnf(bdd), do: bdd_to_dnf([], [], [], bdd)

  defp bdd_to_dnf(acc, _pos, _neg, :bdd_bot), do: acc
  defp bdd_to_dnf(acc, pos, neg, :bdd_top), do: [{pos, neg} | acc]

  defp bdd_to_dnf(acc, pos, neg, bdd_leaf(_, _) = lit) do
    [{[lit | pos], neg} | acc]
  end

  # Lazy node: {lit, C, U, D}  ≡  (lit ∧ C) ∪ U ∪ (¬lit ∧ D)
  defp bdd_to_dnf(acc, pos, neg, {_, lit, c, u, d}) do
    # U is a bdd in itself, we accumulate its lines first
    bdd_to_dnf(acc, pos, neg, u)
    # C-part
    |> bdd_to_dnf([lit | pos], neg, c)
    # D-part
    |> bdd_to_dnf(pos, [lit | neg], d)
  end

  defp bdd_compare(bdd1, bdd2) do
    case {bdd_head(bdd1), bdd_head(bdd2)} do
      {lit1, lit2} when lit1 < lit2 -> {:lt, bdd_expand(bdd1), bdd2}
      {lit1, lit2} when lit1 > lit2 -> {:gt, bdd1, bdd_expand(bdd2)}
      _ -> {:eq, bdd1, bdd2}
    end
  end

  defp bdd_reduce(bdd, acc, fun) do
    case bdd do
      :bdd_bot ->
        acc

      :bdd_top ->
        acc

      bdd_leaf(_, _) = leaf ->
        fun.(leaf, acc)

      {_, leaf, left, union, right} ->
        acc = fun.(leaf, acc)
        acc = bdd_reduce(left, acc, fun)
        acc = bdd_reduce(union, acc, fun)
        acc = bdd_reduce(right, acc, fun)
        acc
    end
  end

  @compile {:inline, bdd_expand: 1, bdd_head: 1}
  defp bdd_expand(bdd_leaf(_, _) = pair), do: bdd_node_new(pair, :bdd_top, :bdd_bot, :bdd_bot)
  defp bdd_expand(bdd), do: bdd

  defp bdd_head({_, lit, _, _, _}), do: lit
  defp bdd_head(pair), do: pair

  ## Map helpers

  defp symmetrical_merge(left, right, fun), do: :maps.merge_with(fun, left, right)

  defp symmetrical_intersection(left, right, fun) do
    :maps.filter(
      fn _key, value -> value not in @empty_intersection end,
      :maps.intersect_with(fun, left, right)
    )
  end

  defp non_disjoint_intersection?(left, right),
    do: memo_drop(non_disjoint_intersection?(left, right, @empty_memo))

  defp non_disjoint_intersection?(left, right, memo) do
    # Erlang maps:intersect_with/3 has to preserve the order in combiner.
    # We don't care about the order, so we have a faster implementation.
    if map_size(left) > map_size(right) do
      iterator_non_disjoint_intersection?(:maps.next(:maps.iterator(right)), left, memo)
    else
      iterator_non_disjoint_intersection?(:maps.next(:maps.iterator(left)), right, memo)
    end
  end

  # Maps, tuples, and lists are checked lazily, see bdd_disjoint?/4.
  defp iterator_non_disjoint_intersection?({key, v1, iterator}, map, memo)
       when key in [:map, :tuple, :list] do
    case map do
      %{^key => v2} ->
        bdd_disjoint?(key, v1, v2, memo)
        |> memo_not()
        |> memo_or(&iterator_non_disjoint_intersection?(:maps.next(iterator), map, &1))

      %{} ->
        iterator_non_disjoint_intersection?(:maps.next(iterator), map, memo)
    end
  end

  defp iterator_non_disjoint_intersection?({key, v1, iterator}, map, memo) do
    with %{^key => v2} <- map,
         value when value not in @empty_intersection <- bare_intersection(key, v1, v2),
         {false, memo} <- empty_key?(key, value, memo) do
      {true, memo}
    else
      {true, memo} -> iterator_non_disjoint_intersection?(:maps.next(iterator), map, memo)
      _ -> iterator_non_disjoint_intersection?(:maps.next(iterator), map, memo)
    end
  end

  defp iterator_non_disjoint_intersection?(:none, _map, memo), do: {false, memo}

  # Checks if the intersection of two BDDs of the given kind is empty
  # without computing it. We walk the lines of the first BDD, accumulating
  # its positives and negatives, and then check the lines of the second BDD
  # starting from them, stopping as soon as a non-empty line is found.
  defp bdd_disjoint?(_kind, :bdd_bot, _bdd2, memo), do: {true, memo}
  defp bdd_disjoint?(_kind, _bdd1, :bdd_bot, memo), do: {true, memo}
  defp bdd_disjoint?(kind, bdd, bdd, memo), do: empty_key?(kind, bdd, memo)

  defp bdd_disjoint?(kind, bdd1, bdd2, memo) do
    memo_check([{:disjoint, kind}, bdd1 | bdd2], memo, fn memo ->
      bdd_lines_empty?(kind, bdd_line_top(kind), [], bdd1, bdd2, memo)
    end)
  end

  # Checks if all lines of a BDD of the given kind are empty, stopping as
  # soon as it finds a non-empty one, where `memo` tracks recursive types.
  defp bdd_empty?(kind, bdd, memo) do
    memo_check(empty_bdd_seen_key(kind, bdd), memo, fn memo ->
      bdd_lines_empty?(kind, bdd_line_top(kind), [], bdd, :bdd_top, memo)
    end)
  end

  # Walks the lines of the BDD starting from the given positive and negatives.
  # Positive literals are intersected as we traverse the BDD, so we can discard
  # whole subtrees as soon as their positives are disjoint. Once a line reaches
  # the top, it continues into `next`, which allows us to check the lines of
  # the intersection of two BDDs without computing it.
  defp bdd_lines_empty?(_kind, _pos, _negs, :bdd_bot, _next, memo), do: {true, memo}

  defp bdd_lines_empty?(kind, pos, negs, :bdd_top, :bdd_top, memo),
    do: bdd_line_empty?(kind, pos, negs, memo)

  defp bdd_lines_empty?(kind, pos, negs, :bdd_top, next, memo),
    do: bdd_lines_empty?(kind, pos, negs, next, :bdd_top, memo)

  defp bdd_lines_empty?(kind, pos, negs, bdd_leaf(_, _) = lit, next, memo) do
    case bdd_line_intersection(kind, pos, lit, memo) do
      :empty -> {true, memo}
      pos -> bdd_lines_empty?(kind, pos, negs, :bdd_top, next, memo)
    end
  end

  defp bdd_lines_empty?(kind, pos, negs, {_, lit, c, u, d}, next, memo) do
    bdd_lines_empty?(kind, pos, [lit | negs], d, next, memo)
    |> memo_and(fn memo ->
      case bdd_line_intersection(kind, pos, lit, memo) do
        :empty -> {true, memo}
        pos -> bdd_lines_empty?(kind, pos, negs, c, next, memo)
      end
    end)
    |> memo_and(&bdd_lines_empty?(kind, pos, negs, u, next, &1))
  end

  # Converts a BDD of the given kind to DNF lines with the intersection of
  # their positive literals, discarding whole subtrees as soon as their
  # positives are disjoint. The memo is only read, see map_literal_intersection/6.
  defp bdd_lines_to_dnf(_kind, acc, _pos, _negs, :bdd_bot, _memo), do: acc

  defp bdd_lines_to_dnf(_kind, acc, {tag, args}, negs, :bdd_top, _memo),
    do: [{tag, args, negs} | acc]

  defp bdd_lines_to_dnf(kind, acc, pos, negs, bdd_leaf(_, _) = lit, memo) do
    case bdd_line_intersection(kind, pos, lit, memo) do
      :empty -> acc
      {tag, args} -> [{tag, args, negs} | acc]
    end
  end

  defp bdd_lines_to_dnf(kind, acc, pos, negs, {_, lit, c, u, d}, memo) do
    acc = bdd_lines_to_dnf(kind, acc, pos, negs, u, memo)

    acc =
      case bdd_line_intersection(kind, pos, lit, memo) do
        :empty -> acc
        pos -> bdd_lines_to_dnf(kind, acc, pos, negs, c, memo)
      end

    bdd_lines_to_dnf(kind, acc, pos, [lit | negs], d, memo)
  end

  defp bdd_line_empty?(:map, {tag, fields}, negs, memo),
    do: map_line_empty?(tag, fields, negs, memo)

  defp bdd_line_empty?(:tuple, {tag, elements}, negs, memo),
    do: tuple_line_empty?(tag, elements, negs, memo)

  defp bdd_line_empty?(:list, {tag, elements}, negs, memo),
    do: tuple_line_empty?(tag, elements, negs, memo)

  defp bdd_line_top(:map), do: {:open, []}
  defp bdd_line_top(:tuple), do: {:open, []}
  defp bdd_line_top(:list), do: {:closed, [:term, :term]}

  # The line intersections only read the memo, see map_literal_intersection/6.
  defp bdd_line_intersection(:map, pos, lit, memo), do: map_line_intersection(pos, lit, memo)
  defp bdd_line_intersection(:tuple, pos, lit, memo), do: tuple_line_intersection(pos, lit, memo)
  defp bdd_line_intersection(:list, pos, lit, memo), do: tuple_line_intersection(pos, lit, memo)

  # Checks if two static types are disjoint during emptiness checks.
  # Recursive and gradual types fall back to checking the intersection.
  defp disjoint_seen?(left, right, memo)
       when is_map(left) and is_map(right) and
              not is_map_key(left, :dynamic) and not is_map_key(right, :dynamic) do
    memo_not(non_disjoint_intersection?(left, right, memo))
  end

  defp disjoint_seen?(left, right, memo), do: empty_seen?(bare_intersection(left, right), memo)

  defp non_empty_map_or([head | tail], fun) do
    Enum.reduce(tail, fun.(head), &{:or, [], [&2, fun.(&1)]})
  end

  ## Optimizations

  # Unlike the bare operations, the optimized operations recurse into tuple
  # elements, map field values and list heads/tails. On recursive types this
  # recursion may revisit the same pair of BDDs over and over, never reaching
  # a base case. To guarantee termination we thread a `seen` set through the
  # optimized operations, keyed by the operation and the two BDDs being
  # combined. When a pair is revisited, we fall back to the bare operation on
  # that pair, which is exact and does not recurse into components.
  #
  # The `seen` set must not be reused across entry points: every public
  # opt_* call starts with a fresh one. It is also only used to detect recursion
  # across depth, never breadth.
  defp opt_bdd_seen(seen, operation, bdd1, bdd2) do
    key = {operation, bdd1, bdd2}

    case seen do
      %{^key => _} -> :seen
      %{} -> {:ok, Map.put(seen, key, true)}
    end
  end

  @doc """
  Computes the union of two descrs using optimized composite operations.
  """
  def opt_union(left, right),
    do: opt_union(left, right, %{}) |> simplify_polymorphic()

  defp opt_union(:term, _other, _seen), do: :term
  defp opt_union(_other, :term, _seen), do: :term
  defp opt_union(none, other, _seen) when none == @none, do: other
  defp opt_union(other, none, _seen) when none == @none, do: other

  defp opt_union(left, right, seen) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      polymorphic_operation(left, right, &opt_union(&1, &2, seen))
    else
      {left, right} = align_gradual(left, right)
      opt_union_static(left, right, seen)
    end
  end

  @compile {:inline, opt_union_static: 3}
  defp opt_union_static(left, right, seen) do
    symmetrical_merge(left, right, &opt_union(&1, &2, &3, seen))
  end

  defp opt_union(:atom, v1, v2, _seen), do: atom_union(v1, v2)
  defp opt_union(:bitmap, v1, v2, _seen), do: v1 ||| v2

  defp opt_union(:dynamic, v1, v2, seen),
    do: dynamic_union(v1, v2, &opt_union(&1, &2, &3, seen))

  defp opt_union(:list, v1, v2, seen), do: opt_list_union(v1, v2, seen)
  defp opt_union(:map, v1, v2, seen), do: opt_map_union(v1, v2, seen)
  defp opt_union(:tuple, v1, v2, _seen), do: opt_tuple_union(v1, v2)
  defp opt_union(:fun, v1, v2, _seen), do: fun_union(v1, v2)

  @doc """
  Computes the intersection of two descrs using optimized composite operations.
  """
  def opt_intersection(left, right),
    do: opt_intersection(left, right, %{}) |> simplify_polymorphic()

  defp opt_intersection(:term, other, _seen), do: other
  defp opt_intersection(other, :term, _seen), do: other

  defp opt_intersection(left, right, seen) do
    left = unfold(left)
    right = unfold(right)

    if is_polymorphic(left) or is_polymorphic(right) do
      polymorphic_operation(left, right, &opt_intersection(&1, &2, seen))
    else
      {left, right} = align_gradual(left, right)
      opt_intersection_static(left, right, seen)
    end
  end

  @compile {:inline, opt_intersection_static: 3}
  defp opt_intersection_static(left, right, seen) do
    symmetrical_intersection(left, right, &opt_intersection(&1, &2, &3, seen))
  end

  defp opt_intersection(:atom, v1, v2, _seen), do: atom_intersection(v1, v2)
  defp opt_intersection(:bitmap, v1, v2, _seen), do: v1 &&& v2
  defp opt_intersection(:list, v1, v2, seen), do: opt_list_intersection(v1, v2, seen)
  defp opt_intersection(:map, v1, v2, seen), do: opt_map_intersection(v1, v2, seen)
  defp opt_intersection(:tuple, v1, v2, seen), do: opt_tuple_intersection(v1, v2, seen)
  defp opt_intersection(:fun, v1, v2, _seen), do: fun_intersection(v1, v2)

  defp opt_intersection(:dynamic, v1, v2, seen) do
    descr = dynamic_intersection(v1, v2, &opt_intersection(&1, &2, &3, seen))
    if descr == @none, do: 0, else: descr
  end

  @doc """
  Computes the difference of two descrs using optimized composite operations.
  """
  def opt_difference(left, right),
    do: opt_difference(left, right, %{}) |> simplify_polymorphic()

  defp opt_difference(_left, :term, _seen), do: @none
  defp opt_difference(left, none, _seen) when none == @none, do: left

  defp opt_difference(left, right, seen) do
    left = if left == :term, do: :term, else: unfold(left)
    right = unfold(right)

    cond do
      is_polymorphic(left) or is_polymorphic(right) ->
        polymorphic_operation(left, right, &opt_difference(&1, &2, seen))

      gradual?(left) or gradual?(right) ->
        opt_difference_gradual(left, right, seen)

      true ->
        opt_difference_static(left, right, seen)
    end
  end

  defp opt_difference_gradual(left, right, seen) do
    {left_dynamic, left_static} = pop_dynamic(left)
    {right_dynamic, right_static} = pop_dynamic(right)
    dynamic_part = opt_difference_static(left_dynamic, right_static, seen)

    opt_difference_static(left_static, right_dynamic, seen)
    |> put_dynamic(dynamic_part)
  end

  @compile {:inline, opt_difference_static: 3}
  defp opt_difference_static(left, right, seen) do
    dynamic_difference(left, right, &opt_difference(&1, &2, &3, seen))
  end

  # Returning 0 from the callback is taken as none() for that subtype.
  defp opt_difference(:atom, v1, v2, _seen), do: atom_difference(v1, v2)
  defp opt_difference(:bitmap, v1, v2, _seen), do: v1 - (v1 &&& v2)
  defp opt_difference(:list, v1, v2, seen), do: opt_list_difference(v1, v2, seen)
  defp opt_difference(:map, v1, v2, seen), do: opt_map_difference(v1, v2, seen)
  defp opt_difference(:tuple, v1, v2, _seen), do: opt_tuple_difference(v1, v2)
  defp opt_difference(:fun, v1, v2, _seen), do: fun_difference(v1, v2)

  @doc """
  Compute the negation of a type.
  """
  def opt_negation(:term), do: none()

  def opt_negation(descr) do
    descr = unfold(descr)
    opt_difference(term(), descr)
  end

  defp opt_list_union(bdd1, bdd2, _seen) do
    case {homogeneous_list_leaf(bdd1), homogeneous_list_leaf(bdd2)} do
      {{:ok, head1, base1}, {:ok, head2, base2}} ->
        cond do
          subtype?(head1, head2) and subtype?(base1, base2) -> bdd2
          subtype?(head2, head1) and subtype?(base2, base1) -> bdd1
          head1 == head2 -> list_descr_bdd(head1, bare_union(base1, base2))
          true -> list_union(bdd1, bdd2)
        end

      _ ->
        list_union(bdd1, bdd2)
    end
  end

  defp opt_list_intersection(bdd1, bdd2, seen) do
    cond do
      bdd1 == bdd2 -> bdd1
      bdd1 == @non_empty_list_top -> bdd2
      bdd2 == @non_empty_list_top -> bdd1
      true -> opt_list_intersection_products(bdd1, bdd2, seen)
    end
  end

  defp opt_list_intersection_products(bdd1, bdd2, seen) do
    case {homogeneous_list_bdd(bdd1), homogeneous_list_bdd(bdd2)} do
      {{:ok, head1, base1}, {:ok, head2, base2}} ->
        cond do
          subtype?(head1, head2) and subtype?(base1, base2) ->
            bdd1

          subtype?(head2, head1) and subtype?(base2, base1) ->
            bdd2

          list_terminal_only?(base1) and list_terminal_only?(base2) ->
            # Recursive element types may lead back to the same pair of lists.
            case opt_bdd_seen(seen, :list_homogeneous_intersection, bdd1, bdd2) do
              :seen ->
                list_intersection(bdd1, bdd2)

              {:ok, seen} ->
                head = opt_intersection(head1, head2, seen)
                base = opt_intersection(base1, base2, seen)

                if empty?(head) or empty?(base),
                  do: :bdd_bot,
                  else: list_descr_bdd(head, base)
            end

          true ->
            opt_list_products_intersection(bdd1, bdd2, seen)
        end

      _ ->
        opt_list_products_intersection(bdd1, bdd2, seen)
    end
  end

  # A homogeneous list may be a BDD with a single line rather than a leaf,
  # so only leaves are intersected pairwise.
  defp opt_list_products_intersection(bdd_leaf(_, _) = bdd1, bdd_leaf(_, _) = bdd2, seen) do
    case opt_bdd_seen(seen, :list_intersection, bdd1, bdd2) do
      :seen -> bdd_intersection(bdd1, bdd2)
      {:ok, seen} -> opt_list_leaf_intersection(bdd1, bdd2, seen)
    end
  end

  defp opt_list_products_intersection(bdd1, bdd2, _seen),
    do: bdd_intersection(list_product_bdd(bdd1), list_product_bdd(bdd2))

  defp opt_list_leaf_intersection(bdd1, bdd2, seen) do
    case opt_tuple_leaf_intersection(bdd1, bdd2, seen) do
      bdd_leaf(:closed, [head, tail]) -> list_new(head, tail)
      :bdd_bot -> :bdd_bot
    end
  end

  defp list_terminal_only?(type),
    do: empty?(bare_intersection(type, %{list: @non_empty_list_top}))

  defp opt_list_difference(bdd, bdd, _seen), do: :bdd_bot

  defp opt_list_difference(@non_empty_list_top, bdd, _seen),
    do: bdd_negation(bdd)

  defp opt_list_difference(_bdd, @non_empty_list_top, _seen), do: :bdd_bot

  defp opt_list_difference(bdd1, bdd2, seen) do
    case {homogeneous_list_bdd(bdd1), homogeneous_list_bdd(bdd2)} do
      {{:ok, head1, base1}, {:ok, head2, base2}}
      when base1 != :term and base2 != :term ->
        if list_terminal_only?(base1) and list_terminal_only?(base2) and
             subtype?(head1, head2) do
          base = opt_difference(base1, base2, seen)

          if empty?(base), do: :bdd_bot, else: list_descr_bdd(head1, base)
        else
          opt_list_product_difference(bdd1, bdd2)
        end

      _ ->
        opt_list_product_difference(bdd1, bdd2)
    end
  end

  defp opt_list_product_difference(bdd1, bdd2) do
    bdd_difference(
      list_product_bdd(bdd1),
      list_product_bdd(bdd2),
      &opt_tuple_leaf_difference/3
    )
  end

  defp opt_map_union(bdd_leaf(:open, []) = leaf, _, _seen), do: leaf
  defp opt_map_union(_, bdd_leaf(:open, []) = leaf, _seen), do: leaf
  defp opt_map_union(bdd_leaf(_, _) = leaf, leaf, _seen), do: leaf

  # Leaves that one of the inputs already holds are returned as is,
  # which keeps them shared and does not compute their keys again.
  defp opt_map_union(bdd_leaf(tag1, fields1) = bdd1, bdd_leaf(tag2, fields2) = bdd2, seen) do
    case opt_bdd_seen(seen, :map_union, bdd1, bdd2) do
      :seen ->
        map_union(bdd1, bdd2)

      {:ok, seen} when is_atom(tag1) and is_atom(tag2) ->
        case opt_map_union_strategy(fields1, fields2, tag1, tag2, :all_equal, &field_subtype?/2) do
          {:one_key_difference, key, v1, v2} ->
            bdd_leaf_new(tag1, fields_store(key, field_opt_union(v1, v2, seen), fields1))

          :left_subtype_of_right ->
            bdd2

          :right_subtype_of_left ->
            bdd1

          :none ->
            bdd_union(bdd1, bdd2)
        end

      {:ok, _seen} ->
        bdd_union(bdd1, bdd2)
    end
  end

  defp opt_map_union(bdd_leaf(_, _) = leaf, {_, _, _, _, _} = bdd, _seen),
    do: bdd_union_leaf(bdd, leaf, &opt_map_union_leaf/2)

  defp opt_map_union({_, _, _, _, _} = bdd, bdd_leaf(_, _) = leaf, _seen),
    do: bdd_union_leaf(bdd, leaf, &opt_map_union_leaf/2)

  defp opt_map_union(bdd1, bdd2, _seen), do: map_union(bdd1, bdd2)

  # Returns the leaf which is a supertype of the other, if any (see bdd_union_leaf/3).
  # This matters for the domain of functions with many clauses, where a catch-all
  # clause makes the previous ones redundant. Fields are compared with the cheaper
  # field_term_subtype?/2.
  defp opt_map_union_leaf(bdd_leaf(tag1, fields1) = bdd1, bdd_leaf(tag2, fields2) = bdd2)
       when is_atom(tag1) and is_atom(tag2) do
    case opt_map_union_strategy(fields1, fields2, tag1, tag2, :all_equal, &field_term_subtype?/2) do
      {:one_key_difference, _key, v1, v2} ->
        cond do
          field_term_subtype?(v1, v2) -> bdd2
          field_term_subtype?(v2, v1) -> bdd1
          true -> nil
        end

      :left_subtype_of_right ->
        bdd2

      :right_subtype_of_left ->
        bdd1

      :none ->
        nil
    end
  end

  defp opt_map_union_leaf(_, _), do: nil

  defp opt_map_union_literal(:open, [], _, _), do: {:open, @fields_new}
  defp opt_map_union_literal(_, _, :open, []), do: {:open, @fields_new}

  defp opt_map_union_literal(tag1, pos1, tag2, pos2)
       when is_atom(tag1) and is_atom(tag2) do
    case opt_map_union_strategy(pos1, pos2, tag1, tag2, :all_equal, &field_subtype?/2) do
      {:one_key_difference, key, v1, v2} ->
        {tag1, fields_store(key, field_opt_union(v1, v2, %{}), pos1)}

      :left_subtype_of_right ->
        {tag2, pos2}

      :right_subtype_of_left ->
        {tag1, pos1}

      :none ->
        nil
    end
  end

  defp opt_map_union_literal(_, _, _, _), do: nil

  defp opt_map_union_strategy([{k1, _} | t1], [{k2, _} | _] = l2, tag1, tag2, status, subtype?)
       when k1 < k2 do
    # Left side has a key the right side does not have,
    # left can only be a subtype if the right side is open.
    case status do
      _ when tag2 != :open ->
        :none

      :all_equal ->
        opt_map_union_strategy(t1, l2, tag1, tag2, :left_subtype_of_right, subtype?)

      {:one_key_difference, _, p1, p2} ->
        if subtype?.(p1, p2),
          do: opt_map_union_strategy(t1, l2, tag1, tag2, :left_subtype_of_right, subtype?),
          else: :none

      :left_subtype_of_right ->
        opt_map_union_strategy(t1, l2, tag1, tag2, :left_subtype_of_right, subtype?)

      _ ->
        :none
    end
  end

  defp opt_map_union_strategy([{k1, _} | _] = l1, [{k2, _} | t2], tag1, tag2, status, subtype?)
       when k1 > k2 do
    # Right side has a key the left side does not have,
    # right can only be a subtype if the left side is open.
    case status do
      _ when tag1 != :open ->
        :none

      :all_equal ->
        opt_map_union_strategy(l1, t2, tag1, tag2, :right_subtype_of_left, subtype?)

      {:one_key_difference, _, p1, p2} ->
        if subtype?.(p2, p1),
          do: opt_map_union_strategy(l1, t2, tag1, tag2, :right_subtype_of_left, subtype?),
          else: :none

      :right_subtype_of_left ->
        opt_map_union_strategy(l1, t2, tag1, tag2, :right_subtype_of_left, subtype?)

      _ ->
        :none
    end
  end

  defp opt_map_union_strategy([{_, v} | t1], [{_, v} | t2], tag1, tag2, status, subtype?) do
    # Same key and same value, nothing changes
    opt_map_union_strategy(t1, t2, tag1, tag2, status, subtype?)
  end

  defp opt_map_union_strategy([{k1, v1} | t1], [{_, v2} | t2], tag1, tag2, status, subtype?) do
    # They have the same key but different values
    case status do
      :all_equal ->
        cond do
          # Don't do difference on struct keys
          k1 != :__struct__ and tag1 == tag2 ->
            opt_map_union_strategy(
              t1,
              t2,
              tag1,
              tag2,
              {:one_key_difference, k1, v1, v2},
              subtype?
            )

          subtype?.(v1, v2) ->
            opt_map_union_strategy(t1, t2, tag1, tag2, :left_subtype_of_right, subtype?)

          subtype?.(v2, v1) ->
            opt_map_union_strategy(t1, t2, tag1, tag2, :right_subtype_of_left, subtype?)

          true ->
            :none
        end

      :left_subtype_of_right ->
        if subtype?.(v1, v2),
          do: opt_map_union_strategy(t1, t2, tag1, tag2, status, subtype?),
          else: :none

      :right_subtype_of_left ->
        if subtype?.(v2, v1),
          do: opt_map_union_strategy(t1, t2, tag1, tag2, status, subtype?),
          else: :none

      {:one_key_difference, _key, p1, p2} ->
        cond do
          subtype?.(p1, p2) and subtype?.(v1, v2) ->
            opt_map_union_strategy(t1, t2, tag1, tag2, :left_subtype_of_right, subtype?)

          subtype?.(p2, p1) and subtype?.(v2, v1) ->
            opt_map_union_strategy(t1, t2, tag1, tag2, :right_subtype_of_left, subtype?)

          true ->
            :none
        end

      _ ->
        :none
    end
  end

  defp opt_map_union_strategy([], [], tag1, tag2, status, _subtype?) do
    case status do
      # Same fields, so the open map (if any) is the supertype
      :all_equal when tag1 == :open -> :right_subtype_of_left
      :all_equal -> :left_subtype_of_right
      :left_subtype_of_right when tag1 == :open and tag2 == :closed -> :none
      :right_subtype_of_left when tag1 == :closed and tag2 == :open -> :none
      _ -> status
    end
  end

  defp opt_map_union_strategy(l1, l2, tag1, tag2, status, subtype?) do
    lhs? = tag2 == :open and l2 == []
    rhs? = tag1 == :open and l1 == []

    case status do
      :all_equal when lhs? ->
        :left_subtype_of_right

      :all_equal when rhs? ->
        :right_subtype_of_left

      {:one_key_difference, _, p1, p2} ->
        cond do
          lhs? and subtype?.(p1, p2) -> :left_subtype_of_right
          rhs? and subtype?.(p2, p1) -> :right_subtype_of_left
          true -> :none
        end

      :left_subtype_of_right when lhs? ->
        :left_subtype_of_right

      :right_subtype_of_left when rhs? ->
        :right_subtype_of_left

      _ ->
        :none
    end
  end

  defp opt_map_intersection(bdd_leaf(:open, []), bdd, _seen), do: bdd
  defp opt_map_intersection(bdd, bdd_leaf(:open, []), _seen), do: bdd
  defp opt_map_intersection(bdd_leaf(_, _) = leaf, leaf, _seen), do: leaf

  defp opt_map_intersection(bdd_leaf(_, _) = bdd1, bdd_leaf(_, _) = bdd2, seen) do
    case opt_bdd_seen(seen, :map_intersection, bdd1, bdd2) do
      :seen -> map_intersection(bdd1, bdd2)
      {:ok, seen} -> opt_map_leaf_intersection(bdd1, bdd2, seen)
    end
  end

  # Open maps, such as the one from `map.foo`, are pushed down the BDD,
  # which often happens when a variable is refined by field accesses or
  # given to functions that pattern match on its fields.
  defp opt_map_intersection(bdd_leaf(:open, _) = leaf, {_, _, _, _, _} = bdd, _seen),
    do: bdd_open_leaf_intersection(bdd, leaf, &map_closed_subtype_of_open?/2)

  defp opt_map_intersection({_, _, _, _, _} = bdd, bdd_leaf(:open, _) = leaf, _seen),
    do: bdd_open_leaf_intersection(bdd, leaf, &map_closed_subtype_of_open?/2)

  # Closed maps, such as structs, are pushed down the BDD and intersected
  # eagerly, which discards the literals they are disjoint with.
  defp opt_map_intersection(bdd_leaf(:closed, _) = leaf, {_, _, _, _, _} = bdd, seen),
    do: bdd_closed_leaf_intersection(bdd, leaf, &opt_map_intersection(&1, &2, seen))

  defp opt_map_intersection({_, _, _, _, _} = bdd, bdd_leaf(:closed, _) = leaf, seen),
    do: bdd_closed_leaf_intersection(bdd, leaf, &opt_map_intersection(&1, &2, seen))

  defp opt_map_intersection(bdd1, bdd2, _seen), do: map_intersection(bdd1, bdd2)

  # Only the fields in the open map have to be checked.
  defp map_closed_subtype_of_open?([{k1, _} | t1], [{k2, _} | _] = l2) when k1 < k2,
    do: map_closed_subtype_of_open?(t1, l2)

  defp map_closed_subtype_of_open?([{k, f1} | t1], [{k, f2} | t2]),
    do: field_subtype?(f1, f2) and map_closed_subtype_of_open?(t1, t2)

  # The field is not in the closed map, so it must be optional in the open one
  defp map_closed_subtype_of_open?(l1, [{_, {_, optional?}} | t2]),
    do: optional? and map_closed_subtype_of_open?(l1, t2)

  defp map_closed_subtype_of_open?(_l1, []), do: true

  defp opt_map_leaf_intersection(bdd_leaf(tag1, fields1), bdd_leaf(tag2, fields2), seen) do
    try do
      {tag, fields} =
        map_literal_intersection(
          tag1,
          fields1,
          tag2,
          fields2,
          &opt_intersection(&1, &2, seen),
          @empty_memo
        )

      bdd_leaf_new(tag, fields)
    catch
      :empty -> :bdd_bot
    end
  end

  defp opt_map_difference(_, bdd_leaf(:open, []), _seen), do: :bdd_bot
  defp opt_map_difference(bdd_leaf(_, _) = leaf, leaf, _seen), do: :bdd_bot

  # When the right side is an open map with a single key, the difference
  # can be expressed as a single leaf by negating said key:
  #
  #     %{...} \ %{..., a: integer()} = %{..., a: if_set(not integer())}
  #
  # Any other leaf on the right side has no such representation.
  defp opt_map_difference(
         bdd_leaf(:open, []) = bdd1,
         bdd_leaf(:open, [{key, field2}]) = bdd2,
         seen
       ) do
    case opt_bdd_seen(seen, :map_difference, bdd1, bdd2) do
      :seen ->
        map_difference(bdd1, bdd2)

      {:ok, seen} ->
        field_diff = field_opt_difference(map_key_tag_to_field(:open), field2, seen)

        if field_empty?(field_diff),
          do: :bdd_bot,
          else: bdd_leaf_new(:open, [{key, field_diff}])
    end
  end

  defp opt_map_difference(bdd_leaf(:open, []), bdd2, _seen) when is_tuple(bdd2),
    do: bdd_negation(bdd2)

  defp opt_map_difference(bdd1, bdd2, seen) do
    case opt_bdd_seen(seen, :map_difference, bdd1, bdd2) do
      :seen -> map_difference(bdd1, bdd2)
      {:ok, seen} -> bdd_difference(bdd1, bdd2, &opt_map_leaf_difference(&1, &2, &3, seen))
    end
  end

  # This clause optimizes differences with an open single-key right side:
  #
  #     %{b: atom(), c: pid()} \ %{..., c: if_set(pid() | binary())}
  #
  # Depending on the surrounding BDD shape, the difference formulas ask the
  # leaf comparison for a direct difference plus an optional intersection
  # or optional union.
  #
  # Because the right-hand side is an open map with a single key, this branch
  # assumes the result can be represented by updating the matching key
  # on the left-hand side. For this pair, the direct difference is empty and
  # the intersection is `%{b: atom(), c: pid()}`, which are both correct.
  #
  # However, when the formula needs the union, this shortcut would produce
  # `%{b: atom(), c: if_set(pid() or binary())}` by preserving the left shape.
  # This is not the semantic union, because the right side also includes maps
  # without `:b`. In other words, we cannot always union them by updating only
  # the matching key.
  #
  # Therefore, this clause is only used when `type` is `:intersection` or `:none`.
  # `:union` falls through to the general clause below. The reason we have
  # this long comment is because this was a regression in the past.
  defp opt_map_leaf_difference(
         bdd_leaf(tag, fields),
         bdd_leaf(:open, [{key, field2}]),
         type,
         seen
       )
       when type != :union do
    {_, optional2?} = field2

    {found?, field1} =
      case fields_find(key, fields) do
        {:ok, field} -> {true, field}
        :error -> {false, map_key_tag_to_field(tag)}
      end

    cond do
      tag == :closed and not found? ->
        if optional2?, do: :subtype, else: :disjoint

      # In case the left-side is open, we will only be adding new keys
      # to the open map, which makes future eliminations harder.
      tag == :open and not found? and fields != [] ->
        :none

      field_disjoint?(field1, field2) ->
        :disjoint

      true ->
        opt_map_leaf_one_key_difference(tag, fields, key, field1, field2, type, seen)
    end
  end

  defp opt_map_leaf_difference(bdd_leaf(tag, fields), bdd_leaf(neg_tag, neg_fields), type, seen) do
    case opt_map_difference_strategy(fields, neg_fields, tag, neg_tag) do
      :disjoint ->
        :disjoint

      :left_subtype_of_right ->
        :subtype

      {:one_key_difference, key, v1, v2} ->
        opt_map_leaf_one_key_difference(tag, fields, key, v1, v2, type, seen)

      :none ->
        :none
    end
  end

  defp opt_map_leaf_one_key_difference(tag, fields, key, field1, field2, type, seen) do
    field_diff = field_opt_difference(field1, field2, seen)

    if field_empty?(field_diff) do
      :subtype
    else
      a_diff = bdd_leaf_new(tag, fields_store(key, field_diff, fields))

      a_type =
        case type do
          :none ->
            :bdd_bot

          :union ->
            bdd_leaf_new(tag, fields_store(key, field_opt_union(field1, field2, seen), fields))

          :intersection ->
            field_int = field_opt_intersection(field1, field2, seen)

            if field_empty?(field_int),
              do: :bdd_bot,
              else: bdd_leaf_new(tag, fields_store(key, field_int, fields))
        end

      {:one_key_difference, a_diff, a_type}
    end
  end

  defp opt_map_difference_strategy(fields1, fields2, tag1, tag2) do
    if is_atom(tag1) and is_atom(tag2) do
      status = if tag1 == tag2 or tag2 == :open, do: :all_equal, else: :none
      opt_map_difference_strategy(fields1, fields2, tag1, tag2, status)
    else
      :none
    end
  end

  defp opt_map_difference_strategy([{k1, field} | t1], [{k2, _} | _] = l2, tag1, tag2, status)
       when k1 < k2 do
    {_, optional?} = field

    # Left side has a key the right side does not have,
    # left can only be a subtype if the right side is open.
    # If the right side is closed and the key is not optional, they are disjoint.
    case status do
      _ when tag2 == :closed ->
        if not optional? do
          :disjoint
        else
          opt_map_difference_strategy(t1, l2, tag1, tag2, :none)
        end

      :all_equal ->
        opt_map_difference_strategy(t1, l2, tag1, tag2, :left_subtype_of_right)

      {:one_key_difference, _, p1, p2} ->
        if field_subtype?(p1, p2),
          do: opt_map_difference_strategy(t1, l2, tag1, tag2, :left_subtype_of_right),
          else: :none

      :left_subtype_of_right ->
        opt_map_difference_strategy(t1, l2, tag1, tag2, :left_subtype_of_right)

      _ ->
        :none
    end
  end

  defp opt_map_difference_strategy([{k1, _} | _] = l1, [{k2, field} | t2], tag1, tag2, status)
       when k1 > k2 do
    {_, optional?} = field

    # Right side has a key the left side does not have,
    # if left-side is closed, they are disjoint, unless
    # the key is optional.
    cond do
      tag1 != :closed ->
        opt_map_difference_strategy(l1, t2, tag1, tag2, :none)

      optional? ->
        status = opt_map_difference_missing_optional(status)
        opt_map_difference_strategy(l1, t2, tag1, tag2, status)

      true ->
        :disjoint
    end
  end

  defp opt_map_difference_strategy([{_, v} | t1], [{_, v} | t2], tag1, tag2, status) do
    # Same key and same value, nothing changes
    opt_map_difference_strategy(t1, t2, tag1, tag2, status)
  end

  defp opt_map_difference_strategy([{k1, v1} | t1], [{_, v2} | t2], tag1, tag2, status) do
    # They have the same key but different values
    if field_disjoint?(v1, v2) do
      :disjoint
    else
      case status do
        :all_equal when tag1 == tag2 ->
          opt_map_difference_strategy(t1, t2, tag1, tag2, {:one_key_difference, k1, v1, v2})

        {:one_key_difference, _key, p1, p2} ->
          if field_subtype?(p1, p2) and field_subtype?(v1, v2) do
            opt_map_difference_strategy(t1, t2, tag1, tag2, :left_subtype_of_right)
          else
            :none
          end

        _ ->
          if status in [:all_equal, :left_subtype_of_right] and
               field_subtype?(v1, v2),
             do: opt_map_difference_strategy(t1, t2, tag1, tag2, :left_subtype_of_right),
             else: opt_map_difference_strategy(t1, t2, tag1, tag2, :none)
      end
    end
  end

  defp opt_map_difference_strategy([], [], _tag1, _tag2, status) do
    if status == :all_equal, do: :left_subtype_of_right, else: status
  end

  defp opt_map_difference_strategy(l1, l2, tag1, tag2, status) do
    cond do
      tag2 == :open and l2 == [] ->
        case status do
          :all_equal ->
            :left_subtype_of_right

          {:one_key_difference, _, p1, p2} ->
            if field_subtype?(p1, p2), do: :left_subtype_of_right, else: :none

          :left_subtype_of_right ->
            :left_subtype_of_right

          :none ->
            :none
        end

      tag1 == :closed and l2 != [] and :lists.any(fn {_, {_, optional?}} -> not optional? end, l2) ->
        :disjoint

      tag2 == :closed and l1 != [] and :lists.any(fn {_, {_, optional?}} -> not optional? end, l1) ->
        :disjoint

      # All remaining keys on the right side are optional
      tag1 == :closed and l1 == [] ->
        opt_map_difference_missing_optional(status)

      true ->
        :none
    end
  end

  # The left side is closed and does not have an optional key in the right side,
  # so the left side may still be a subtype of the right side.
  defp opt_map_difference_missing_optional(status) do
    case status do
      :all_equal ->
        :left_subtype_of_right

      :left_subtype_of_right ->
        :left_subtype_of_right

      {:one_key_difference, _, p1, p2} ->
        if field_subtype?(p1, p2), do: :left_subtype_of_right, else: :none

      :none ->
        :none
    end
  end

  # Continue to eliminate negations while length of list of negs decreases
  defp opt_map_eliminate_while_negs_decrease(tag, fields, []), do: [{tag, fields, []}]

  defp opt_map_eliminate_while_negs_decrease(tag, fields, negs) do
    try do
      opt_map_eliminate_negations(tag, fields, negs)
    catch
      :empty -> []
    else
      {fields, new_negs} ->
        if length(new_negs) < length(negs) do
          opt_map_eliminate_while_negs_decrease(tag, fields, new_negs)
        else
          [{tag, fields, new_negs}]
        end
    end
  end

  defp opt_map_eliminate_negations(tag, fields, negs) do
    Enum.reduce(negs, {fields, []}, fn neg = bdd_leaf(neg_tag, neg_fields),
                                       {acc_fields, acc_negs} ->
      # If the intersection with the negative is empty, we can remove the negative.
      empty_intersection? =
        try do
          _ = map_literal_intersection(tag, acc_fields, neg_tag, neg_fields)
          false
        catch
          :empty -> true
        end

      if empty_intersection? do
        {acc_fields, acc_negs}
      else
        case opt_map_difference_strategy(acc_fields, neg_fields, tag, neg_tag) do
          {:one_key_difference, key, v1, v2} ->
            {fields_store(key, field_opt_difference(v1, v2, %{}), acc_fields), acc_negs}

          :disjoint ->
            {acc_fields, acc_negs}

          :left_subtype_of_right ->
            throw(:empty)

          :none ->
            {acc_fields, [neg | acc_negs]}
        end
      end
    end)
  end

  # Given a dnf, fuse maps when possible
  # e.g. %{a: integer(), b: atom()} or %{a: float(), b: atom()} into %{a: number(), b: atom()}
  defp opt_map_fusion(dnf) do
    # Steps:
    # 1. Group maps by tags and keys
    # 2. Try fusions for each group until no fusion is found
    # 3. Merge the groups back into a dnf
    {without_negs, with_negs} = Enum.split_with(dnf, fn {_tag, _fields, negs} -> negs == [] end)

    without_negs =
      without_negs
      |> Enum.group_by(fn {tag, fields, _} -> {tag, fields_keys(fields)} end)
      |> :maps.values()
      |> Enum.flat_map(&opt_map_non_negated_fuse/1)

    without_negs ++ with_negs
  end

  defp opt_map_non_negated_fuse(maps) do
    Enum.reduce(maps, [], fn map, acc ->
      opt_map_fuse_with_first_fusible(map, acc)
    end)
  end

  defp opt_map_fuse_with_first_fusible(map, []), do: [map]

  defp opt_map_fuse_with_first_fusible(map, [candidate | rest]) do
    {tag1, fields1, []} = map
    {tag2, fields2, []} = candidate

    case opt_map_union_literal(tag1, fields1, tag2, fields2) do
      nil -> [candidate | opt_map_fuse_with_first_fusible(map, rest)]
      # we found a fusible candidate, we're done
      {tag, fields} -> [{tag, fields, []} | rest]
    end
  end

  defp opt_tuple_intersection(bdd_leaf(:open, []), bdd, _seen), do: bdd
  defp opt_tuple_intersection(bdd, bdd_leaf(:open, []), _seen), do: bdd
  defp opt_tuple_intersection(bdd_leaf(_, _) = leaf, leaf, _seen), do: leaf

  defp opt_tuple_intersection(bdd_leaf(_, _) = bdd1, bdd_leaf(_, _) = bdd2, seen) do
    case opt_bdd_seen(seen, :tuple_intersection, bdd1, bdd2) do
      :seen -> tuple_intersection(bdd1, bdd2)
      {:ok, seen} -> opt_tuple_leaf_intersection(bdd1, bdd2, seen)
    end
  end

  defp opt_tuple_intersection(bdd_leaf(:open, _) = leaf, {_, _, _, _, _} = bdd, _seen),
    do: bdd_open_leaf_intersection(bdd, leaf, &tuple_closed_subtype_of_open?/2)

  defp opt_tuple_intersection({_, _, _, _, _} = bdd, bdd_leaf(:open, _) = leaf, _seen),
    do: bdd_open_leaf_intersection(bdd, leaf, &tuple_closed_subtype_of_open?/2)

  defp opt_tuple_intersection(bdd_leaf(:closed, _) = leaf, {_, _, _, _, _} = bdd, seen),
    do: bdd_closed_leaf_intersection(bdd, leaf, &opt_tuple_intersection(&1, &2, seen))

  defp opt_tuple_intersection({_, _, _, _, _} = bdd, bdd_leaf(:closed, _) = leaf, seen),
    do: bdd_closed_leaf_intersection(bdd, leaf, &opt_tuple_intersection(&1, &2, seen))

  defp opt_tuple_intersection(bdd1, bdd2, _seen), do: tuple_intersection(bdd1, bdd2)

  # Only the elements in the open tuple have to be checked.
  defp tuple_closed_subtype_of_open?([type1 | types1], [type2 | types2]),
    do: subtype?(type1, type2) and tuple_closed_subtype_of_open?(types1, types2)

  defp tuple_closed_subtype_of_open?(_types1, []), do: true
  defp tuple_closed_subtype_of_open?([], _types2), do: false

  defp opt_tuple_leaf_intersection(bdd_leaf(tag1, elements1), bdd_leaf(tag2, elements2), seen) do
    intersection_fun = &opt_intersection(&1, &2, seen)

    case tuple_literal_intersection(tag1, elements1, tag2, elements2, intersection_fun) do
      {tag, elements} -> bdd_leaf_new(tag, elements)
      :empty -> :bdd_bot
    end
  end

  defp opt_tuple_difference(_, bdd_leaf(:open, [])),
    do: :bdd_bot

  defp opt_tuple_difference(bdd_leaf(_, _) = leaf, leaf),
    do: :bdd_bot

  defp opt_tuple_difference(bdd_leaf(:open, entries) = open, bdd_leaf(:closed, [])),
    do: if(entries == [], do: bdd_leaf_new(:open, [:term]), else: open)

  defp opt_tuple_difference(bdd_leaf(:open, []), bdd2) when is_tuple(bdd2),
    do: bdd_negation(bdd2)

  defp opt_tuple_difference(bdd1, bdd2),
    do: bdd_difference(bdd1, bdd2, &opt_tuple_leaf_difference/3)

  defp opt_tuple_leaf_difference(bdd_leaf(tag1, elements1), bdd_leaf(tag2, elements2), _) do
    case tuple_sizes_strategy(tag1, length(elements1), tag2, length(elements2)) do
      :disjoint -> :disjoint
      other -> opt_tuple_leaf_difference(elements1, elements2, other == :left_subtype_of_right)
    end
  end

  defp opt_tuple_leaf_difference([head1 | tail1], [head2 | tail2], subtype?) do
    cond do
      disjoint?(head1, head2) -> :disjoint
      subtype? and subtype?(head1, head2) -> opt_tuple_leaf_difference(tail1, tail2, subtype?)
      true -> :none
    end
  end

  defp opt_tuple_leaf_difference(_tail1, _tail2, subtype?) do
    if subtype?, do: :subtype, else: :none
  end

  # Tuple fusion
  #
  # Two tuples with the same tag and size which differ in a single
  # element can be fused into one tuple by unioning said element:
  #
  #     {:a, true} or {:a, false} => {:a, boolean()}
  #
  # This matters for unions built incrementally, such as the union of
  # previous clauses (see Pattern), which grows by one tuple per clause.
  # Functions with thousands of clauses matching on literals would
  # otherwise build unions with thousands of leaves, and every later
  # difference against them (one per clause) would be linear on the
  # number of leaves, making type checking quadratic.
  #
  # However, we only fuse elements which are made of atoms and bitmaps,
  # or of single tuples which are themselves fusible (up to a limited
  # depth). Fusing any element (for example, with opt_union) is sound,
  # but it often makes later operations more expensive. If the fused
  # element is a union of maps, such as `%Schema{type: :boolean}` and
  # `%Schema{type: :integer}`, later clauses are more likely to partially
  # overlap with the fused tuple (instead of being disjoint or a subtype),
  # and differences must then keep it as a negation, which led to much
  # larger types (and slower compilation) in practice. Negations of atoms
  # and bitmaps, on the other hand, are cheap to compute and to represent.
  # A similar approach could be explored for maps in the future.

  # Unions that fuse stay small, so we only look at the first leaves
  # to not pay a high cost on large unions that are unlikely to fuse.
  @fusion_limit 64

  # How many nested tuples we traverse when fusing, which bounds the
  # cost of fusing deeply nested tuples.
  @fusion_depth 3

  defp opt_tuple_union(bdd_leaf(_, _) = leaf, leaf), do: leaf

  # Leaves that one of the inputs already holds are returned as is,
  # which keeps them shared and does not compute their keys again.
  defp opt_tuple_union(bdd_leaf(tag1, elements1) = bdd1, bdd_leaf(tag2, elements2) = bdd2) do
    case opt_tuple_union_strategy(tag1, elements1, tag2, elements2) do
      {:one_index_difference, index, v1, v2} ->
        element = opt_tuple_fuse_element(v1, v2, @fusion_depth) || bare_union(v1, v2)
        bdd_leaf_new(tag1, List.replace_at(elements1, index, element))

      :left_subtype_of_right ->
        bdd2

      :right_subtype_of_left ->
        bdd1

      :none ->
        bdd_union(bdd1, bdd2)
    end
  end

  defp opt_tuple_union(bdd_leaf(_, _) = leaf, {_, _, _, _, _} = bdd),
    do: opt_tuple_union_leaf(bdd, leaf)

  defp opt_tuple_union({_, _, _, _, _} = bdd, bdd_leaf(_, _) = leaf),
    do: opt_tuple_union_leaf(bdd, leaf)

  defp opt_tuple_union(bdd1, bdd2), do: tuple_union(bdd1, bdd2)

  # When the BDD is a union of tuple leaves, we try to fuse the leaf
  # into one of them.
  #
  # Once a leaf is fused, we remove it from the union and add the fused
  # leaf back, as it may now fuse with leaves it could not fuse before.
  # For example, given `{:a, true, :lower or :upper} or {:a, false, :lower}`,
  # adding `{:a, false, :upper}` fuses into `{:a, false, :lower or :upper}`,
  # which can then be fused with the first leaf into
  # `{:a, boolean(), :lower or :upper}`. Without this step, unions of
  # previous clauses grow linearly once again.
  defp opt_tuple_union_leaf(bdd, leaf) do
    case opt_tuple_fuse_chain(bdd, leaf, @fusion_limit) do
      {fused, :bdd_bot} -> fused
      {fused, bdd} -> opt_tuple_union_leaf(bdd, fused)
      nil -> tuple_union(bdd, leaf)
    end
  end

  # Returns the fused leaf and the union without the leaf it fused with.
  defp opt_tuple_fuse_chain(_bdd, _leaf, 0), do: nil

  defp opt_tuple_fuse_chain({_, current, :bdd_top, u, :bdd_bot}, leaf, limit) do
    if fused = opt_tuple_fuse_leaf(current, leaf) do
      {fused, u}
    else
      case opt_tuple_fuse_chain(u, leaf, limit - 1) do
        {fused, :bdd_bot} -> {fused, current}
        {fused, u} -> {fused, bdd_node_new(current, :bdd_top, u, :bdd_bot)}
        nil -> nil
      end
    end
  end

  defp opt_tuple_fuse_chain(bdd_leaf(_, _) = current, leaf, _limit) do
    if fused = opt_tuple_fuse_leaf(current, leaf), do: {fused, :bdd_bot}
  end

  defp opt_tuple_fuse_chain(_bdd, _leaf, _limit), do: nil

  defp opt_tuple_fuse_leaf(bdd_leaf(tag, elements1), bdd_leaf(tag, elements2))
       when length(elements1) == length(elements2) do
    if elements = opt_tuple_fuse_elements(elements1, elements2, [], @fusion_depth) do
      bdd_leaf_new(tag, elements)
    end
  end

  defp opt_tuple_fuse_leaf(_, _), do: nil

  defp opt_tuple_fuse_elements([], [], acc, _depth), do: :lists.reverse(acc)

  defp opt_tuple_fuse_elements([v | t1], [v | t2], acc, depth),
    do: opt_tuple_fuse_elements(t1, t2, [v | acc], depth)

  defp opt_tuple_fuse_elements([v1 | t], [v2 | t], acc, depth) do
    if element = opt_tuple_fuse_element(v1, v2, depth) do
      :lists.reverse(acc, [element | t])
    end
  end

  defp opt_tuple_fuse_elements(_, _, _, _depth), do: nil

  # Fuses two elements if they are made of atoms and bitmaps or if they
  # are single tuples which are themselves fusible. See "Tuple fusion".
  defp opt_tuple_fuse_element(
         %{tuple: bdd_leaf(tag, e1)} = v1,
         %{tuple: bdd_leaf(tag, e2)} = v2,
         depth
       )
       when map_size(v1) == 1 and map_size(v2) == 1 and depth > 0 do
    if elements = opt_tuple_fuse_elements(e1, e2, [], depth - 1) do
      %{tuple: bdd_leaf_new(tag, elements)}
    end
  end

  defp opt_tuple_fuse_element(v1, v2, _depth) do
    if atom_or_bitmap_only?(v1) and atom_or_bitmap_only?(v2) do
      bare_union(v1, v2)
    end
  end

  # Elements may also be :term or folded recursive types, which are not maps.
  defp atom_or_bitmap_only?(%{atom: _, bitmap: _} = descr), do: map_size(descr) == 2
  defp atom_or_bitmap_only?(%{atom: _} = descr), do: map_size(descr) == 1
  defp atom_or_bitmap_only?(%{bitmap: _} = descr), do: map_size(descr) == 1
  defp atom_or_bitmap_only?(_descr), do: false

  defp opt_tuple_union_literal({:open, []} = tuple1, _tuple2), do: tuple1
  defp opt_tuple_union_literal(_tuple1, {:open, []} = tuple2), do: tuple2

  defp opt_tuple_union_literal({tag1, pos1} = tuple1, {tag2, pos2} = tuple2) do
    case opt_tuple_union_strategy(tag1, pos1, tag2, pos2) do
      {:one_index_difference, index, v1, v2} ->
        element = opt_tuple_fuse_element(v1, v2, @fusion_depth) || bare_union(v1, v2)
        {tag1, List.replace_at(pos1, index, element)}

      :left_subtype_of_right ->
        tuple2

      :right_subtype_of_left ->
        tuple1

      :none ->
        nil
    end
  end

  defp opt_tuple_union_strategy(tag1, pos1, tag2, pos2) do
    case {tag1, tag2} do
      {tag, tag} when length(pos1) == length(pos2) ->
        opt_tuple_union_strategy_index(pos1, pos2, 0, :all_equal)

      {:open, _} when length(pos1) <= length(pos2) ->
        opt_tuple_union_strategy_index(pos1, pos2, 0, :right_subtype_of_left)

      {_, :open} when length(pos1) >= length(pos2) ->
        opt_tuple_union_strategy_index(pos1, pos2, 0, :left_subtype_of_right)

      {_, _} ->
        :none
    end
  end

  defp opt_tuple_union_strategy_index([v | pos1], [v | pos2], i, status) do
    opt_tuple_union_strategy_index(pos1, pos2, i + 1, status)
  end

  defp opt_tuple_union_strategy_index([v1 | pos1], [v2 | pos2], i, status) do
    case status do
      :all_equal ->
        opt_tuple_union_strategy_index(pos1, pos2, i + 1, {:one_index_difference, i, v1, v2})

      {:one_index_difference, _, d1, d2} ->
        cond do
          subtype?(d1, d2) and subtype?(v1, v2) ->
            opt_tuple_union_strategy_index(pos1, pos2, i + 1, :left_subtype_of_right)

          subtype?(d2, d1) and subtype?(v2, v1) ->
            opt_tuple_union_strategy_index(pos1, pos2, i + 1, :right_subtype_of_left)

          true ->
            :none
        end

      :left_subtype_of_right ->
        if subtype?(v1, v2),
          do: opt_tuple_union_strategy_index(pos1, pos2, i + 1, :left_subtype_of_right),
          else: :none

      :right_subtype_of_left ->
        if subtype?(v2, v1),
          do: opt_tuple_union_strategy_index(pos1, pos2, i + 1, :right_subtype_of_left),
          else: :none
    end
  end

  # Same elements, so either tuple is a subtype of the other
  defp opt_tuple_union_strategy_index(_pos1, _pos2, _i, :all_equal) do
    :left_subtype_of_right
  end

  defp opt_tuple_union_strategy_index(_pos1, _pos2, _i, status) do
    status
  end

  # Given a union of tuples, fuses the tuple unions when possible,
  # e.g. {integer(), atom()} or {float(), atom()} into {number(), atom()}
  # The negations of two fused tuples are just concatenated.
  #
  # Steps:
  # 1. Consider tuples without negations apart from those with
  # 2. Group tuples by size and tag
  # 3. Try fusions for each group until no fusion is found
  # 4. Merge the groups back into a dnf
  defp opt_tuple_fusion(dnf) do
    {with_negs, without_negs} =
      Enum.reduce(dnf, {[], %{}}, fn
        {tag, elements, []}, {with, without} ->
          key = {tag, length(elements)}
          value = {tag, elements}
          {with, Map.update(without, key, [value], &[value | &1])}

        triplet, {with, without} ->
          {[triplet | with], without}
      end)

    :maps.fold(
      fn _, tuples, with_negs ->
        tuples
        |> Enum.reduce([], fn tuple, acc ->
          opt_tuple_fuse_with_first_fusible(tuple, acc)
        end)
        |> Enum.reduce(with_negs, fn {tag, elements}, with_negs ->
          [{tag, elements, []} | with_negs]
        end)
      end,
      with_negs,
      without_negs
    )
  end

  defp opt_tuple_fuse_with_first_fusible(tuple, []), do: [tuple]

  defp opt_tuple_fuse_with_first_fusible(tuple, [candidate | rest]) do
    if fused = opt_tuple_union_literal(tuple, candidate) do
      # we found a fusible candidate, we're done
      [fused | rest]
    else
      [candidate | opt_tuple_fuse_with_first_fusible(tuple, rest)]
    end
  end
end
