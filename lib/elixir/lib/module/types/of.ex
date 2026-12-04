# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Module.Types.Of do
  # Typing functionality shared between Expr and Pattern.
  # Generic AST and Enum helpers go to Module.Types.Helpers.
  @moduledoc false
  import Module.Types.{Helpers, Descr}

  @prefix quote(do: ...)
  @suffix quote(do: ...)

  @integer_or_float opt_union(integer(), float())
  @integer integer()
  @float float()
  @binary binary()
  @bitstring bitstring()

  @doc """
  The recursive `unicode:chardata()` type, as declared by Erlang/OTP:

      chardata() = charlist() | unicode_binary()
      charlist() = maybe_improper_list(char() | unicode_binary() | charlist(),
                                       unicode_binary() | [])

  As a single equation, `char()` being `integer()`:

      chardata = binary() or empty_list() or
                   non_empty_list(integer() or chardata, binary() or empty_list())

  """
  def chardata() do
    binary_or_empty = {:or, [binary(), empty_list()]}

    recursive(%{
      chardata:
        {:or,
         [
           binary(),
           empty_list(),
           {:non_empty_list, {:or, [integer(), {:var, :chardata}]}, binary_or_empty}
         ]}
    }).chardata
  end

  ## Variables

  @doc """
  Fetches the type of a defined variable.
  """
  def var({_name, meta, _context}, context) do
    version = Keyword.fetch!(meta, :version)
    %{vars: %{^version => %{type: type}}} = context
    type
  end

  @doc """
  Marks a variable with error.

  This purposely deletes all traces of the variable,
  as it is often invoked when the cause for error is elsewhere.
  """
  def error_var({_, meta, _}, context) do
    error_var(Keyword.fetch!(meta, :version), context)
  end

  def error_var(version, context) do
    update_in(context.vars[version], fn
      %{errored: true} = data -> data
      data -> Map.put(%{data | type: error_type(), off_traces: []}, :errored, true)
    end)
  end

  @doc """
  Declares a variable.
  """
  def declare_var(var, type \\ term(), context) do
    {var_name, meta, var_context} = var
    version = Keyword.fetch!(meta, :version)

    case context.vars do
      %{^version => _} ->
        context

      vars ->
        data = %{
          type: type,
          name: var_name,
          context: var_context,
          off_traces: [],
          paths: [],
          deps: %{}
        }

        %{context | vars: Map.put(vars, version, data)}
    end
  end

  @doc """
  Tracks metadata about variables dependencies and paths.
  """
  def track_var(version, new_deps, new_paths, context) do
    update_in(context.vars[version], fn %{paths: paths, deps: deps} = data ->
      %{data | paths: new_paths ++ paths, deps: Enum.reduce(new_deps, deps, &Map.put(&2, &1, []))}
    end)
  end

  @doc """
  Tracks a variable as used by the current conditional.

  Only variables defined before the conditional are tracked.
  """
  def conditional_var(version, context) do
    case context.conditional_vars do
      {pre_vars, cond_vars} when is_map_key(pre_vars, version) ->
        %{context | conditional_vars: {pre_vars, Map.put(cond_vars, version, true)}}

      _ ->
        context
    end
  end

  @doc """
  Refines a variable that already exists (in a body).

  This only happens if the var contains a gradual type,
  or if we are doing a guard analysis or occurrence typing.
  Returns the variable type and if there was a refinement.
  """
  @dynamic dynamic()
  @skip_refinement_for [term(), @dynamic]
  def refine_body_var(var_or_version, type, expr, stack, context)

  def refine_body_var({_, meta, _}, type, expr, stack, context) do
    refine_body_var(Keyword.fetch!(meta, :version), type, expr, stack, context)
  end

  def refine_body_var(version, type, expr, stack, context)
      when is_integer(version) or is_reference(version) do
    %{vars: %{^version => %{type: old_type, off_traces: off_traces} = data} = vars} = context
    context = conditional_var(version, context)

    case stack do
      _ when type in @skip_refinement_for or is_map_key(data, :errored) ->
        {old_type, false, context}

      # :throw_none is used to check if a guard may fail by
      # throwing on any refinement, see Module.Types.Pattern
      %{reverse_arrow: reverse_arrow}
      when reverse_arrow in [:except_none, :include_none, :throw_none] ->
        new_type = opt_intersection(old_type, type)

        case empty?(new_type) do
          true when reverse_arrow == :throw_none ->
            throw(:guard_fail)

          true when reverse_arrow == :include_none ->
            data = %{
              stale_data(data)
              | type: none(),
                off_traces: new_trace(expr, none(), stack, off_traces)
            }

            {none(), true, %{context | vars: %{vars | version => data}}}

          false when new_type != old_type ->
            if reverse_arrow == :throw_none, do: throw(:guard_fail)

            data = %{
              stale_data(data)
              | type: new_type,
                off_traces: new_trace(expr, new_type, stack, off_traces)
            }

            {new_type, true, %{context | vars: %{vars | version => data}}}

          _ ->
            {old_type, false, context}
        end

      _ ->
        # Refinements are intersections, so once a variable has been refined
        # by a type, refining it again by the same type has no effect. This
        # often happens when the variable is given to the same function several
        # times and, while the result is the same, it may still grow its BDD.
        refined = Map.get(data, :refined, [])

        case gradual?(old_type) and type not in refined and
               compatible_intersection(old_type, type) do
          {:ok, new_type} when new_type != old_type ->
            data = %{
              Map.put(data, :refined, [type | refined])
              | type: new_type,
                off_traces: new_trace(expr, new_type, stack, off_traces)
            }

            {new_type, true, %{context | vars: %{vars | version => data}}}

          _ ->
            {old_type, false, context}
        end
    end
  end

  @doc """
  Marks the variable as stale.

  Variables are stale when their types change without propagating
  the change to the variables bound by the same pattern, such as when
  refining a variable in a guard or in a condition. Stale variables
  propagate their whole types, instead of their refinements, the next
  time they change. See `Module.Types.Pattern.of_changed/3`.
  """
  def stale_var(version, context) do
    update_in(context.vars[version], &stale_data/1)
  end

  defp stale_data(%{deps: deps} = data) when deps == %{}, do: data
  defp stale_data(data), do: Map.put(data, :stale, true)

  @doc """
  Returns the type a body refinement intersected the variable with.

  Body refinements of gradual variables keep their static part as is
  and intersect their dynamic part with the upper bound of the given
  type (see `compatible_intersection/2`), which is what we return.
  """
  def body_refinement(new_type, type),
    do: opt_union(dynamic(upper_bound(type)), lower_bound(new_type))

  @doc """
  Refines the type of a variable.

  Since this happens in a head, we use intersection
  because we want to refine types. Otherwise we should
  use compatibility.
  """
  def refine_head_var({_, meta, _}, type, expr, stack, context) do
    refine_head_var(Keyword.fetch!(meta, :version), type, expr, stack, context)
  end

  def refine_head_var(version, type, expr, stack, context)
      when is_integer(version) or is_reference(version) do
    case context.vars do
      %{^version => %{errored: true}} ->
        {:ok, error_type(), context}

      %{^version => %{type: old_type, off_traces: off_traces} = data} = vars ->
        new_type = opt_intersection(type, old_type)
        off_traces = new_trace(expr, type, stack, off_traces)

        if empty?(new_type) do
          data = Map.put(%{data | type: error_type(), off_traces: off_traces}, :errored, true)
          context = %{context | vars: %{vars | version => data}}
          {:error, old_type, context}
        else
          data = %{data | type: new_type, off_traces: off_traces}
          context = %{context | vars: %{vars | version => data}}
          {:ok, new_type, context}
        end
    end
  end

  defp new_trace(nil, _type, _stack, traces),
    do: traces

  defp new_trace(expr, type, stack, traces),
    do: [{expr, stack.file, type} | traces]

  @doc """
  Preserves `context` in first argument while
  resetting it to the vars in the second argument.

  Conditional variables are kept, as they track the variables
  used by the conditional, including the ones used by clauses.
  Since they are always defined before the conditional, they
  are still available after the reset.
  """
  def reset_vars(context, %{subpatterns: subpatterns, vars: vars}),
    do: %{context | subpatterns: subpatterns, vars: vars}

  @doc """
  Returns true if all entries have the same conditional vars.
  """
  def all_same_conditional_vars?([{_, cond} | tail]) do
    Enum.all?(tail, fn {_, tail_cond} -> cond == tail_cond end)
  end

  @doc """
  Executes the args with acc using conditional variables.
  """
  def with_conditional_vars(args, acc, expr, stack, context, fun) do
    %{vars: vars, conditional_vars: conditional_vars} = context

    {vars_conds, {acc, context}} =
      Enum.map_reduce(args, {acc, context}, fn arg, {acc, context} ->
        context = %{context | vars: vars, conditional_vars: {vars, %{}}}
        {acc, context} = fun.(arg, acc, context)
        %{vars: vars, conditional_vars: {_, cond_vars}} = context
        {{vars, cond_vars}, {acc, context}}
      end)

    context = %{context | vars: vars, conditional_vars: conditional_vars}
    {acc, reduce_conditional_vars(vars_conds, expr, stack, context)}
  end

  @doc """
  Merges the variables used by a nested conditional into the current one.
  """
  def merge_conditional_vars(used, context) do
    case context.conditional_vars do
      {pre_vars, cond_vars} ->
        cond_vars =
          Enum.reduce(used, cond_vars, fn {version, _}, acc ->
            if is_map_key(pre_vars, version), do: Map.put(acc, version, true), else: acc
          end)

        %{context | conditional_vars: {pre_vars, cond_vars}}

      nil ->
        context
    end
  end

  @doc """
  Reduces conditional variables collected separately.

  All variables used by any branch are used by the current conditional.
  A variable is refined to the union of its types across all branches,
  as long as all branches use it. If a branch did not change the variable
  (or its type is `dynamic()`, which is what some conditionals start with),
  the union cannot refine it, so we skip it.
  """
  def reduce_conditional_vars([{_vars, cond} | _] = vars_conds, expr, stack, context) do
    %{vars: context_vars} = context
    context = Enum.reduce(vars_conds, context, &merge_conditional_vars(elem(&1, 1), &2))

    Enum.reduce(Map.keys(cond), context, fn version, context ->
      %{^version => %{type: context_type}} = context_vars

      case conditional_type(vars_conds, version, context_type, none()) do
        :error ->
          context

        type ->
          {new_type, refined?, context} = refine_body_var(version, type, expr, stack, context)

          # Propagate the refinement to variables bound by the same pattern
          if refined? and context.vars[version].deps != %{} and
               stack.reverse_arrow in [nil, :cache] do
            refinement = body_refinement(new_type, type)
            Module.Types.Pattern.of_changed([{version, refinement}], stack, context)
          else
            context
          end
      end
    end)
  end

  defp conditional_type([{vars, cond} | vars_conds], version, context_type, acc) do
    case vars do
      %{^version => %{type: type}}
      when is_map_key(cond, version) and type != context_type and type != @dynamic ->
        conditional_type(vars_conds, version, context_type, opt_union(acc, type))

      _ ->
        :error
    end
  end

  defp conditional_type([], _version, _context_type, acc), do: acc

  ## Implementations

  impls = [
    {Atom, atom()},
    {BitString, bitstring()},
    {Float, float()},
    {Function, fun()},
    {Integer, integer()},
    {List, opt_union(empty_list(), non_empty_list(term(), term()))},
    {Map, open_map(__struct__: {Module.Types.Descr.opt_negation(atom()), true})},
    {Port, port()},
    {PID, pid()},
    {Reference, reference()},
    {Tuple, tuple()},
    {Any, term()}
  ]

  @doc """
  Currently, for protocol implementations, we only store
  the open struct definition. This is because we don't want
  to reconsolidate whenever the struct changes, but at the
  moment we can't store references either. Ideally struct
  types on protocol dispatches would be lazily resolved.
  """
  def impl(for, mode \\ :closed)

  for {for, type} <- impls do
    def impl(unquote(for), _mode), do: unquote(Macro.escape(type))
  end

  def impl(struct, mode) do
    # Elixir did not strictly require the implementation to be available,
    # so we need to deal with such cases accordingly.
    # TODO: Assume implementation is available on Elixir v2.0.
    # A warning is emitted since v1.19+.
    info =
      mode == :closed and Code.ensure_loaded?(struct) and
        function_exported?(struct, :__info__, 1) and struct.__info__(:struct)

    if info do
      struct_type(struct, info)
    else
      open_map(__struct__: {atom([struct]), false})
    end
  end

  ## Map/structs

  @doc """
  Handles fetching a map key.
  """
  def map_fetch(expr, type, field, stack, context) when is_atom(field) do
    case map_fetch_key(type, field) do
      {_optional?, value_type} ->
        {value_type, context}

      reason ->
        {error_type(), error({reason, expr, type, field, context}, elem(expr, 1), stack, context)}
    end
  end

  @doc """
  Builds a closed map.
  """
  def closed_map(pairs, expected, stack, context, of_fun) do
    {pairs_types, context} = pairs(pairs, expected, stack, context, of_fun)

    {dynamic?, domain, single, multiple} =
      Enum.reduce(pairs_types, {false, [], [], []}, fn
        {pos_neg_domain, dynamic_pair?, value_type}, {dynamic?, domain, single, multiple} ->
          dynamic? = dynamic? or dynamic_pair?

          case pos_neg_domain do
            # A single atom key becomes a field. Because a multiple key
            # may override single keys, we can only collect single keys
            # while there are no multiples.
            {[key], [], []} when multiple == [] ->
              {dynamic?, domain, [{key, {value_type, false}} | single], multiple}

            # If the key is one of several atoms, we track all alternatives:
            #
            #     %{foo_or_bar => :baz}
            #     #=> %{foo: :baz} or %{bar: :baz}
            #
            {[_ | _] = pos, [], []} ->
              {dynamic?, domain, single, [{pos, value_type, false} | multiple]}

            # If the key is made of atoms and other domain keys, we track
            # each atom as an alternative, as well as none of them:
            #
            #     %{foo_or_integer => :baz}
            #     #=> %{foo: :baz} or %{integer() => :baz}
            #
            {[_ | _] = pos, [], domain_keys} ->
              domain = [{domain_keys, value_type} | domain]
              {dynamic?, domain, single, [{pos, value_type, true} | multiple]}

            # If atom is included in domain keys, it unions all previous
            # single and multiple, except the ones negated:
            #
            #     %{foo: :bar, term() => :baz}
            #     #=> %{foo: :bar or :baz, term() => :baz}
            #
            #     %{foo: :bar, not :foo => :baz}
            #     #=> %{foo: :bar, term() => :baz}
            #
            # In case the negated term does not appear, it is either not set
            # or set by a previous key that may be an atom:
            #
            #     %{not :foo => :baz}
            #     #=> %{term() => :baz, foo: not_set()}
            #
            #     %{term() => :bar, not :foo => :baz}
            #     #=> %{term() => :bar or :baz, foo: if_set(:bar)}
            #
            # In case we are dealing with multiple keys, we always merge the
            # domain. A more precise approach would be to postpone doing so
            # until the cartesian map is distributed but those should be very
            # uncommon.
            {[], negs, domain_keys} ->
              if :atom in domain_keys do
                {single, multiple} = union_negated(negs, value_type, domain, single, multiple)
                {dynamic?, [{domain_keys, value_type} | domain], single, multiple}
              else
                {dynamic?, [{domain_keys, value_type} | domain], single, multiple}
              end
          end
      end)

    non_multiple = Enum.reverse(single, domain)

    map =
      case Enum.reverse(multiple) do
        [] ->
          closed_map(non_multiple)

        multiple ->
          for product <- cartesian_map(multiple) do
            closed_map(non_multiple ++ product)
          end
          |> Enum.reduce(&opt_union/2)
      end

    {if(dynamic?, do: dynamic(map), else: map), context}
  end

  defp union_negated([], new_type, _domain, single, multiple) do
    single =
      Enum.map(single, fn
        {key, {old_type, optional?}} ->
          {key, {opt_union(old_type, new_type), optional?}}
      end)

    multiple =
      Enum.map(multiple, fn {keys, old_type, optional?} ->
        {keys, opt_union(old_type, new_type), optional?}
      end)

    {single, multiple}
  end

  defp union_negated(negated, new_type, domain, single, multiple) do
    {single, matched} =
      Enum.map_reduce(single, [], fn
        {key, {old_type, optional?}}, matched ->
          if key in negated do
            {{key, {old_type, optional?}}, [key | matched]}
          else
            {{key, {opt_union(old_type, new_type), optional?}}, matched}
          end
      end)

    multiple =
      Enum.map(multiple, fn {keys, old_type, optional?} ->
        {keys, opt_union(old_type, new_type), optional?}
      end)

    previous_type =
      Enum.reduce(domain, none(), fn {domain_keys, value_type}, acc ->
        if :atom in domain_keys, do: opt_union(acc, value_type), else: acc
      end)

    {Enum.map(negated -- matched, fn key -> {key, {previous_type, true}} end) ++ single, multiple}
  end

  defp pairs(pairs, expected, stack, context, of_fun) do
    Enum.map_reduce(pairs, context, fn {key, value}, context ->
      {pos_neg_domain, dynamic_key?, context} = map_key_type(key, stack, context, of_fun)

      expected_value_type =
        with {[key], [], []} <- pos_neg_domain,
             {_optional?, expected_value_type} <- map_fetch_key(expected, key) do
          expected_value_type
        else
          _ -> term()
        end

      {value_type, context} = of_fun.(value, expected_value_type, stack, context)
      {{pos_neg_domain, dynamic_key? or gradual?(value_type), value_type}, context}
    end)
  end

  defp map_key_type(key, _stack, context, _of_fun) when is_atom(key) do
    {{[key], [], []}, false, context}
  end

  defp map_key_type(key, stack, context, of_fun) do
    {key_type, context} = of_fun.(key, term(), stack, context)
    domain_keys = to_domain_keys(key_type)

    pos_neg_domain =
      case atom_fetch(dynamic(key_type)) do
        {:finite, list} -> {list, [], List.delete(domain_keys, :atom)}
        {:infinite, list} -> {[], list, domain_keys}
        :error -> {[], [], domain_keys}
      end

    {pos_neg_domain, gradual?(key_type), context}
  end

  defp cartesian_map(lists) do
    case lists do
      [] ->
        [[]]

      [{keys, type, optional?} | tail] ->
        products = cartesian_map(tail)
        pairs = for key <- keys, product <- products, do: [{key, {type, false}} | product]
        if optional?, do: products ++ pairs, else: pairs
    end
  end

  @doc """
  Handles instantiation of a new struct.

  This is expanded and validated by the compiler, so don't need to check the fields.
  """
  # TODO: Type check the fields match the struct
  def struct_instance(struct, args, expected, meta, stack, context, of_fun)
      when is_atom(struct) do
    {info, context} = struct_info(struct, :expr, meta, stack, context, true)

    if is_nil(info) do
      {dynamic(), context}
    else
      # The compiler has already checked the keys are atoms and which ones are required.
      {args_types, context} =
        Enum.map_reduce(args, context, fn {key, value}, context when is_atom(key) ->
          value_type =
            case map_fetch_key(expected, key) do
              {_optional?, expected_value_type} -> expected_value_type
              _ -> term()
            end

          {type, context} = of_fun.(value, value_type, stack, context)
          {{key, {type, false}}, context}
        end)

      {closed_map([__struct__: {atom([struct]), false}] ++ args_types), context}
    end
  end

  @doc """
  Returns `__info__(:struct)` information about a struct.
  """
  def struct_info(struct, kind, meta, stack, context, must_exist? \\ false) do
    case stack.no_warn_undefined do
      %Macro.Env{} = env ->
        case :elixir_map.maybe_load_struct_info(meta, struct, :soft, env) do
          {:ok, info} -> {info, context}
          {:error, _desc} -> {nil, context}
        end

      _ ->
        info =
          Code.ensure_loaded?(struct) and function_exported?(struct, :__info__, 1) and
            struct.__info__(:struct)

        if info do
          {_, context} =
            Module.Types.Apply.signature(struct, :__struct__, 0, meta, stack, context)

          {info, context}
        else
          error = {:unknown_struct, kind, struct, must_exist?}
          {nil, error(error, meta, stack, context)}
        end
    end
  end

  @doc """
  Builds a type from the struct info.
  """
  # TODO: This function should not receive args_types once
  # we introduce typed structs. They are only used by exceptions.
  def struct_type(struct, info, args_types \\ []) do
    term = dynamic()
    pairs = for %{field: field} <- info, do: {field, {term, false}}
    pairs = [{:__struct__, {atom([struct]), false}} | pairs]

    pairs =
      if args_types == [] do
        pairs
      else
        pairs ++ args_types
      end

    closed_map(pairs)
  end

  @doc """
  Returns shared error for unknown struct field.
  """
  def unknown_struct_field(struct, field, kind, meta, stack, context) do
    error = {:unknown_struct_field, kind, struct, field}
    error(error, meta, stack, context)
  end

  ## Bitstrings

  @doc """
  Handles bitstrings.

  In the stack, we add nodes such as <<expr>>, <<..., expr>>, etc,
  based on the position of the expression within the binary.
  """
  def bitstring([], _kind, _stack, context) do
    {binary(), false, context}
  end

  def bitstring([head], kind, stack, context) do
    {alignment, fail?, context} = bitstring_segment(head, kind, [head], stack, context)
    {alignment_to_type(alignment), fail?, context}
  end

  def bitstring([head | tail], kind, stack, context) do
    {alignment, fail?, context} =
      bitstring_segment(head, kind, [head, @suffix], stack, context)

    bitstring_tail(tail, alignment, fail?, kind, stack, context)
  end

  defp bitstring_tail([last], alignment, fail?, kind, stack, context) do
    {seg_alignment, seg_fail?, context} =
      bitstring_segment(last, kind, [@prefix, last], stack, context)

    {alignment_to_type(alignment(seg_alignment, alignment)), fail? or seg_fail?, context}
  end

  defp bitstring_tail([head | tail], alignment, fail?, kind, stack, context) do
    {seg_alignment, seg_fail?, context} =
      bitstring_segment(head, kind, [@prefix, head, @suffix], stack, context)

    alignment = alignment(seg_alignment, alignment)
    bitstring_tail(tail, alignment, fail? or seg_fail?, kind, stack, context)
  end

  defp alignment(left, right) when is_integer(left) and is_integer(right), do: left + right
  defp alignment(_left, _right), do: :unknown

  defp alignment_to_type(:unknown), do: bitstring()
  defp alignment_to_type(integer) when rem(integer, 8) == 0, do: binary()
  defp alignment_to_type(_integer), do: bitstring_no_binary()

  # If the segment is a literal, the compiler has already checked its validity,
  # so we just check the size.
  defp bitstring_segment({:"::", _meta, [left, right]}, kind, _args, stack, context)
       when is_binary(left) or is_number(left) do
    {_type, alignment_type, fail} = specifier_type(kind, right)
    {alignment_value, context} = specifier_size(kind, right, stack, {:default, context})
    fail? = segment_fail?(fail, left, alignment_value)

    # We don't need to check for bitstrings because the left side
    # is either a binary (aligned), float (aligned), or integer
    # (which we check below).
    if alignment_type == :integer and alignment_value != :default do
      {alignment_value, fail?, context}
    else
      {0, fail?, context}
    end
  end

  defp bitstring_segment({:"::", meta, [left, right]}, kind, args, stack, context) do
    {type, alignment_type, fail} = specifier_type(kind, right)
    expr = {:<<>>, meta, args}

    {actual, context} =
      case kind do
        :match ->
          # Variables bound in bitstring patterns are only dynamic outside of static mode
          type = if stack.mode == :static, do: type, else: dynamic(type)
          Module.Types.Pattern.of_match_var(left, type, expr, stack, context)

        :guard ->
          Module.Types.Pattern.of_guard(left, type, expr, stack, context)

        :expr ->
          left = annotate_interpolation(left, right)
          Module.Types.Expr.of_expr(left, type, expr, stack, context)
      end

    if compatible?(actual, type) do
      {alignment_value, context} = specifier_size(kind, right, stack, {:default, context})
      fail? = segment_fail?(fail, left, alignment_value)

      case alignment_type do
        :aligned ->
          {0, fail?, context}

        :integer when alignment_value == :default ->
          {0, fail?, context}

        # There is no size, so the alignment depends on the type.
        # If the type is exclusively a binary, then it is aligned.
        :bitstring when alignment_value == :default ->
          if bitstring_no_binary_type?(actual),
            do: {:unknown, fail?, context},
            else: {0, fail?, context}

        _ ->
          {alignment_value, fail?, context}
      end
    else
      error = {:badbinary, kind, meta, expr, type, actual, context}
      {:unknown, true, error(error, meta, stack, context)}
    end
  end

  # Building a segment may fail depending on its value, even if it has the
  # correct type, when its size is not a literal (it may be negative), when
  # it is a binary/bitstring with a size or unit (the value may not fit),
  # a float (integers may be too large), or a utf8/16/32 (the value may not
  # be a valid codepoint).
  defp segment_fail?(_fail, _left, :unknown), do: true
  defp segment_fail?(:none, _left, _alignment_value), do: false
  defp segment_fail?(:float, left, _alignment_value), do: not is_float(left)
  defp segment_fail?(:sized, _left, alignment_value), do: alignment_value != :default

  defp segment_fail?(:utf, left, _alignment_value),
    do: not (is_binary(left) or left in 0..0xD7FF//1 or left in 0xE000..0x10FFFF//1)

  defp annotate_interpolation(
         {{:., _, [String.Chars, :to_string]} = dot, meta, [arg]},
         {:binary, _, nil}
       ) do
    {dot, [type_check: :interpolation] ++ meta, [arg]}
  end

  defp annotate_interpolation(left, _right) do
    left
  end

  # Returns the type of the segment value, its alignment, and when
  # building the segment may fail depending on values (see segment_fail?/3)
  defp specifier_type(kind, {:-, _, [left, _right]}), do: specifier_type(kind, left)
  defp specifier_type(:match, {:utf8, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(:match, {:utf16, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(:match, {:utf32, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(:match, {:float, _, _}), do: {@float, :aligned, :float}
  defp specifier_type(_kind, {:float, _, _}), do: {@integer_or_float, :aligned, :float}
  defp specifier_type(_kind, {:utf8, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(_kind, {:utf16, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(_kind, {:utf32, _, _}), do: {@integer, :aligned, :utf}
  defp specifier_type(_kind, {:integer, _, _}), do: {@integer, :integer, :none}
  defp specifier_type(_kind, {:bits, _, _}), do: {@bitstring, :bitstring, :sized}
  defp specifier_type(_kind, {:bitstring, _, _}), do: {@bitstring, :bitstring, :sized}
  defp specifier_type(_kind, {:bytes, _, _}), do: {@binary, :aligned, :sized}
  defp specifier_type(_kind, {:binary, _, _}), do: {@binary, :aligned, :sized}
  defp specifier_type(_kind, _specifier), do: {@integer, :integer, :none}

  defp specifier_size(kind, {:-, _, [left, right]}, stack, align_context) do
    specifier_size(kind, right, stack, specifier_size(kind, left, stack, align_context))
  end

  defp specifier_size(_, {:size, _, [arg]}, _stack, {unit, context})
       when is_integer(arg) do
    size = if unit == :default, do: arg, else: arg * unit
    {size, context}
  end

  defp specifier_size(:expr, {:size, _, [arg]} = expr, stack, {_, context}) do
    {actual, context} = Module.Types.Expr.of_expr(arg, integer(), expr, stack, context)
    {:unknown, compatible_size(actual, expr, stack, context)}
  end

  defp specifier_size(_match_or_guard, {:size, _, [arg]} = expr, stack, {_, context}) do
    {actual, context} = Module.Types.Pattern.of_guard(arg, integer(), expr, stack, context)
    {:unknown, compatible_size(actual, expr, stack, context)}
  end

  # We currently assume the unit always comes before size
  defp specifier_size(_, {:unit, _, [unit]}, _stack, {:default, context}) do
    {unit, context}
  end

  defp specifier_size(_kind, _specifier, _stack, align_context) do
    align_context
  end

  defp compatible_size(actual, expr, stack, context) do
    if compatible?(actual, integer()) do
      context
    else
      error = {:badsize, expr, actual, context}
      error(error, elem(expr, 1), stack, context)
    end
  end

  ## Modules

  @doc """
  Returns modules in a type.

  The call information is used on report reporting.
  """
  def modules(type, fun, arity, hints \\ [], expr, meta, stack, context) do
    case atom_fetch(type) do
      {:finite, mods} ->
        {mods, context}

      {:infinite, _} ->
        {[], context}

      :error ->
        warning = {:badmodule, expr, type, fun, arity, hints, context}
        {[], error(warning, meta, stack, context)}
    end
  end

  ## Warning

  defp error(warning, meta, stack, context) do
    error(__MODULE__, warning, meta, stack, context)
  end

  def format_diagnostic({:badbinary, kind, meta, expr, expected_type, actual_type, context}) do
    type = if kind == :match, do: "matching", else: "construction"
    hints = if meta[:inferred_bitstring_spec], do: [:inferred_bitstring_spec], else: []
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          incompatible types in binary #{type}:

              #{expr_to_string(expr) |> indent(4)}

          got type:

              #{to_quoted_string(actual_type) |> indent(4)}

          but expected type:

              #{to_quoted_string(expected_type) |> indent(4)}
          """,
          format_traces(traces),
          format_hints(hints)
        ])
    }
  end

  def format_diagnostic({:badsize, expr, type, context}) do
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          expected an integer in binary size:

              #{expr_to_string(expr) |> indent(4)}

          got type:

              #{to_quoted_string(type) |> indent(4)}
          """,
          format_traces(traces)
        ])
    }
  end

  def format_diagnostic({:badmodule, expr, type, fun, arity, hints, context}) do
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          expected a module (an atom) when invoking #{fun}/#{arity} in expression:

              #{expr_to_string(expr) |> indent(4)}
          """,
          empty_if(dot_var?(expr), """

          but got type:

              #{to_quoted_string(type) |> indent(4)}
          """),
          format_traces(traces),
          format_hints(hints)
        ])
    }
  end

  def format_diagnostic({:badmap, expr, type, key, context}) do
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          expected a map or struct when accessing .#{key} in expression:

              #{expr_to_string(expr) |> indent(4)}
          """,
          empty_if(dot_var?(expr), """

          but got type:

              #{to_quoted_string(type) |> indent(4)}
          """),
          format_traces(traces),
          format_hints([:dot])
        ])
    }
  end

  def format_diagnostic({:badkey, expr, type, key, context}) do
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      span: expr |> get_meta() |> :elixir_env.calculate_span(key) |> Keyword.get(:span),
      message:
        IO.iodata_to_binary([
          """
          unknown key .#{key} in expression:

              #{expr_to_string(expr, collapse_structs: false) |> indent(4)}

          the given type does not have the given key:

              #{to_quoted_string(type, collapse_structs: false) |> indent(4)}
          """,
          format_traces(traces)
        ])
    }
  end

  def format_diagnostic({:unknown_struct, kind, module, must_exist?}) do
    detail =
      case {Code.ensure_loaded?(module), must_exist?} do
        {true, false} ->
          "there is such module but it does not define a struct"

        {false, false} ->
          "module #{inspect(module)} is not available or is yet to be defined"

        {true, true} ->
          "the module may have been redefined as it no longer defines a struct"

        {false, true} ->
          "the module was also only available but may have been removed during compilation"
      end

    %{
      message: "struct #{inspect(module)} is undefined (#{detail})",
      group: true,
      severity: if(kind == :pattern or must_exist?, do: :error, else: :warning)
    }
  end

  def format_diagnostic({:unknown_struct_field, kind, module, field}) do
    %{
      message: "unknown key #{inspect(field)} for struct #{inspect(module)}",
      group: true,
      severity: if(kind == :pattern, do: :error, else: :warning)
    }
  end

  defp dot_var?(expr) do
    match?({{:., _, [var, _fun]}, _, _args} when is_var(var), expr)
  end

  defp empty_if(condition, content) do
    if condition, do: "", else: content
  end
end
