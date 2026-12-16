# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Module.Types.Pattern do
  @moduledoc false

  alias Module.Types.{Apply, Of}
  import Module.Types.{Helpers, Descr}

  @doc """
  Returns the initial value for previous clause information.
  """
  def init_previous do
    {[], none()}
  end

  defp empty_previous?({[], _}), do: true
  defp empty_previous?({[_ | _], _}), do: false

  # Previous is always an upper bound (static), so we can use subtype?
  defp previous_subtype?(_, {[], _}), do: false
  defp previous_subtype?([], _), do: true
  defp previous_subtype?(args, {_, descr}), do: subtype?(args_to_previous(args), descr)

  defp concat_previous([], previous),
    do: previous

  defp concat_previous(types, {list, descr}),
    do: {[types | list], opt_union(descr, args_to_previous(types))}

  defp args_to_previous([type]), do: upper_bound(type)
  defp args_to_previous(types), do: args_to_static_domain(types)

  defp of_pattern_previous(types, {[], _}, _stack) do
    {types, nil}
  end

  defp of_pattern_previous(types, {_, descr}, stack) do
    refined_types =
      case types do
        [type] -> [opt_difference(type, descr)]
        [_ | _] -> args_to_domain(types) |> opt_difference(descr) |> domain_to_flat_args(types)
      end

    # refined_types is an optimization. If types have not changed,
    # it means args_types and previous are disjoint, and any further
    # refinement will keep them disjoint, so no need to check for previous.
    if stack.mode != :infer and types != refined_types do
      {refined_types, refined_types}
    else
      {refined_types, nil}
    end
  end

  defp previous_to_string({list, _}) do
    list
    |> Enum.reverse()
    |> Enum.map_join("\n    ", fn types ->
      types
      |> Enum.map_join(", ", &(&1 |> upper_bound() |> to_quoted_string()))
      |> indent(4)
    end)
  end

  @doc """
  Refine the dependencies of variables represented by version.

  Each entry is a `{version, refinement}` tuple, where `refinement` is
  the type the variable was intersected with, or nil if unknown.
  Since `old_type and refinement` is the new type of the variable and
  dependencies were already computed from `old_type`, the refinement
  is enough to refine the patterns built from the variable, which keeps
  the refined types smaller. See `of_changed_overrides/5`.
  """
  def of_changed([], _stack, context) do
    context
  end

  def of_changed([_ | _] = refinements, stack, %{vars: vars} = context) do
    {changed, seen} =
      Enum.reduce(refinements, {%{}, []}, fn {version, refinement}, changed_seen ->
        %{^version => %{deps: deps} = data} = vars
        refinement = if is_map_key(data, :stale), do: nil, else: refinement

        # An optimized version for of_changed_seen for the first pass
        deps
        |> Map.keys()
        |> Enum.reduce(changed_seen, fn dep_version, {changed, seen} ->
          changed =
            Map.update(changed, dep_version, {version, refinement}, fn _ -> {version, nil} end)

          {changed, [[version | dep_version] | seen]}
        end)
      end)

    context = unstale_vars(refinements, context)
    of_changed_deps(changed, Map.from_keys(seen, true), stack, context)
  end

  # The dependencies of the given variables are about to be computed from
  # their types, so they are no longer stale
  defp unstale_vars(refinements, context) do
    Enum.reduce(refinements, context, fn {version, _}, context ->
      case context.vars do
        %{^version => %{stale: true}} ->
          update_in(context.vars[version], &Map.delete(&1, :stale))

        %{} ->
          context
      end
    end)
  end

  defp of_changed_seen(deps, version, refinement, source_version, changed_seen) do
    deps
    |> Map.keys()
    |> Enum.reduce(changed_seen, fn
      # We don't point back to the thing that caused us to change.
      # In case both changed at once, the other side will be pointed
      # to naturally. Otherwise it has to be pointed to through other nodes.
      ^source_version, {changed, seen} ->
        {changed, seen}

      dep_version, {changed, seen} ->
        edge = [version | dep_version]

        case seen do
          %{^edge => _} ->
            {changed, seen}

          # If the dependency changed because of several variables,
          # we compute it from all of their types.
          %{} when is_map_key(changed, dep_version) ->
            {Map.put(changed, dep_version, {version, nil}), Map.put(seen, edge, true)}

          %{} ->
            {Map.put(changed, dep_version, {version, refinement}), Map.put(seen, edge, true)}
        end
    end)
  end

  defp of_changed_deps(changed, _seen, _stack, context) when changed == %{} do
    context
  end

  defp of_changed_deps(previous_changed, seen, stack, context) do
    {{changed, seen}, context} =
      Enum.reduce(previous_changed, {{%{}, seen}, context}, fn
        {version, {source_version, source_refinement}}, {changed_seen, context} ->
          {deps, refinement, context} =
            of_changed_var(version, source_version, source_refinement, stack, context)

          # Stale variables propagate their whole types
          {refinement, context} =
            case context.vars do
              %{^version => %{stale: true}} -> {nil, unstale_vars([{version, nil}], context)}
              %{} -> {refinement, context}
            end

          {of_changed_seen(deps, version, refinement, source_version, changed_seen), context}
      end)

    of_changed_deps(changed, seen, stack, context)
  end

  defp of_changed_var(version, source_version, source_refinement, stack, context) do
    case context.vars do
      %{^version => %{type: old_type, deps: deps, paths: paths} = data}
      when not is_map_key(data, :errored) ->
        # Stale variables, such as widened ones, may not be a subtype of the
        # patterns built from the source, so we use the whole source type
        source_refinement = if is_map_key(data, :stale), do: nil, else: source_refinement

        try do
          {deps, refinements, context} =
            Enum.reduce(paths, {%{}, [], context}, fn
              %{var: var, expr: expr, root: root, path: path}, {new_deps, refinements, context} ->
                overrides =
                  of_changed_overrides(root, path, version, source_version, source_refinement)

                actual = of_pattern_tree(root, stack, context, overrides)

                case of_pattern_var(path, actual, context) do
                  {:ok, new_type} ->
                    # Optimization: if current type is already a subtype,
                    # there is nothing to refine
                    if old_type != term() and subtype?(old_type, new_type) do
                      {new_deps, refinements, context}
                    else
                      case Of.refine_head_var(version, new_type, expr, stack, context) do
                        {:ok, _type, context} ->
                          # Return the actual deps to be recomputed
                          {deps, [new_type | refinements], context}

                        {:error, _old_type, error_context} ->
                          if match_error?(var, new_type) do
                            throw(badmatch_error(var, expr, stack, context))
                          else
                            throw(badvar_error(var, old_type, new_type, stack, error_context))
                          end
                      end
                    end

                  :error ->
                    throw(badmatch_error(var, expr, stack, context))
                end
            end)

          # The refinement is propagated to the next variables
          # only if the variable was refined once
          case refinements do
            [refinement] -> {deps, refinement, context}
            _ -> {deps, nil, context}
          end
        catch
          context -> {%{}, nil, context}
        end

      _ ->
        {%{}, nil, context}
    end
  end

  # When the variable is the whole pattern (the path is empty), we compute
  # the pattern from the refinement of the source variable instead of its
  # type. This is exact because the type of the variable has already been
  # computed from the pattern built with the previous type of the source,
  # and pattern constructors distribute over intersections:
  #
  #     var and pattern(old and refinement) = var and pattern(refinement)
  #
  # For the same reason, if the variable itself is part of the pattern,
  # as in `%{key: value} = var`, we can consider it as term(), since
  # `var and (pattern and var)` is the same as `var and pattern`.
  # Keeping the pattern small also keeps the refinement we propagate
  # to the next variables small.
  #
  # Guards in the pattern are computed from the types in the context,
  # as before, so they are not affected.
  #
  # Projections (non-empty paths) do not distribute over intersections,
  # except when the refinement only constrains the projected path, as in
  # refining `var` by `%{..., key: type}` when the path is `[key: :key]`.
  # In such cases, `project(old and refinement) = project(old) and
  # project(refinement)`, and the variable already is a subtype of
  # `project(old)`. Otherwise, projections use the whole types.
  defp of_changed_overrides(_root, [], version, _source_version, nil),
    do: %{version => term()}

  defp of_changed_overrides(_root, [], version, source_version, refinement),
    do: %{version => term(), source_version => refinement}

  defp of_changed_overrides({:var, source_version}, path, _version, source_version, refinement)
       when refinement != nil do
    if of_changed_only_path?(path, refinement),
      do: %{source_version => refinement},
      else: %{}
  end

  defp of_changed_overrides(_root, _path, _version, _source_version, _refinement),
    do: %{}

  defp of_changed_only_path?([], _type), do: true

  # The type only constrains the key if it is the open map `%{..., key: value}`,
  # which we check by building said map from the value at key.
  defp of_changed_only_path?([{:key, key} | path], type) do
    case map_fetch_key(type, key) do
      {false, value} ->
        open_map([{key, {value, false}}]) == type and of_changed_only_path?(path, value)

      _ ->
        false
    end
  end

  defp of_changed_only_path?(_path, _type), do: false

  @doc """
  Handles patterns and guards at once.

  The algorithm works as follows:

  1. First we traverse the patterns and build a pattern tree
     (which tells how to compute the type of a pattern) alongside
     the variable dependencies (which tells us how to compute the type
     of a variable).

  2. Then we traverse the pattern tree and compute the intersection
     between the pattern and the expected types (which is currently dynamic).

  3. Then we compute the guards and propagate new dependencies

  4. Then we propagate all dependencies to refine variables

  Every step we deduct previous clauses from the current ones and,
  in case of failures, we try to break down the root cause.
  """
  def of_head(patterns, guards, expected, previous, tag, meta, stack, original) do
    stack = %{stack | meta: meta}

    # There is a separate errored? flag because failed is only set if the
    # code is not generated. But we need to know if it errored? separately
    # to decide if the clause is included in the return type or not.
    {trees, precise?, errored?, refined_types, args_types, context} =
      of_precise_head(patterns, guards, expected, previous, tag, stack, original)

    if context.failed and not original.failed and stack.mode != :infer and
         not empty_previous?(previous) do
      # If it failed, let's try to break it down to a better error message.
      # First we check if it fails without previous, if it doesn't, check if it is redundant.
      # A failure does not mean the clause errored, as a guard with multiple `when` may
      # still succeed in one of them, so we keep errored? unless the clause is redundant.
      case of_precise_head(patterns, guards, expected, init_previous(), tag, stack, original) do
        {other_trees, _, _, _, _, %{failed: true} = other_context} ->
          {other_trees, false, errored?, args_types, previous, other_context}

        {other_trees, _, _, _, args_types, other_context} ->
          if previous_subtype?(args_types, previous) do
            warning = {:redundant, tag, expected, args_types, previous, other_context}
            context = warn(__MODULE__, warning, meta, stack, other_context)
            {other_trees, false, true, args_types, previous, context}
          else
            {trees, false, errored?, args_types, previous, context}
          end
      end
    else
      cond do
        refined_types != nil and
            (Enum.any?(refined_types, &empty?/1) or previous_subtype?(args_types, previous)) ->
          warning = {:redundant, tag, expected, args_types, previous, context}

          {trees, false, true, args_types, previous,
           warn(__MODULE__, warning, meta, stack, context)}

        # A clause that failed cannot match, so we don't add it to previous.
        precise? and not context.failed ->
          {trees, true, errored?, args_types, concat_previous(args_types, previous), context}

        true ->
          {trees, false, errored?, args_types, previous, context}
      end
    end
  end

  defp of_precise_head([], guards, _expected, _previous, tag, stack, context) do
    %{vars: vars} = context
    {guard_precise?, guard_errored?, context} = of_guards(guards, %{}, vars, tag, stack, context)
    {[], guard_precise?, guard_errored?, nil, [], context}
  end

  defp of_precise_head(patterns, guards, expected, previous, tag, stack, context) do
    %{vars: vars} = context
    context = init_pattern_info(context, [])

    {trees, pattern_precise?, context} =
      of_pattern_args_zip(patterns, expected, 0, [], true, stack, context)

    {pattern_info, context} = pop_pattern_info(context)

    with {:ok, types} <-
           of_pattern_intersect(trees, 0, [], pattern_info, tag, stack, context),
         # We compute the args types before we do the intersection with previous clauses
         args_types =
           (with false <- empty_previous?(previous),
                 {:ok, changed, context} <-
                   of_pattern_refine(types, pattern_info, tag, stack, context) do
              {_guard_precise?, _errored?, context} =
                of_guards(guards, changed, vars, tag, stack, context)

              trees_to_args_types(trees, stack, context)
            else
              _ -> nil
            end),
         {types, refined_types} = of_pattern_previous(types, previous, stack),
         {:ok, changed, context} <- of_pattern_refine(types, pattern_info, tag, stack, context) do
      {guard_precise?, guard_errored?, context} =
        of_guards(guards, changed, vars, tag, stack, context)

      {trees, pattern_precise? and guard_precise?, guard_errored?, refined_types,
       args_types || trees_to_args_types(trees, stack, context), context}
    else
      {:error, context} ->
        {trees, false, true, nil, trees_to_args_types(trees, stack, context), context}
    end
  end

  defp trees_to_args_types(trees, stack, context) do
    Enum.map(trees, fn {tree, _, _} ->
      of_pattern_tree(tree, stack, context)
    end)
  end

  @doc """
  Computes the domain from the pattern tree and expected types.

  Note we use `upper_bound` because the use of dynamic in the signature
  won't make a difference.
  """
  def of_domain(trees, stack, context) do
    Enum.map(trees, fn {tree, _, _} ->
      tree |> of_pattern_tree(stack, context) |> upper_bound()
    end)
  end

  defp of_pattern_args_zip(
         [pattern | tail],
         [expected | types],
         index,
         acc,
         precise?,
         stack,
         context
       ) do
    {tree, pattern_precise?, context} =
      of_pattern(pattern, [%{root: {:arg, index}, expr: pattern}], stack, context)

    precise? = pattern_precise? and precise?
    acc = [{tree, expected, pattern} | acc]
    of_pattern_args_zip(tail, types, index + 1, acc, precise?, stack, context)
  end

  defp of_pattern_args_zip([], _types, _index, acc, precise?, _stack, context),
    do: {Enum.reverse(acc), precise?, context}

  @doc """
  Handles the match operator.

  Returns the type of the pattern alongside the versions
  of the variables it binds (excluding pinned ones).
  """
  def of_match(pattern, expected_fun, expr, meta, stack, context) do
    stack = %{stack | meta: meta}
    context = init_pattern_info(context, [])

    {tree, _precise?, context} =
      of_pattern(pattern, [%{root: {:arg, 0}, expr: expr}], stack, context)

    {pattern_info, context} = pop_pattern_info(context)
    {expected, context} = expected_fun.(of_pattern_tree(tree, stack, context), context)

    args = [{tree, expected, expr}]
    tag = {:match, expr, expected}

    with {:ok, types} <-
           of_pattern_intersect(args, 0, [], pattern_info, tag, stack, context),
         {:ok, changed, context} <-
           of_pattern_refine(types, pattern_info, tag, stack, context) do
      context = of_changed(Map.to_list(changed), stack, context)
      versions = for {version, false, _node} <- pattern_info, do: version
      {of_pattern_tree(tree, stack, context), versions, context}
    else
      {:error, context} -> {expected, [], context}
    end
  end

  @doc """
  Handles matches in generators.
  """
  def of_generator(pattern, guards, expected, op, expr, meta, stack, %{vars: vars} = context)
      when is_atom(op) do
    stack = %{stack | meta: meta}
    context = init_pattern_info(context, [])

    {tree, pattern_precise?, context} =
      of_pattern(pattern, [%{root: {:arg, 0}, expr: expr}], stack, context)

    {pattern_info, context} = pop_pattern_info(context)
    args = [{tree, expected, pattern}]
    tag = {op, expr, expected}

    with {:ok, types} <-
           of_pattern_intersect(args, 0, [], pattern_info, tag, stack, context),
         {:ok, changed, context} <-
           of_pattern_refine(types, pattern_info, tag, stack, context) do
      {guard_precise?, _errored?, context} = of_guards(guards, changed, vars, tag, stack, context)
      {args, pattern_precise? and guard_precise?, context}
    else
      {:error, context} -> {args, false, context}
    end
  end

  defp of_pattern_intersect([head | tail], index, acc, pattern_info, tag, stack, context) do
    {tree, expected, pattern} = head
    actual = of_pattern_tree(tree, stack, context)
    type = opt_intersection(actual, expected)

    if empty?(type) do
      context = badpattern_error(pattern, index, tag, stack, context)
      {:error, error_vars(pattern_info, context)}
    else
      acc = [type | acc]
      of_pattern_intersect(tail, index + 1, acc, pattern_info, tag, stack, context)
    end
  end

  defp of_pattern_intersect([], _index, acc, _pattern_info, _tag, _stack, _context) do
    {:ok, Enum.reverse(acc)}
  end

  defp of_pattern_refine(types, pattern_info, tag, stack, context) do
    pattern_info
    |> Enum.reverse()
    |> Enum.reject(fn {version, pinned?, _node} -> not pinned? and unchanged?(version, stack) end)
    |> Enum.reduce({%{}, context}, fn {version, _pinned, node}, {changed, context} ->
      %{var: var, expr: expr, root: root, path: path} = node

      {actual, index} =
        case root do
          {:arg, index} -> {Enum.fetch!(types, index), index}
          _ -> {of_pattern_tree(root, stack, context), nil}
        end

      context =
        case of_pattern_var(path, actual, context) do
          {:ok, new_type} ->
            case Of.refine_head_var(var, new_type, expr, stack, context) do
              {:ok, _type, context} ->
                context

              {:error, old_type, error_context} ->
                if match_error?(var, new_type) do
                  throw(badpattern_error(expr, index, tag, stack, context))
                else
                  throw(badvar_error(var, old_type, new_type, stack, error_context))
                end
            end

          :error ->
            throw(badpattern_error(expr, index, tag, stack, context))
        end

      # Changed variables are propagated with their whole types
      {Map.put(changed, version, nil), context}
    end)
  catch
    context -> {:error, error_vars(pattern_info, context)}
  else
    {changed, context} ->
      {:ok, changed, context}
  end

  defp error_vars(pattern_info, context) do
    Enum.reduce(pattern_info, context, fn
      {_version, true, _}, context -> context
      {version, false, _}, context -> Of.error_var(version, context)
    end)
  end

  defp match_var do
    version = make_ref()
    {version, match_var(version)}
  end

  defp match_var(version), do: {:match, [version: version], __MODULE__}

  defp match_error?({:match, _, __MODULE__}, _type), do: true
  defp match_error?(_var, type), do: empty?(type)

  defp badvar_error(var, old_type, new_type, stack, context) do
    error = {:badvar, old_type, new_type, var, context}
    error(__MODULE__, error, error_meta(var, stack), stack, context)
  end

  defp badmatch_error(var, expr, stack, context) do
    meta = error_meta(expr, stack)
    context = Of.error_var(var, context)
    error = {:badmatch, meta, expr, context}
    error(__MODULE__, error, meta, stack, context)
  end

  defp badpattern_error(expr, index, tag, stack, context) do
    meta = error_meta(expr, stack)

    error =
      if is_integer(index) do
        {:badpattern, meta, index, tag, context}
      else
        {:badmatch, meta, expr, context}
      end

    error(__MODULE__, error, meta, stack, context)
  end

  defp error_meta(expr, stack) do
    if meta = get_meta(expr) do
      meta ++ Keyword.take(stack.meta, [:generated, :line, :type_check])
    else
      stack.meta
    end
  end

  defp init_pattern_info(context, value) do
    %{context | pattern_info: value}
  end

  defp pop_pattern_info(%{pattern_info: pattern_info} = context) do
    {pattern_info, %{context | pattern_info: nil}}
  end

  defp of_pattern_var([], type, _context) do
    {:ok, type}
  end

  defp of_pattern_var([{:elem, index} | rest], type, context)
       when is_integer(index) do
    case tuple_fetch(type, index) do
      {_optional?, type} -> of_pattern_var(rest, type, context)
      _reason -> :error
    end
  end

  defp of_pattern_var([{:key, field} | rest], type, context)
       when is_atom(field) do
    case map_fetch_key(type, field) do
      {_optional?, type} -> of_pattern_var(rest, type, context)
      _reason -> :error
    end
  end

  defp of_pattern_var([{:domain, domain} | rest], type, context) do
    case map_get(type, domain) do
      {:ok, type} -> of_pattern_var(rest, type, context)
      _ -> :error
    end
  end

  defp of_pattern_var([:head | rest], type, context) do
    case list_hd(type) do
      {:ok, head} -> of_pattern_var(rest, head, context)
      _ -> :error
    end
  end

  defp of_pattern_var([{:subpattern, key} | rest], type, context) do
    %{^key => subpattern} = context.subpatterns
    of_pattern_var(rest, opt_intersection(type, subpattern), context)
  end

  defp of_pattern_var([:tail | rest], type, context) do
    case list_tl(type) do
      {:ok, tail} -> of_pattern_var(rest, tail, context)
      :badnonemptylist -> :error
    end
  end

  # Receives the pattern tree and the context and returns a concrete type.
  defp of_pattern_tree(tree, stack, context, overrides \\ %{})

  defp of_pattern_tree(descr, _stack, _context, _overrides) when is_descr(descr),
    do: descr

  defp of_pattern_tree({:guard, name, polarity, guard, expr}, stack, context, _overrides) do
    {type, _context} = of_guard(guard, term(), expr, stack, context)

    # This logic mirrors the code in `Apply.compare`
    cond do
      # If it is a singleton, we can always be precise
      singleton?(type) -> if polarity, do: type, else: Module.Types.Descr.opt_negation(type)
      # We are checking for `not x == 1` or similar, we can't say anything about x
      polarity == false -> term()
      # We are checking for `x == 1`, make sure x is integer or float
      name in [:==, :"/="] -> numberize_unions_or_term(type)
      # Otherwise we have the literal type as is
      true -> type
    end
  end

  defp of_pattern_tree({:tuple, entries}, stack, context, overrides) do
    tuple(Enum.map(entries, &of_pattern_tree(&1, stack, context, overrides)))
  end

  defp of_pattern_tree({:open_map, static, dynamic}, stack, context, overrides) do
    dynamic =
      Enum.map(dynamic, fn {key, value} ->
        {key, {of_pattern_tree(value, stack, context, overrides), false}}
      end)

    open_map(static ++ dynamic)
  end

  defp of_pattern_tree({:closed_map, static, dynamic}, stack, context, overrides) do
    dynamic =
      Enum.map(dynamic, fn {key, value} ->
        {key, {of_pattern_tree(value, stack, context, overrides), false}}
      end)

    closed_map(static ++ dynamic)
  end

  defp of_pattern_tree({:non_empty_list, [head | tail], suffix}, stack, context, overrides) do
    tail
    |> Enum.reduce(
      of_pattern_tree(head, stack, context, overrides),
      &opt_union(of_pattern_tree(&1, stack, context, overrides), &2)
    )
    |> non_empty_list(of_pattern_tree(suffix, stack, context, overrides))
  end

  defp of_pattern_tree({:intersection, entries}, stack, context, overrides) do
    entries
    |> Enum.map(&of_pattern_tree(&1, stack, context, overrides))
    |> Enum.reduce(&opt_intersection/2)
  end

  defp of_pattern_tree({:var, version}, stack, context, overrides) do
    case overrides do
      %{^version => type} ->
        type

      %{} ->
        case context do
          %{vars: %{^version => %{type: type}}} ->
            if unchanged?(version, stack), do: term(), else: type

          _ ->
            term()
        end
    end
  end

  defp of_pattern_tree(:key, _stack, _context, _overrides) do
    term()
  end

  # When a match is replayed to propagate refinements, the reverse arrow
  # has the variables which changed. The other variables have nothing to
  # propagate, so they are typed as term() and the ones bound by the match
  # are not refined (see Module.Types.Expr.refine_assignments/5)
  defp unchanged?(version, %{reverse_arrow: {:except_none, %{} = changed}}),
    do: not is_map_key(changed, version)

  defp unchanged?(_version, _stack), do: false

  @doc """
  Function used to assign a type to a variable. Used by %struct{}
  and binary patterns.

  Given those values are actually checked at compile-time,
  except for the variables, that's the only scenario we need to handle.
  """
  def of_match_var({:_, _, _}, expected, _expr, _stack, context) do
    {expected, context}
  end

  def of_match_var(var, expected, expr, stack, context) when is_var(var) do
    context = Of.declare_var(var, context)

    case Of.refine_head_var(var, expected, expr, stack, context) do
      {:ok, type, context} ->
        {type, context}

      {:error, old_type, error_context} ->
        {error_type(), badvar_error(var, old_type, expected, stack, error_context)}
    end
  end

  def of_match_var({:<<>>, _meta, args}, _expected, _expr, stack, context) do
    {type, _fail?, context} = Of.bitstring(args, :match, stack, context)
    {type, context}
  end

  def of_match_var({:^, _meta, [{_, meta, _}]}, expected, expr, stack, context) do
    version = Keyword.fetch!(meta, :version)
    {type, refined?, context} = Of.refine_body_var(version, expected, expr, stack, context)

    # Pinned variables are refined without propagating to their dependencies
    context = if refined?, do: Of.stale_var(version, context), else: context
    {type, context}
  end

  def of_match_var(atom, _expected, _expr, _stack, context) when is_atom(atom) do
    {atom(), context}
  end

  def of_match_var(binary, _expected, _expr, _stack, context) when is_binary(binary) do
    {binary(), context}
  end

  def of_match_var(integer, _expected, _expr, _stack, context) when is_integer(integer) do
    {integer(), context}
  end

  def of_match_var(float, _expected, _expr, _stack, context) when is_float(float) do
    {float(), context}
  end

  ## Patterns

  # :atom
  defp of_pattern(atom, _path, _stack, context) when is_atom(atom),
    do: {atom([atom]), true, context}

  # 12
  defp of_pattern(literal, _path, _stack, context) when is_integer(literal),
    do: {integer(), false, context}

  # 1.2
  defp of_pattern(literal, _path, _stack, context) when is_float(literal),
    do: {float(), false, context}

  # "..."
  defp of_pattern(literal, _path, _stack, context) when is_binary(literal),
    do: {binary(), false, context}

  # []
  defp of_pattern([], _path, _stack, context),
    do: {empty_list(), true, context}

  # [expr, ...]
  defp of_pattern(list, path, stack, context) when is_list(list) do
    {prefix, suffix} = unpack_list(list, [])
    of_list(prefix, suffix, path, stack, context)
  end

  # {left, right}
  defp of_pattern({left, right}, path, stack, context) do
    of_tuple([left, right], path, stack, context)
  end

  # left = right
  defp of_pattern({:=, _meta, [_, _]} = match, path, stack, context) do
    {precise?, matches, version, var} =
      match
      |> unpack_match([])
      |> Enum.split_while(&(not is_versioned_var(&1)))
      |> case do
        {matches, []} ->
          {version, var} = match_var()
          {true, matches, version, var}

        {pre, [{_, meta, _} = var | post]} ->
          version = Keyword.fetch!(meta, :version)
          {not is_map_key(context.vars, version), pre ++ post, version, var}
      end

    # Pass the current path to build the current var
    context = of_var(var, version, path, context)
    root = %{root: {:var, version}, expr: match}

    {precise?, static, dynamic, context} =
      Enum.reduce(matches, {precise?, [], [{:var, version}], context}, fn
        pattern, {precise?, static, dynamic, context} ->
          {type, pattern_precise?, context} = of_pattern(pattern, [root], stack, context)
          precise? = precise? and pattern_precise?

          if is_descr(type) do
            {precise?, [type | static], dynamic, context}
          else
            {precise?, static, [type | dynamic], context}
          end
      end)

    return =
      if static == [] do
        {:intersection, dynamic}
      else
        {:intersection, [Enum.reduce(static, &opt_intersection/2) | dynamic]}
      end

    context = of_var(var, version, [%{root: return, expr: match}], context)
    {return, precise?, context}
  end

  # %Struct{...}
  defp of_pattern({:%, meta, [struct, {:%{}, _, args}]}, path, stack, context)
       when is_atom(struct) do
    {info, context} = Of.struct_info(struct, :pattern, meta, stack, context)

    if info do
      {pairs, {precise?, context}} =
        Enum.map_reduce(args, {true, context}, fn {key, value}, {precise?, context} ->
          {value_type, value_precise?, context} =
            of_pattern(value, [{:key, key} | path], stack, context)

          context =
            if Enum.any?(info, &(&1.field == key)) do
              context
            else
              Of.unknown_struct_field(struct, key, :pattern, meta, stack, context)
            end

          # TODO: We need to assume that these are dynamic until we have typed structs.
          {{key, value_type}, {precise? and value_precise?, context}}
        end)

      pairs = Map.new(pairs)
      term = term()
      static = [__struct__: {atom([struct]), false}]
      dynamic = []

      {static, dynamic} =
        Enum.reduce(info, {static, dynamic}, fn %{field: field}, {static, dynamic} ->
          case pairs do
            %{^field => value_type} when is_descr(value_type) ->
              {[{field, {value_type, false}} | static], dynamic}

            %{^field => value_type} ->
              {static, [{field, value_type} | dynamic]}

            _ ->
              {[{field, {term, false}} | static], dynamic}
          end
        end)

      if dynamic == [] do
        {closed_map(static), precise?, context}
      else
        {{:closed_map, static, dynamic}, precise?, context}
      end
    else
      context =
        Enum.reduce(args, context, fn {key, value}, context ->
          {_, _, context} = of_pattern(value, [{:key, key} | path], stack, context)
          context
        end)

      {error_type(), false, context}
    end
  end

  # %var{...}
  defp of_pattern({:%, _, [{name, _, ctx} = var, {:%{}, _, args}]}, path, stack, context)
       when is_atom(name) and is_atom(ctx) and name != :_ do
    {var, precise?, context} = of_pattern(var, [{:key, :__struct__} | path], stack, context)
    dynamic = [__struct__: {:intersection, [atom(), var]}]
    of_open_map(args, precise?, [], dynamic, path, stack, context)
  end

  # %^var{...} and %_{...}
  defp of_pattern(
         {:%, meta, [var, {:%{}, _meta2, args}]} = expr,
         path,
         stack,
         context
       ) do
    {refined, context} = of_match_var(var, atom(), expr, stack, context)

    if compatible?(refined, atom()) do
      fields = [__struct__: {refined, false}]
      precise? = match?({:_, _, _}, var) or singleton?(refined)
      of_open_map(args, precise?, fields, [], path, stack, context)
    else
      error = {:badstruct, refined, expr, context}
      {error_type(), false, error(__MODULE__, error, meta, stack, context)}
    end
  end

  # %{...}
  defp of_pattern({:%{}, _meta, args}, path, stack, context) do
    of_open_map(args, true, [], [], path, stack, context)
  end

  # <<var::bitstring>>
  defp of_pattern({:<<>>, _meta, [{:"::", _, [var, {kind, _, _}]}] = args}, _path, stack, context)
       when is_var(var) and kind in [:binary, :bitstring, :bytes, :bits] do
    {_, meta, _} = var
    version = Keyword.fetch!(meta, :version)
    new_var? = not is_map_key(context.vars, version)
    {type, _fail?, context} = Of.bitstring(args, :match, stack, context)

    # If the whole bitstring is bound to a new variable, the bitstring
    # is precise and its type follows the variable refinements.
    if new_var? do
      {{:intersection, [type, {:var, version}]}, true, context}
    else
      {type, false, context}
    end
  end

  # <<...>>>
  defp of_pattern({:<<>>, _meta, args}, _path, stack, context) do
    {type, _fail?, context} = Of.bitstring(args, :match, stack, context)
    {type, false, context}
  end

  # left ++ right
  defp of_pattern({{:., _meta1, [:erlang, :++]}, _meta2, [left, right]}, path, stack, context) do
    of_list(left, right, path, stack, context)
  end

  # {...}
  defp of_pattern({:{}, _meta, args}, path, stack, context) do
    of_tuple(args, path, stack, context)
  end

  # ^var
  defp of_pattern({:^, _meta, [{_, meta, _} = var]}, reverse_path, _stack, context) do
    version = Keyword.fetch!(meta, :version)
    context = Of.conditional_var(version, context)

    case Enum.reverse(reverse_path) do
      [%{root: :key} | _] ->
        {Of.var(var, context), false, context}

      path ->
        precise? = singleton?(context.vars[version].type)
        {{:var, version}, precise?, of_shared_var(var, version, true, path, context)}
    end
  end

  # var (includes underscores)
  defp of_pattern({name, meta, ctx} = var, path, _stack, context)
       when is_atom(name) and is_atom(ctx) do
    version = Keyword.fetch!(meta, :version)
    {{:var, version}, not is_map_key(context.vars, version), of_var(var, version, path, context)}
  end

  defp is_versioned_var({name, _meta, ctx}) when is_atom(name) and is_atom(ctx) and name != :_,
    do: true

  defp is_versioned_var(_), do: false

  defp of_var(var, version, reverse_path, context) do
    of_shared_var(var, version, false, Enum.reverse(reverse_path), Of.declare_var(var, context))
  end

  defp of_shared_var(var, version, pinned, path, %{pattern_info: pattern_info} = context)
       when is_list(pattern_info) do
    [%{root: root, expr: expr} | path] = path
    node = path_node(root, var, expr, path)
    context = %{context | pattern_info: [{version, pinned, node} | pattern_info]}

    case root do
      {:arg, _} ->
        context

      {:var, other} ->
        context = Of.track_var(version, [other], [node], context)
        Of.track_var(other, [version], [], context)

      _ ->
        Of.track_var(version, [], [node], context)
    end
  end

  @compile {:inline, path_node: 4}
  defp path_node(root, var, expr, path) do
    %{root: root, var: var, expr: expr, path: path}
  end

  defp of_open_map(args, precise?, static, dynamic, path, stack, context) do
    {precise?, static, dynamic, context} =
      Enum.reduce(args, {precise?, static, dynamic, context}, fn
        {key, value}, {precise?, static, dynamic, context} when is_atom(key) ->
          {value_type, value_precise?, context} =
            of_pattern(value, [{:key, key} | path], stack, context)

          precise? = precise? and value_precise?

          if is_descr(value_type) do
            {precise?, [{key, {value_type, false}} | static], dynamic, context}
          else
            {precise?, static, [{key, value_type} | dynamic], context}
          end

        {key, value}, {_precise?, static, dynamic, context} ->
          {key_type, _, context} = of_pattern(key, [%{root: :key, expr: key}], stack, context)
          true = is_descr(key_type)

          {_value_type, _precise?, context} =
            of_subpattern(value, [{:domain, key_type} | path], stack, context)

          # A domain key cannot restrict the map in any way,
          # because we are matching only on one possible value
          # and we cannot assert anything about any of the others.
          {false, static, dynamic, context}
      end)

    case dynamic do
      [] -> {open_map(static), precise?, context}
      _ -> {{:open_map, static, dynamic}, precise?, context}
    end
  end

  defp of_tuple(args, path, stack, context) do
    {_index, precise?, static?, entries, context} =
      Enum.reduce(args, {0, true, true, [], context}, fn arg,
                                                         {index, precise?, static?, acc, context} ->
        {type, elem_precise?, context} = of_pattern(arg, [{:elem, index} | path], stack, context)
        precise? = precise? and elem_precise?
        static? = static? and is_descr(type)
        {index + 1, precise?, static?, [type | acc], context}
      end)

    case static? do
      true -> {tuple(Enum.reverse(entries)), precise?, context}
      false -> {{:tuple, Enum.reverse(entries)}, precise?, context}
    end
  end

  # [] ++ []
  defp of_list([], [], _path, _stack, context) do
    {empty_list(), true, context}
  end

  # [] ++ suffix
  defp of_list([], suffix, path, stack, context) do
    of_pattern(suffix, path, stack, context)
  end

  # [prefix | suffix]
  defp of_list([prefix], suffix, path, stack, context) when is_var(prefix) and is_var(suffix) do
    {suffix_type, suffix_precise?, context} =
      of_pattern(suffix, [:tail | path], stack, context)

    context = annotate_list_subpattern(suffix, context)

    {prefix_type, prefix_precise?, context} =
      of_subpattern(prefix, [:head | path], stack, context)

    context = annotate_list_subpattern(prefix, context)

    type =
      if is_descr(prefix_type) and is_descr(suffix_type) do
        non_empty_list(prefix_type, suffix_type)
      else
        {:non_empty_list, [prefix_type], suffix_type}
      end

    {type, prefix_precise? and suffix_precise?, context}
  end

  # [prefix1, prefix2, prefix3], [prefix1, prefix2 | suffix]
  defp of_list(prefix, suffix, path, stack, context) do
    {suffix_type, _precise?, context} = of_subpattern(suffix, [:tail | path], stack, context)

    {static, dynamic, context} =
      Enum.reduce(prefix, {[], [], context}, fn arg, {static, dynamic, context} ->
        {type, _precise?, context} = of_subpattern(arg, [:head | path], stack, context)

        if is_descr(type) do
          {[type | static], dynamic, context}
        else
          {static, [type | dynamic], context}
        end
      end)

    type =
      case {static, dynamic} do
        {static, []} when is_descr(suffix_type) ->
          non_empty_list(Enum.reduce(static, &opt_union/2), suffix_type)

        {[], dynamic} ->
          {:non_empty_list, dynamic, suffix_type}

        {static, dynamic} ->
          {:non_empty_list, [Enum.reduce(static, &opt_union/2) | dynamic], suffix_type}
      end

    {type, false, context}
  end

  defp list_subpattern?(version, context) do
    is_map_key(context.subpatterns, {:list, version})
  end

  defp annotate_list_subpattern({name, meta, _}, context) do
    if name != :_ do
      put_in(context.subpatterns[{:list, Keyword.fetch!(meta, :version)}], true)
    else
      context
    end
  end

  # These cases don't need to store information because they have no intersection
  defp of_subpattern(arg, path, stack, context)
       when is_number(arg) or is_binary(arg) or is_atom(arg) or arg == [] or is_var(arg) do
    of_pattern(arg, path, stack, context)
  end

  defp of_subpattern(arg, path, stack, %{subpatterns: subpatterns} = context) do
    key = map_size(subpatterns)
    context = %{context | subpatterns: Map.put(subpatterns, key, nil)}
    {type, precise?, context} = of_pattern(arg, [{:subpattern, key} | path], stack, context)
    {type, precise?, put_in(context.subpatterns[key], of_pattern_tree(type, stack, context))}
  end

  ## Guards
  #
  # Whenever we have a or/orelse, we need to build multiple environments
  # and we only preserve intersections of those environments. However,
  # when building those environments, domain checks are always passed
  # upstream, except when they are on the right-side of `orelse`.
  #
  # Therefore, in addition to `conditional_vars`, we have to track:
  #
  # 1. Should we process type checks? We always do so at the root of guards.
  #    Inside or/orelse, we also need to check the environments.
  #
  # 2. Should we process domain checks? We always process it, except that, if
  #    on the right-side of orelse, it is only kept if it is shared across
  #    the environment vars.

  @atom_true atom([true])
  @atom_false atom([false])

  defp of_guards([], changed, _vars, _tag, stack, context) do
    context = of_changed(Map.to_list(changed), stack, context)
    {true, false, context}
  end

  defp of_guards([true], changed, _vars, _tag, stack, context) do
    context = of_changed(Map.to_list(changed), stack, context)
    {true, false, context}
  end

  defp of_guards(guards, changed, vars, tag, stack, context) do
    stack = %{stack | reverse_arrow: {:except_none, nil}}

    context =
      init_pattern_info(context, %{
        parent_version: nil,
        vars: vars,
        subpatterns_vars: %{},
        changed: changed
      })

    {precise?, errored?, context} = of_guards(guards, tag, stack, context)
    {%{vars: vars, changed: changed}, context} = pop_pattern_info(context)
    context = of_changed(Map.to_list(changed), stack, context)
    {is_map(vars) and precise?, errored?, context}
  end

  defp of_guards([guard], tag, stack, context) do
    {type, context} = of_guard(guard, stack, context)
    maybe_badguard(type, guard, tag, stack, context)
  end

  defp of_guards(guards, tag, stack, context) do
    %{vars: vars, conditional_vars: conditional_vars} = context

    {vars_conds, {precise?, errored?, context}} =
      Enum.map_reduce(guards, {true, true, context}, fn guard, {precise?, errored?, context} ->
        context = %{context | vars: vars, conditional_vars: {vars, %{}}}
        {type, context} = of_guard(guard, stack, context)

        {guard_precise?, guard_errored?, context} =
          maybe_badguard(type, guard, tag, stack, context)

        %{vars: vars, conditional_vars: {_, cond_vars}} = context
        {{vars, cond_vars}, {guard_precise? and precise?, guard_errored? and errored?, context}}
      end)

    expr = Enum.reduce(guards, {:_, [], []}, &{:when, [], [&2, &1]})

    context = %{
      context
      | vars: Map.merge(vars, context.pattern_info.subpatterns_vars),
        conditional_vars: conditional_vars
    }

    {precise? and Of.all_same_conditional_vars?(vars_conds), errored?,
     Of.reduce_conditional_vars(vars_conds, expr, stack, context)}
  end

  defp update_parent_version(parent_version, %{pattern_info: pattern_info} = context) do
    {pattern_info.parent_version,
     %{context | pattern_info: %{pattern_info | parent_version: parent_version}}}
  end

  defp maybe_badguard(type, guard, tag, stack, context) do
    case booleaness(type) do
      :maybe_both ->
        {false, false, context}

      {true, maybe_or_always} ->
        {maybe_or_always == :always, false, context}

      _false_tuple_or_none ->
        error = {:badguard, tag, guard, type, context}
        {false, true, error(__MODULE__, error, stack.meta, stack, context)}
    end
  end

  defp of_guard(guard, stack, context) do
    of_guard(guard, @atom_true, guard, stack, context)
  end

  # :atom
  def of_guard(atom, _expected, _expr, _stack, context) when is_atom(atom) do
    {atom([atom]), context}
  end

  # 12
  def of_guard(literal, _expected, _expr, _stack, context) when is_integer(literal) do
    {integer(), context}
  end

  # 1.2
  def of_guard(literal, _expected, _expr, _stack, context) when is_float(literal) do
    {float(), context}
  end

  # "..."
  def of_guard(literal, _expected, _expr, _stack, context) when is_binary(literal) do
    {binary(), context}
  end

  # []
  def of_guard([], _expected, _expr, _stack, context) do
    {empty_list(), context}
  end

  # [expr, ...]
  def of_guard(list, _expected, expr, stack, context) when is_list(list) do
    {prefix, suffix} = unpack_list(list, [])

    {prefix, context} =
      Enum.map_reduce(prefix, context, &of_guard(&1, term(), expr, stack, &2))

    {suffix, context} = of_guard(suffix, term(), expr, stack, context)
    {non_empty_list(Enum.reduce(prefix, &opt_union/2), suffix), context}
  end

  # {left, right}
  def of_guard({left, right}, expected, expr, stack, context) do
    of_guard({:{}, [], [left, right]}, expected, expr, stack, context)
  end

  # %Struct{...}
  def of_guard({:%, meta, [module, {:%{}, _, args}]} = struct, expected, _expr, stack, context)
      when is_atom(module) do
    fun = &of_guard(&1, &2, struct, &3, &4)
    Of.struct_instance(module, args, expected, meta, stack, context, fun)
  end

  # %{...}
  def of_guard({:%{}, _meta, args}, expected, expr, stack, context) do
    Of.closed_map(args, expected, stack, context, &of_guard(&1, &2, expr, &3, &4))
  end

  # <<>>
  def of_guard({:<<>>, _meta, args}, _expected, _expr, stack, context) do
    {type, fail?, context} = Of.bitstring(args, :guard, stack, context)

    # Building binaries may fail depending on the values
    context = if fail?, do: guard_may_fail(stack, context), else: context
    {type, context}
  end

  # ^var
  def of_guard({:^, _meta, [var]}, expected, expr, stack, context) do
    # This is used by binary size, which behaves as a mixture of match and guard
    of_guard(var, expected, expr, stack, context)
  end

  # {...}
  def of_guard({:{}, _meta, args}, _expected, expr, stack, context) do
    {types, context} = Enum.map_reduce(args, context, &of_guard(&1, term(), expr, stack, &2))
    {tuple(types), context}
  end

  # var.field
  def of_guard({{:., _, [callee, key]}, _, []} = map_fetch, expected, expr, stack, context)
      when not is_atom(callee) do
    {type, context} = of_guard(callee, open_map([{key, {expected, false}}]), expr, stack, context)
    Of.map_fetch(map_fetch, type, key, stack, context)
  end

  # Remote
  def of_guard({{:., _, [:erlang, fun]}, _meta, args} = call, expected, _, stack, context)
      when is_atom(fun) do
    of_remote(fun, args, call, expected, stack, context)
  end

  # The only possible case right now is the rewritten :lists.member/2 checks
  def of_guard({{:., _, [mod, fun]}, _meta, args} = call, expected, _, stack, context)
      when is_atom(mod) and is_atom(fun) do
    Apply.remote(mod, fun, args, expected, call, stack, context, &of_guard/5)
  end

  def of_guard({name, _meta, var_context} = var, expected, expr, stack, context)
      when name in [:__CALLER__, :__STACKTRACE__] and is_atom(var_context) do
    Module.Types.Expr.of_expr(var, expected, expr, stack, context)
  end

  # var
  def of_guard({_, meta, _} = var, expected, expr, stack, context) when is_var(var) do
    version = Keyword.fetch!(meta, :version)

    # of_guard is also invoked inside patterns in case of bitstrings,
    # and also when vars change, so we need to deal with all possibilities
    # for pattern_info.
    case context.pattern_info do
      %{vars: vars, parent_version: parent_version, changed: changed} = pattern_info ->
        vars =
          is_map(vars) and not is_map_key(vars, version) and
            not list_subpattern?(version, context) and vars

        # Changed variables are propagated with their whole types
        changed = Map.put(changed, version, nil)
        pattern_info = %{pattern_info | vars: vars, changed: changed}
        context = %{context | pattern_info: pattern_info}

        context =
          if parent_version != nil,
            do: Of.track_var(version, [parent_version], [], context),
            else: context

        {type, _refined?, context} = Of.refine_body_var(version, expected, expr, stack, context)
        {type, context}

      list when is_list(list) ->
        node = path_node(expected, var, expr, [])
        context = Of.conditional_var(version, context)
        {Of.var(var, context), %{context | pattern_info: [{version, false, node} | list]}}

      nil ->
        {Of.var(var, context), Of.conditional_var(version, context)}
    end
  end

  defp of_compare(fun, polarity, {name, meta, _} = var, other_side, call, stack, context)
       when is_var(var) and name not in [:__CALLER__, :__STACKTRACE__] do
    version = Keyword.fetch!(meta, :version)

    # Add a new path node to the current variable
    node = path_node({:guard, fun, polarity, other_side, call}, var, call, [])
    context = Of.track_var(version, [], [node], context)

    # Make any variable on the other side propagate the change to this one
    {parent_version, context} = update_parent_version(version, context)
    {guard_type, context} = of_guard(other_side, term(), call, stack, context)

    # Revert and return parent version
    {^version, context} = update_parent_version(parent_version, context)
    {guard_type, context}
  end

  defp of_compare(_fun, _polarity, _var, other_side, call, stack, context) do
    of_guard(other_side, term(), call, stack, context)
  end

  @comp_op [:==, :"/=", :"=:=", :"=/="]

  defp of_remote(fun, [left, right] = args, call, expected, stack, context)
       when fun in @comp_op do
    with false <- Macro.quoted_literal?(left) or Macro.quoted_literal?(right),
         true <- is_var(left) or is_var(right),
         {boolean, _maybe_or_always} <- booleaness(expected),
         %{pattern_info: %{}} <- context do
      polarity =
        case boolean do
          true -> fun in [:==, :"=:="]
          false -> fun in [:"/=", :"=/="]
        end

      {left_type, context} = of_compare(fun, polarity, right, left, call, stack, context)
      {right_type, context} = of_compare(fun, polarity, left, right, call, stack, context)
      Apply.return_compare(fun, left_type, right_type, boolean(), false, call, stack, context)
    else
      _ -> Apply.remote(:erlang, fun, args, expected, call, stack, context, &of_guard/5)
    end
  end

  @dynamic_fail dynamic(atom([:fail]))

  # `x or :fail` is a pattern used in Elixir to make guards fail.
  # For example, `not is_struct(x, Foo)` checks if `Foo` is an atom
  # or fails, but in the negation case `:fail` becomes a possible
  # return type leading to a violation, we don't want. So we mark
  # `:fail` as dynamic as its whole purpose is to cause failures.
  defp of_remote(:orelse, [left, :fail], _call, expected, stack, context) do
    {type, context} = of_guard(left, expected, left, stack, context)
    {opt_union(type, @dynamic_fail), context}
  end

  defp of_remote(fun, _args, call, expected, stack, context)
       when fun in [:and, :or, :andalso, :orelse] do
    {boolean, abort_domain, always_rhs?} =
      case fun do
        :andalso -> {true, @atom_false, false}
        :orelse -> {false, @atom_true, false}
        :and -> {true, @atom_false, true}
        :or -> {false, @atom_true, true}
      end

    # If we have multiple operations in a row,
    # we unpack them into a single pass, to avoid
    # building nested conditional environments.
    [left | right] =
      case unpack_op(call, fun, []) do
        entries when fun == :orelse -> reconstruct_lists_member(entries)
        entries -> entries
      end

    # For example, if the expected type is true for andalso, then it can
    # only be true if both clauses are executed, so we know the first
    # argument has to be true and the second has to be expected.
    cond do
      is_nil(context.pattern_info) or booleaness(expected) == {boolean, :always} ->
        of_logical_all([left | right], true, expected, abort_domain, stack, context)

      right == [] ->
        of_guard(left, expected, left, stack, context)

      # We are checking if an outer operand fails, see guard_fail_operand/3
      stack.reverse_arrow == :throw_none ->
        {boolean(), of_logical_fail([left | right], fun, stack, context)}

      true ->
        cond_context = %{context | conditional_vars: {context.vars, %{}}}
        stack = %{stack | reverse_arrow: :include_none}

        # Compute the sure types, which are stored directly in the context
        {_type, context} = of_guard(left, boolean(), left, stack, context)

        # andalso/orelse may not execute the rhs, so we cannot get sure types from it
        context =
          case always_rhs? do
            true ->
              Enum.reduce(right, context, fn expr, context ->
                {_, context} = of_guard(expr, boolean(), expr, stack, context)
                context
              end)

            false ->
              context
          end

        # The sure types already discard the values in which the leftmost
        # operand fails, as those never reach the other operands, so we
        # check if the leftmost operand fails considering the sure types.
        left_context = %{context | conditional_vars: {context.vars, %{}}}
        operands = [{left, left_context} | Enum.map(right, &{&1, cond_context})]

        {type, vars_conds, precise?} =
          of_logical_cond(operands, none(), [], true, expected, stack)

        # We will be precise if all branches changed the same variable
        context =
          update_in(context.pattern_info.vars, fn
            false -> false
            vars -> precise? and vars
          end)

        {type, Of.reduce_conditional_vars(vars_conds, call, stack, context)}
    end
  end

  # We cannot track precision for lists, so we assign match variables
  # to hd/tl and refine them accordingly.
  defp of_remote(
         fun,
         [arg],
         call,
         expected,
         stack,
         context
       )
       when fun in [:hd, :tl] do
    arg_key =
      Macro.prewalk(arg, fn
        {left, meta, right} -> {left, Keyword.take(meta, [:version]), right}
        node -> node
      end)

    subpattern_key = {fun, arg_key}

    {found?, var_version, context} =
      case context.subpatterns do
        %{^subpattern_key => var_version} ->
          case context.vars do
            %{^var_version => _} -> {true, var_version, context}
            %{} -> {false, var_version, context}
          end

        %{} ->
          var_version = make_ref()
          {false, var_version, put_in(context.subpatterns[subpattern_key], var_version)}
      end

    var = match_var(var_version)

    context =
      if found? do
        context
      else
        {type, context} =
          Apply.remote(:erlang, fun, [arg], expected, call, stack, context, &of_guard/5)

        context = Of.declare_var(var, type, context)

        update_in(context.pattern_info, fn %{subpatterns_vars: subpatterns_vars} = pattern_info ->
          %{
            pattern_info
            | vars: false,
              subpatterns_vars:
                Map.put(subpatterns_vars, var_version, Map.fetch!(context.vars, var_version))
          }
        end)
      end

    of_guard(var, expected, call, stack, context)
  end

  defp of_remote(fun, args, call, expected, stack, context) do
    {type, context} =
      Apply.remote(:erlang, fun, args, expected, call, stack, context, &of_guard/5)

    {type, guard_fail(fun, args, type, stack, context)}
  end

  defp unpack_op({{:., _, [_mod, fun]}, _, [left, right]}, fun, acc) do
    unpack_op(left, fun, unpack_op(right, fun, acc))
  end

  defp unpack_op(other, _fun, acc) do
    [other | acc]
  end

  # Reconstruct left in right operations but only when the right-side is a literal.
  # When the right-side is not a literal, we need to track dependencies between
  # left and right-side, which is currently not done for the `:lists.member/2` handling.
  defp reconstruct_lists_member([head | tail]) do
    with {{:., dot_meta, [:erlang, :"=:="]}, meta, [left, right]} <- head,
         true <- Macro.quoted_literal?(right),
         false <- data_size_op?(left),
         {[_ | _] = entries, tail} <- reconstruct_lists_member(tail, left, []) do
      in_args = [left, [right | entries]]
      [{{:., dot_meta, [:lists, :member]}, meta, in_args} | reconstruct_lists_member(tail)]
    else
      _ -> [head | reconstruct_lists_member(tail)]
    end
  end

  defp reconstruct_lists_member([]), do: []

  defp reconstruct_lists_member(list, left, acc) do
    with [{{:., _, [:erlang, :"=:="]}, _, [^left, right]} | tail] <- list,
         true <- Macro.quoted_literal?(right) do
      reconstruct_lists_member(tail, left, [right | acc])
    else
      _ -> {Enum.reverse(acc), list}
    end
  end

  defp data_size_op?({{:., _, [:erlang, op]}, _, [_]})
       when op in [:length, :tuple_size, :map_size],
       do: true

  defp data_size_op?(_),
    do: false

  defp of_logical_all([head], disjoint?, expected, to_abort, stack, context) do
    {type, context} = of_guard(head, expected, head, stack, context)

    case disjoint? do
      true -> {type, context}
      false -> {opt_union(to_abort, type), context}
    end
  end

  defp of_logical_all([head | tail], disjoint?, expected, to_abort, stack, context) do
    {type, context} = of_guard(head, expected, head, stack, context)
    disjoint? = disjoint? and disjoint?(type, to_abort)
    of_logical_all(tail, disjoint?, expected, to_abort, stack, context)
  end

  # Returns the union of the operands types, their variables, and if
  # the result is precise. We are precise if all operands changed the
  # same variables and no operand but the last may fail, as operands
  # after it would not run for some values. Once we know we are not
  # precise, we no longer check if the operands may fail.
  defp of_logical_cond([{head, context} | tail], acc_type, acc_vars, precise?, expected, stack) do
    precise? = precise? and (tail == [] or not guard_fail_operand(head, stack, context))

    {type, %{vars: vars, conditional_vars: {_, cond_vars}} = context} =
      of_guard(head, expected, head, stack, context)

    # The operand may have marked the guard as imprecise (see guard_may_fail/2)
    precise? =
      precise? and context.pattern_info.vars != false and
        case acc_vars do
          [{_, ^cond_vars} | _] -> true
          [] -> true
          _ -> false
        end

    acc_vars = [{vars, cond_vars} | acc_vars]
    of_logical_cond(tail, opt_union(acc_type, type), acc_vars, precise?, expected, stack)
  end

  defp of_logical_cond([], acc_type, acc_vars, precise?, _expected, _stack) do
    {acc_type, acc_vars, precise?}
  end

  ## Guard failures
  #
  # Once a guard fails (raises), the whole guard fails. This means that in
  # `a orelse b`, `b` only runs when `a` returns false, which is not the same
  # as `a` not returning true. So when analyzing or/and conditionals, we check
  # if each operand, except the last, may fail, as the operands after it do not
  # run for the values it fails on.
  #
  # To check if an operand fails, we type it with an expected boolean and the
  # `:throw_none` reverse arrow. An expected boolean does not prune the domain
  # of the functions it calls, so if any variable is refined, it is because it
  # may be outside of the domain of some function, which throws (see
  # `Of.refine_body_var/5`). Operands which are not booleans are also refined
  # and therefore fail. Failures that depend on values throw in `guard_fail/5`.
  #
  # Failures that depend on values cannot be represented by types, so they
  # also make the whole guard imprecise, regardless of the operand they are in.

  # Guard functions which accept any term
  @term_domain [:==, :"/=", :"=:=", :"=/=", :<, :>, :"=<", :>=] ++
                 [:is_atom, :is_binary, :is_bitstring, :is_boolean, :is_float, :is_function] ++
                 [:is_integer, :is_list, :is_map, :is_number, :is_pid, :is_port] ++
                 [:is_reference, :is_tuple]

  defp guard_may_fail(%{reverse_arrow: :throw_none}, _context), do: throw(:guard_fail)

  defp guard_may_fail(_stack, %{pattern_info: %{vars: vars}} = context) when vars != false,
    do: put_in(context.pattern_info.vars, false)

  defp guard_may_fail(_stack, context), do: context

  defp guard_fail(fun, args, type, stack, context) do
    case fail_on_value?(fun, args) do
      true -> guard_may_fail(stack, context)
      false -> context
      :float -> if float_type?(type), do: guard_may_fail(stack, context), else: context
    end
  end

  # Guard functions which may fail even when their arguments are within their
  # domain (such as `div(x, 0)`). All others only fail outside of their domain,
  # except `xor/2`, which we list because it does not have a signature.
  #
  # Arithmetic operators only fail on floats (such as on overflow or when
  # converting large integers to floats), so they return `:float` and we
  # check if their return type, which is a float if any argument is, may
  # be a float.
  #
  # `map_get/2` only refines the map to have the key when the key is an atom
  # (see `Apply.remote_domain/7`), otherwise it fails depending on whether
  # the key is in the map.
  defp fail_on_value?(:element, [index, _]), do: not (is_integer(index) and index > 0)
  defp fail_on_value?(:is_function, [_, arity]), do: not (is_integer(arity) and arity >= 0)
  defp fail_on_value?(:map_get, [key, _]), do: not is_atom(key)
  defp fail_on_value?(op, [_]) when op in [:+, :-], do: false
  defp fail_on_value?(op, [_, _]) when op in [:+, :-, :*], do: :float
  defp fail_on_value?(op, [_, divisor]) when op in [:div, :rem], do: not nonzero?(divisor)
  defp fail_on_value?(op, [_, shift]) when op in [:bsl, :bsr], do: not is_integer(shift)
  defp fail_on_value?(:/, _args), do: true
  defp fail_on_value?(:binary_part, _args), do: true
  defp fail_on_value?(:float, _args), do: true
  defp fail_on_value?(:xor, _args), do: true
  defp fail_on_value?(_fun, _args), do: false

  defp nonzero?(integer) when is_integer(integer), do: integer != 0
  defp nonzero?({:-, _, [integer]}) when is_integer(integer), do: integer != 0
  defp nonzero?(_), do: false

  # If the guard is already imprecise, there is no need to check
  defp guard_fail_operand(_operand, _stack, %{pattern_info: %{vars: false}}), do: false

  # Calls on variables and literals with term domains cannot fail,
  # such as `is_integer(x)` and `x == 1`, so we skip typing them
  defp guard_fail_operand({{:., _, [:erlang, fun]}, _, args} = operand, stack, context) do
    cond do
      fail_on_value?(fun, args) == true ->
        true

      fun in @term_domain and Enum.all?(args, &(is_var(&1) or Macro.quoted_literal?(&1))) ->
        false

      true ->
        guard_fail_typing(operand, stack, context)
    end
  end

  defp guard_fail_operand(operand, stack, context) do
    guard_fail_typing(operand, stack, context)
  end

  defp guard_fail_typing(operand, stack, context) do
    # We mark the guard as imprecise, so we don't check nested operands
    context = put_in(context.pattern_info.vars, false)
    stack = %{stack | reverse_arrow: :throw_none}
    of_guard(operand, boolean(), operand, stack, context)
    false
  catch
    :guard_fail -> true
  end

  # Checks the operands of an or/and conditional while checking if an
  # outer operand fails. Each operand runs only if the previous ones
  # returned true (andalso) or false (orelse), so we refine them so.
  defp of_logical_fail(operands, fun, stack, context) do
    refine_stack = %{stack | reverse_arrow: :include_none}

    Enum.reduce(operands, context, fn operand, context ->
      of_guard(operand, boolean(), operand, stack, context)

      case fun do
        :andalso -> elem(of_guard(operand, @atom_true, operand, refine_stack, context), 1)
        :orelse -> elem(of_guard(operand, @atom_false, operand, refine_stack, context), 1)
        _ -> context
      end
    end)
  end

  ## Helpers

  def format_diagnostic({:badstruct, type, expr, context}) do
    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          expected an atom as struct name:

              #{expr_to_string(expr) |> indent(4)}

          got type:

              #{to_quoted_string(type) |> indent(4)}
          """,
          format_traces(traces)
        ])
    }
  end

  def format_diagnostic({:badguard, info, guard, type, context}) do
    {expr, message, hints} =
      with {{:case, meta, expr, type}, _} <- info,
           {:case, op} <- meta[:type_check],
           true <- op in [:||, :!, :"!!", :&&, :if, :unless] do
        {message, hints} = conditional_message(op, true, expr, type)
        {expr, message, hints}
      else
        _ ->
          {guard,
           """
           this guard will never succeed:

               #{expr_to_string(guard) |> indent(4)}

           because it returns type:

               #{to_quoted_string(type) |> indent(4)}
           """, []}
      end

    traces = collect_traces(expr, context)

    %{
      details: %{typing_traces: traces},
      message: IO.iodata_to_binary([message, format_traces(traces), format_hints(hints)])
    }
  end

  def format_diagnostic({:badvar, old_type, new_type, var, context}) do
    traces = collect_traces(var, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          incompatible types assigned to #{format_var(var)}:

              #{to_quoted_string(old_type)} !~ #{to_quoted_string(new_type)}
          """,
          format_traces(traces)
        ])
    }
  end

  def format_diagnostic(
        {:redundant, {{:def, kind, fun, _}, args, guards}, _expected, types, previous, _context}
      ) do
    call = Enum.reduce(guards, {fun, [], args}, &{:when, [], [&2, &1]})

    %{
      message:
        IO.iodata_to_binary([
          """
          the following clause is redundant:

              #{expr_to_string({kind, [], [call]}) |> indent(4)}

          it has type:

              #{args_to_quoted_string(types) |> indent(4)}

          previous clauses have already matched on the following types:

              #{previous_to_string(previous)}
          """
        ])
    }
  end

  def format_diagnostic({:redundant, {info, args}, expected, _types, previous, context}) do
    {to_trace, message, hints} =
      with {_op, meta, expr, type} <- info,
           true <- previous_subtype?(expected, previous) do
        case meta[:type_check] do
          {:case, op} when op in [:||, :!, :"!!", :&&, :if, :unless] ->
            {message, hints} = conditional_message(op, false, expr, type)
            {expr, message, hints}

          _ ->
            {args,
             """
             the following clause cannot match because the previous clauses already matched all possible values:

                 #{args_to_string(args) |> indent(4)} ->

             it attempts to match on the result of:

                 #{expr_to_string(expr) |> indent(4)}

             which has the already matched type:

                 #{to_quoted_string(type) |> indent(4)}
             """, []}
        end
      else
        _ ->
          {args,
           """
           the following clause is redundant:

               #{args_to_string(args) |> indent(4)} ->

           previous clauses have already matched on the following types:

               #{previous_to_string(previous)}
           """, []}
      end

    traces = collect_traces(to_trace, context)

    %{
      details: %{typing_traces: traces},
      message: IO.iodata_to_binary([message, format_traces(traces), format_hints(hints)])
    }
  end

  def format_diagnostic({:badmatch, _meta, pattern, context}) do
    traces = collect_traces(pattern, context)

    %{
      details: %{typing_traces: traces},
      message:
        IO.iodata_to_binary([
          """
          the following pattern will never match:

              #{expr_to_string(pattern) |> indent(4)}
          """,
          format_traces(traces)
        ])
    }
  end

  # $ type tag = head_pattern() or match_pattern()
  #
  # $ typep head_pattern =
  #     {{:def, kind, fun, types}, args, guards} or
  #     {{:case, meta, expr, type}, [arg]} or
  #     {{:try_else | :with_else, type}, [arg]} or
  #     {:for_reduce | :receive | :try_catch | :fn, [arg]}
  #
  # $ typep match_pattern =
  #     {:with or :for or :match, pattern, type}
  def format_diagnostic({:badpattern, meta, index, tag, context}) do
    case badpattern(tag, index) do
      {to_trace, message, hints} ->
        traces = collect_traces(to_trace, context)

        hints =
          case Keyword.get(meta, :type_check) do
            {:impl, _} = impl -> [impl | hints]
            _ -> hints
          end

        %{
          details: %{typing_traces: traces},
          message: IO.iodata_to_binary([message, format_traces(traces), format_hints(hints)])
        }

      nil ->
        nil
    end
  end

  defp badpattern({{:def, _kind, _fun, types}, args, _guards}, index) when is_integer(index) do
    arg = Enum.fetch!(args, index)
    type = Enum.fetch!(types, index)

    if type == dynamic() do
      {arg,
       """
       the #{integer_to_ordinal(index + 1)} pattern in clause will never match:

           #{expr_to_string(arg) |> indent(4)}
       """, []}
    else
      # This can only happen in protocol implementations for now
      {arg,
       """
       the #{integer_to_ordinal(index + 1)} pattern in clause is incompatible with its expected type:

           #{expr_to_string(arg) |> indent(4)}

       because it is expected to receive type:

           #{to_quoted_string(type) |> indent(4)}
       """, [{:dead_code, "this clause"}]}
    end
  end

  defp badpattern({{:case, meta, expr, type}, args}, _index) do
    case meta[:type_check] do
      {:case, op} when op in [:and, :or] and args == [false] ->
        if booleaness(type) == :none do
          message = """
          the left side of "#{op}" is incompatible with its expected type:

              #{expr_to_string({op, [], [expr, {:..., [], []}]}) |> indent(4)}

          it is expected to be a boolean but it has type:

              #{to_quoted_string(type) |> indent(4)}
          """

          {expr, message, []}
        else
          {message, hints} = conditional_message(op, true, expr, type)
          {expr, message, hints}
        end

      # If the left side is not a boolean, both false and true clauses
      # fail, but it is reported only once (by the false clause above)
      {:case, op} when op in [:and, :or] and args == [true] ->
        if booleaness(type) == :none do
          nil
        else
          {message, hints} = conditional_message(op, false, expr, type)
          {expr, message, hints}
        end

      # Boolean expressions given to `if`, `unless`, `!`, `and`, and `or`
      # are optimized to match on false and true
      {:case, op} when args in [[false], [true]] ->
        {message, hints} = conditional_message(op, args == [false], expr, type)
        {expr, message, hints}

      {:case, _op} ->
        message = """
        the following conditional expression:

            #{expr_to_string(expr) |> indent(4)}

        will always evaluate to:

            #{to_quoted_string(type) |> indent(4)}
        """

        {expr, message, []}

      _ ->
        {args,
         """
         the following clause is incompatible with its expected type:

             #{args_to_string(args) |> indent(4)} ->

         because it attempts to match on the result of:

             #{expr_to_string(expr) |> indent(4)}

         which has type:

             #{to_quoted_string(type) |> indent(4)}
         """, [{:dead_code, "this clause"}]}
    end
  end

  defp badpattern({{op, type}, args}, index) when op in [:try_else, :with_else] do
    arg = fetch_head_arg!(args, index)

    {arg,
     """
     the following clause is incompatible with its expected type:

         #{args_to_string(args) |> indent(4)} ->

     it is expected to match on type:

         #{to_quoted_string(type) |> indent(4)}
     """, [{:dead_code, "this clause"}]}
  end

  defp badpattern({op, args}, index) when op in [:for_reduce, :receive, :try_catch, :fn] do
    arg = fetch_head_arg!(args, index)

    {arg,
     """
     the following pattern will never match:

         #{expr_to_string(arg) |> indent(4)}
     """, []}
  end

  defp badpattern({op, pattern, type}, _index) when op in [:match, :for, :with] do
    message =
      if type == dynamic() do
        """
        the following pattern will never match:

            #{expr_to_string(pattern) |> indent(4)}
        """
      else
        """
        the following pattern is incompatible with its expected type:

            #{expr_to_string(pattern) |> indent(4)}

        because the right side has type:

            #{to_quoted_string(type) |> indent(4)}
        """
      end

    {pattern, message, []}
  end

  # Clause heads with guards are stored as [{:when, meta, args ++ [guard]}]
  defp fetch_head_arg!([{:when, _, args}], index), do: Enum.fetch!(args, index)
  defp fetch_head_arg!(args, index), do: Enum.fetch!(args, index)

  # The message (and hints) when the left side of a boolean operator, or the
  # condition of a conditional, always evaluates to truthy (or falsy) values
  defp conditional_message(op, truthy?, expr, type) when op in [:and, :or, :&&, :||] do
    code = expr_to_string({op, [], [expr, {:..., [], []}]}) |> indent(4)
    type = to_quoted_string(type) |> indent(4)

    # The right side always executes when the left side
    # is truthy for and/&& and falsy for or/||, so the left side
    # does not contribute to the result
    if truthy? == op in [:and, :&&] do
      message = """
      the left side does not contribute to the result of "#{op}":

          #{code}

      because it always evaluates to:

          #{type}
      """

      {message, []}
    else
      message = """
      the right side of "#{op}" (shown as ... below) will never execute:

          #{code}

      because the left side always evaluates to:

          #{type}
      """

      {message, [{:dead_code, "the right side"}]}
    end
  end

  defp conditional_message(op, truthy?, expr, type) when op in [:if, :unless] do
    branch = if truthy? == (op == :if), do: "else", else: "do"

    message = """
    the "#{branch}" branch of "#{op}" will never execute because the following condition:

        #{expr_to_string(expr) |> indent(4)}

    always evaluates to:

        #{to_quoted_string(type) |> indent(4)}
    """

    {message, [{:dead_code, ~s(the "#{branch}" branch)}]}
  end

  defp conditional_message(op, truthy?, expr, type) when op in [:!, :"!!"] do
    {result, expr} =
      case op do
        :! -> {not truthy?, {:!, [], [expr]}}
        :"!!" -> {truthy?, {:!, [], [{:!, [], [expr]}]}}
      end

    message = """
    the following conditional expression:

        #{expr_to_string(expr) |> indent(4)}

    will always evaluate to #{result} because its inner expression has type:

        #{to_quoted_string(type) |> indent(4)}
    """

    {message, []}
  end

  defp args_to_string(args) do
    args
    |> Enum.map_join(", ", &expr_to_string/1)
    |> indent(4)
  end

  defp args_to_quoted_string(args) do
    args
    |> Enum.map_join(", ", &to_quoted_string/1)
    |> indent(4)
  end
end
