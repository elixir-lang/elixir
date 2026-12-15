# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Code.Formatter do
  @moduledoc false
  import Inspect.Algebra, except: [format: 2, surround: 3, surround: 4]

  @double_quote "\""
  @double_heredoc "\"\"\""
  @single_quote "'"
  @single_heredoc "'''"
  @sigil_c_double "~c\""
  @sigil_c_single "~c'"
  @sigil_c_heredoc "~c\"\"\""
  @newlines 2
  @empty empty()
  @ampersand_prec Code.Identifier.unary_op(:&) |> elem(1)

  # Operators that are composed of multiple binary operators
  @multi_binary_operators [:..//]

  # Operators that do not have space between operands
  @no_space_binary_operators [:.., :"//"]

  # Operators that do not have newline between operands (as well as => and keywords)
  @no_newline_binary_operators [:\\, :in]

  # Left associative operators that start on the next line in case of breaks (always pipes)
  @pipeline_operators [:|>, :~>>, :<<~, :~>, :<~, :<~>, :"<|>"]

  # Right associative operators that start on the next line in case of breaks
  @right_new_line_before_binary_operators [:|, :when]

  # Operators that are logical cannot be mixed without parens
  @required_parens_logical_binary_operands [:|||, :||, :or, :&&&, :&&, :and]

  # Operators with next break fits
  @next_break_fits_operators [:<-, :==, :!=, :=~, :===, :!==, :<, :>, :<=, :>=, :=, :"::"]

  # Operators that always require parens even
  # when they are their own parents as they are not semantically associative
  @required_parens_even_when_parent [:--, :---]

  # Operators that always require parens on operands
  # when they are the parent of another operator with a difference precedence
  # Most operators are listed, except comparison, arithmetic, and low precedence
  @required_parens_on_binary_operands [
    :<<<,
    :>>>,
    :|>,
    :<~,
    :~>,
    :<<~,
    :~>>,
    :<~>,
    :"<|>",
    :in,
    :"^^^",
    :"//",
    :++,
    :--,
    :+++,
    :---,
    :<>,
    :..
  ]

  @locals_without_parens [
    # Special forms
    alias: 1,
    alias: 2,
    case: 2,
    cond: 1,
    for: :*,
    import: 1,
    import: 2,
    quote: 1,
    quote: 2,
    receive: 1,
    require: 1,
    require: 2,
    try: 1,
    with: :*,

    # Kernel
    def: 1,
    def: 2,
    defp: 1,
    defp: 2,
    defguard: 1,
    defguardp: 1,
    defmacro: 1,
    defmacro: 2,
    defmacrop: 1,
    defmacrop: 2,
    defmodule: 2,
    defdelegate: 2,
    defexception: 1,
    defoverridable: 1,
    defstruct: 1,
    destructure: 2,
    raise: 1,
    raise: 2,
    reraise: 2,
    reraise: 3,
    if: 2,
    unless: 2,
    use: 1,
    use: 2,

    # Stdlib,
    defrecord: 2,
    defrecord: 3,
    defrecordp: 2,
    defrecordp: 3,

    # Testing
    assert: 1,
    assert: 2,
    assert_in_delta: 3,
    assert_in_delta: 4,
    assert_raise: 2,
    assert_raise: 3,
    assert_receive: 1,
    assert_receive: 2,
    assert_receive: 3,
    assert_received: 1,
    assert_received: 2,
    doctest: 1,
    doctest: 2,
    refute: 1,
    refute: 2,
    refute_in_delta: 3,
    refute_in_delta: 4,
    refute_receive: 1,
    refute_receive: 2,
    refute_receive: 3,
    refute_received: 1,
    refute_received: 2,
    setup: 1,
    setup: 2,
    setup_all: 1,
    setup_all: 2,
    test: 1,
    test: 2,

    # Mix config
    config: 2,
    config: 3,
    import_config: 1
  ]

  @do_end_keywords [:rescue, :catch, :else, :after]

  @doc """
  Converts the quoted expression into an algebra document.
  """
  @spec to_algebra(Macro.t(), keyword()) :: Inspect.Algebra.t()
  def to_algebra(quoted, opts \\ []) do
    state = state(opts)

    {doc, _} = block_to_algebra(quoted, state)
    doc
  end

  @doc """
  Lists all default locals without parens.
  """
  def locals_without_parens do
    @locals_without_parens
  end

  @doc """
  Checks if a function is a local without parens.
  """
  def local_without_parens?(fun, arity, locals_without_parens) do
    arity > 0 and
      Enum.any?(locals_without_parens, fn {key, val} ->
        key == fun and (val == :* or val == arity)
      end)
  end

  defp state(opts) do
    force_do_end_blocks = Keyword.get(opts, :force_do_end_blocks, false)
    locals_without_parens = Keyword.get(opts, :locals_without_parens, [])
    file = Keyword.get(opts, :file, nil)
    sigils = Keyword.get(opts, :sigils, [])
    migrate = Keyword.get(opts, :migrate, false)
    migrate_atom_interpolations = Keyword.get(opts, :migrate_atom_interpolations, migrate)
    migrate_bitstring_modifiers = Keyword.get(opts, :migrate_bitstring_modifiers, migrate)
    migrate_call_parens_on_pipe = Keyword.get(opts, :migrate_call_parens_on_pipe, migrate)
    migrate_charlists_as_sigils = Keyword.get(opts, :migrate_charlists_as_sigils, migrate)
    migrate_unless = Keyword.get(opts, :migrate_unless, migrate)
    syntax_colors = Keyword.get(opts, :syntax_colors, [])

    sigils =
      Map.new(sigils, fn {key, value} ->
        with true <- is_atom(key) and is_function(value, 2),
             name = Atom.to_charlist(key),
             true <- Enum.all?(name, &(&1 in ?A..?Z)) do
          {name, value}
        else
          _ ->
            raise ArgumentError,
                  ":sigils must be a keyword list with uppercased atoms as keys and an " <>
                    "anonymous function expecting two arguments as value, got: #{inspect(sigils)}"
        end
      end)

    %{
      force_do_end_blocks: force_do_end_blocks,
      locals_without_parens: locals_without_parens ++ locals_without_parens(),
      operand_nesting: 2,
      skip_eol: false,
      sigils: sigils,
      file: file,
      migrate_atom_interpolations: migrate_atom_interpolations,
      migrate_bitstring_modifiers: migrate_bitstring_modifiers,
      migrate_call_parens_on_pipe: migrate_call_parens_on_pipe,
      migrate_charlists_as_sigils: migrate_charlists_as_sigils,
      migrate_unless: migrate_unless,
      inspect_opts: %Inspect.Opts{syntax_colors: syntax_colors}
    }
  end

  # Comments are always followed by a line break, so they are
  # zero-width to never cause the surrounding groups to break
  defp format_comment(%{text: text} = comment) when is_binary(text) do
    %{comment | text: string(format_comment_text(text), 0)}
  end

  defp format_comment(comment), do: comment

  defp format_comment_text("#"), do: "#"
  defp format_comment_text("#!" <> rest), do: "#!" <> rest
  defp format_comment_text("##" <> rest), do: "#" <> format_comment_text("#" <> rest)
  defp format_comment_text("# " <> rest), do: "# " <> rest
  defp format_comment_text("#" <> rest), do: "# " <> rest

  defp format_comments(comments, position \\ :trailing)

  # If there is a no new line before, we can't gather all followup comments.
  defp format_comments([%{previous_eol_count: 0} = comment | comments], :trailing) do
    comment = format_comment(comment, :trailing, comments)
    comment = %{comment | previous_eol_count: @newlines}
    [comment | format_comments(comments, :trailing)]
  end

  defp format_comments([comment | comments], position) do
    comment = format_comment(comment, position, comments)
    %{line: line, next_eol_count: next_eol_count, text: doc} = comment

    {next_eol_count, comments, doc} =
      format_followup_comments(line + 1, next_eol_count, comments, doc, position)

    comment = %{comment | next_eol_count: next_eol_count, text: doc}
    [comment | format_comments(comments, position)]
  end

  defp format_comments([], _position), do: []

  defp format_followup_comments(line, _, [%{line: line} = comment | comments], doc, position)
       when comment.previous_eol_count != 0 or position == :leading do
    comment = format_comment(comment, position, comments)
    %{next_eol_count: next_eol_count, text: text} = comment
    format_followup_comments(line + 1, next_eol_count, comments, line(doc, text), position)
  end

  defp format_followup_comments(_line, next_eol_count, comments, doc, _position) do
    {next_eol_count, comments, doc}
  end

  # An end-of-line comment moved before its expression keeps its
  # previous_eol_count of 0, so add_previous_to_acc/2 keeps the
  # newlines that were before the expression
  defp format_comment(%{previous_eol_count: 0} = comment, :leading, []) do
    format_comment(%{comment | next_eol_count: 1})
  end

  defp format_comment(comment, _position, _comments), do: format_comment(comment)

  # Special AST nodes from compiler feedback

  defp quoted_to_algebra({form, meta, args} = quoted, context, state) when is_list(meta) do
    if comments = meta[:leading_comments] do
      quoted = {form, Keyword.delete(meta, :leading_comments), args}
      {doc, state} = quoted_to_algebra_without_comments(quoted, context, state)
      {prepend_comments(doc, format_comments(comments, :leading)), state}
    else
      quoted_to_algebra_without_comments(quoted, context, state)
    end
  end

  defp quoted_to_algebra({_, meta, _} = quoted, _context, state) when not is_list(meta) do
    {inspect(quoted, printable_limit: :infinity), state}
  end

  defp quoted_to_algebra(quoted, context, state) do
    quoted_to_algebra_without_comments(quoted, context, state)
  end

  defp quoted_to_algebra_without_comments(
         {{:special, :clause_args}, _meta, [args]},
         _context,
         state
       ) do
    {doc, state} = clause_args_to_algebra(args, state)
    {group(doc), state}
  end

  defp quoted_to_algebra_without_comments(
         {{:special, :bitstring_segment}, _meta, [arg, last]},
         _context,
         state
       ) do
    bitstring_segment_to_algebra({arg, -1}, state, last)
  end

  defp quoted_to_algebra_without_comments({var, _meta, var_context}, _context, state)
       when is_atom(var_context) do
    {var |> Atom.to_string() |> string() |> color_doc(:variable, state.inspect_opts), state}
  end

  defp quoted_to_algebra_without_comments({:<<>>, meta, entries}, _context, state) do
    {doc, state} =
      cond do
        meta[:closing][:leading_comments] ->
          bitstring_to_algebra(meta, entries, state)

        entries == [] ->
          {"<<>>", state}

        not interpolated?(entries) ->
          bitstring_to_algebra(meta, entries, state)

        meta[:delimiter] == ~s["""] ->
          {doc, state} =
            entries
            |> prepend_heredoc_line()
            |> interpolation_to_algebra(~s["""], state, @double_heredoc, @double_heredoc)

          {force_unfit(doc), state}

        true ->
          interpolation_to_algebra(entries, @double_quote, state, @double_quote, @double_quote)
      end

    {doc, state}
  end

  # TODO: Remove this clause on Elixir v2.0 once single-quoted charlists are removed
  defp quoted_to_algebra_without_comments(
         {{:., _, [List, :to_charlist]}, meta, [entries]} = quoted,
         context,
         state
       ) do
    cond do
      not list_interpolated?(entries) ->
        remote_to_algebra(quoted, context, state)

      meta[:delimiter] == ~s['''] ->
        {opener, quotes} = get_charlist_quotes(:heredoc, state)

        {doc, state} =
          entries
          |> prepend_heredoc_line()
          |> list_interpolation_to_algebra(quotes, state, opener, quotes)

        {force_unfit(doc), state}

      true ->
        {opener, quotes} = get_charlist_quotes({:regular, entries}, state)
        list_interpolation_to_algebra(entries, quotes, state, opener, quotes)
    end
  end

  defp quoted_to_algebra_without_comments(
         {{:., _, [:erlang, :binary_to_atom]}, _, [{:<<>>, _, entries} = bitstring, :utf8]} =
           quoted,
         context,
         state
       ) do
    cond do
      not interpolated?(entries) ->
        remote_to_algebra(quoted, context, state)

      state.migrate_atom_interpolations ->
        quoted_to_algebra(quote(do: String.to_unsafe_atom(unquote(bitstring))), context, state)

      true ->
        interpolation_to_algebra(entries, @double_quote, state, ":\"", @double_quote)
    end
  end

  # foo[bar]
  defp quoted_to_algebra_without_comments(
         {{:., _, [Access, :get]}, meta, [target, arg]},
         _context,
         state
       ) do
    {target_doc, state} = remote_target_to_algebra(target, state)

    {access_doc, state} =
      if keyword?(arg) do
        list_to_algebra(meta, arg, state)
      else
        list_to_algebra(meta, [arg], state)
      end

    {concat(target_doc, access_doc), state}
  end

  # %Foo{}
  # %name{foo: 1}
  # %name{bar | foo: 1}
  defp quoted_to_algebra_without_comments(
         {:%, _, [name, {:%{}, meta, args}]},
         _context,
         state
       ) do
    {name_doc, state} = quoted_to_algebra(name, :parens_arg, state)
    map_to_algebra(meta, name_doc, args, state)
  end

  # %{foo: 1}
  # %{foo => bar}
  # %{name | foo => bar}
  defp quoted_to_algebra_without_comments({:%{}, meta, args}, _context, state) do
    map_to_algebra(meta, @empty, args, state)
  end

  # {}
  # {1, 2}
  defp quoted_to_algebra_without_comments({:{}, meta, args}, _context, state) do
    tuple_to_algebra(meta, args, :flex_break, state)
  end

  defp quoted_to_algebra_without_comments(
         {:__block__, meta, [{left, right}]},
         _context,
         state
       ) do
    tuple_to_algebra(meta, [left, right], :flex_break, state)
  end

  # (left -> right)
  defp quoted_to_algebra_without_comments(
         {:__block__, _, [[{:->, _, _} | _] = clauses]},
         _context,
         state
       ) do
    paren_fun_to_algebra(clauses, state)
  end

  defp quoted_to_algebra_without_comments({:__block__, meta, [list]}, _context, state)
       when is_list(list) do
    case meta[:delimiter] do
      ~s['''] ->
        {opener, quotes} = get_charlist_quotes(:heredoc, state)
        string = list |> List.to_string() |> escape_heredoc(quotes)
        {opener |> concat(string) |> concat(quotes) |> force_unfit(), state}

      ~s['] ->
        string = list |> List.to_string()
        {opener, quotes} = get_charlist_quotes({:regular, [string]}, state)
        string = escape_string(string, quotes)
        {opener |> concat(string) |> concat(quotes), state}

      _other ->
        list_to_algebra(meta, list, state)
    end
  end

  defp quoted_to_algebra_without_comments({:__block__, meta, [string]}, _context, state)
       when is_binary(string) do
    if meta[:delimiter] == ~s["""] do
      string = escape_heredoc(string, ~s["""])

      {@double_heredoc
       |> concat(string)
       |> concat(@double_heredoc)
       |> color_doc(:string, state.inspect_opts)
       |> force_unfit(), state}
    else
      string = escape_string(string, @double_quote)

      {@double_quote
       |> concat(string)
       |> concat(@double_quote)
       |> color_doc(:string, state.inspect_opts), state}
    end
  end

  defp quoted_to_algebra_without_comments({:__block__, meta, [atom]}, _context, state)
       when is_atom(atom) do
    {atom_to_algebra(atom, meta, state.inspect_opts), state}
  end

  defp quoted_to_algebra_without_comments({:__block__, meta, [integer]}, _context, state)
       when is_integer(integer) do
    {Keyword.fetch!(meta, :token) |> integer_to_algebra(state.inspect_opts), state}
  end

  defp quoted_to_algebra_without_comments({:__block__, meta, [float]}, _context, state)
       when is_float(float) do
    {Keyword.fetch!(meta, :token) |> float_to_algebra(state.inspect_opts), state}
  end

  # (unquote_splicing(...))
  defp quoted_to_algebra_without_comments(
         {:__block__, _meta, [{:unquote_splicing, meta, [_] = args}]},
         context,
         state
       ) do
    {doc, state} = local_to_algebra(:unquote_splicing, meta, args, context, state)
    {wrap_in_parens(doc), state}
  end

  defp quoted_to_algebra_without_comments({:__block__, _meta, [arg]}, context, state) do
    quoted_to_algebra(arg, context, state)
  end

  defp quoted_to_algebra_without_comments({:__block__, _meta, []}, _context, state) do
    {color_doc("nil", nil, state.inspect_opts), state}
  end

  defp quoted_to_algebra_without_comments({:__block__, _meta, args} = block, _context, state)
       when is_list(args) do
    {block, state} = block_to_algebra(block, state)
    {surround("(", block, ")"), state}
  end

  defp quoted_to_algebra_without_comments({:__aliases__, _meta, [head | tail]}, context, state) do
    {doc, state} =
      if is_atom(head) do
        {Atom.to_string(head), state}
      else
        quoted_to_algebra_with_parens_if_operator(head, context, state)
      end

    {Enum.reduce(tail, doc, &concat(&2, "." <> Atom.to_string(&1)))
     |> color_doc(:atom, state.inspect_opts), state}
  end

  # &1
  # &local(&1)
  # &local/1
  # &Mod.remote/1
  # & &1
  # & &1 + &2
  defp quoted_to_algebra_without_comments({:&, _, [arg]}, context, state) do
    capture_to_algebra(arg, context, state)
  end

  defp quoted_to_algebra_without_comments({:@, meta, [arg]}, context, state) do
    module_attribute_to_algebra(meta, arg, context, state)
  end

  # not(left in right)
  # left not in right
  defp quoted_to_algebra_without_comments(
         {:not, meta, [{:in, _, [left, right]}]},
         context,
         state
       ) do
    binary_op_to_algebra(:in, "not in", meta, left, right, context, state)
  end

  # disable migrate_call_parens_on_pipe within defmacro
  defp quoted_to_algebra_without_comments(
         {atom, _, [{:|>, _, _}, _]} = ast,
         context,
         %{migrate_call_parens_on_pipe: true} = state
       )
       when atom in [:defmacro, :defmacrop] do
    quoted_to_algebra(ast, context, %{state | migrate_call_parens_on_pipe: false})
  end

  defp quoted_to_algebra_without_comments(
         {atom, _, [{:unless, _, _}, _]} = ast,
         context,
         %{migrate_unless: true} = state
       )
       when atom in [:defmacro, :defmacrop] do
    quoted_to_algebra(ast, context, %{state | migrate_unless: false})
  end

  # rewrite unless as if!
  defp quoted_to_algebra_without_comments(
         {:unless, meta, [condition, block]},
         context,
         %{migrate_unless: true} = state
       ) do
    quoted_to_algebra({:if, meta, [negate_condition(condition), block]}, context, state)
  end

  # a |> b() |> unless(...) => a |> b() |> Kernel.!() |> unless(...)
  defp quoted_to_algebra_without_comments(
         {:|>, meta1, [{:|>, _, _} = condition, {:unless, meta2, [block]}]},
         context,
         %{migrate_unless: true} = state
       ) do
    negated_condition = {:|>, [], [condition, {{:., [], [Kernel, :!]}, [closing: []], []}]}

    quoted_to_algebra(
      {:|>, meta1, [negated_condition, {:if, meta2, [block]}]},
      context,
      state
    )
  end

  # condition |> unless(...) => negated(condition) |> unless(...)
  defp quoted_to_algebra_without_comments(
         {:|>, meta1, [condition, {:unless, meta2, [block]}]},
         context,
         %{migrate_unless: true} = state
       ) do
    quoted_to_algebra(
      {:|>, meta1, [negate_condition(condition), {:if, meta2, [block]}]},
      context,
      state
    )
  end

  # ..
  defp quoted_to_algebra_without_comments({:.., _meta, []}, context, state) do
    if context in [:no_parens_arg, :no_parens_one_arg] do
      {"(..)", state}
    else
      {"..", state}
    end
  end

  # ...
  defp quoted_to_algebra_without_comments({:..., _meta, []}, _context, state) do
    {"...", state}
  end

  # 1..2//3
  defp quoted_to_algebra_without_comments({:..//, meta, [left, middle, right]}, context, state) do
    quoted_to_algebra({:"//", meta, [{:.., meta, [left, middle]}, right]}, context, state)
  end

  defp quoted_to_algebra_without_comments({:fn, meta, [_ | _] = clauses}, _context, state) do
    anon_fun_to_algebra(clauses, state, eol?(meta, state))
  end

  defp quoted_to_algebra_without_comments({fun, meta, args}, context, state)
       when is_atom(fun) and is_list(args) do
    with :error <- maybe_sigil_to_algebra(fun, meta, args, state),
         :error <- maybe_unary_op_to_algebra(fun, meta, args, context, state),
         :error <- maybe_binary_op_to_algebra(fun, meta, args, context, state),
         do: local_to_algebra(fun, meta, args, context, state)
  end

  defp quoted_to_algebra_without_comments({_, _, args} = quoted, context, state)
       when is_list(args) do
    remote_to_algebra(quoted, context, state)
  end

  # [keyword: :list] (inner part)
  # %{:foo => :bar} (inner part)
  defp quoted_to_algebra_without_comments(list, context, state) when is_list(list) do
    many_args_to_algebra(list, state, &quoted_to_algebra(&1, context, &2))
  end

  # keyword: :list
  # key => value
  defp quoted_to_algebra_without_comments({left_arg, right_arg}, context, state) do
    {left, op, right, state} =
      if keyword_key?(left_arg) do
        {left, state} =
          case left_arg do
            {:__block__, _, [atom]} when is_atom(atom) ->
              formatted = Macro.inspect_atom(:key, atom, escape: &escape_atom/2)

              {formatted
               |> string()
               |> color_doc(:atom, state.inspect_opts), state}

            {{:., _, [:erlang, :binary_to_atom]}, _, [{:<<>>, _, entries}, :utf8]} ->
              interpolation_to_algebra(entries, @double_quote, state, "\"", "\":")
          end

        {right, state} = quoted_to_algebra(right_arg, context, state)
        {left, "", right, state}
      else
        {left, state} = quoted_to_algebra(left_arg, context, state)
        {right, state} = quoted_to_algebra(right_arg, context, state)
        left = wrap_in_parens_if_binary_operator(left, left_arg)
        {left, " =>", right, state}
      end

    # Comments before the value can only be kept above it
    # when the value starts on its own line
    {value_comments, _trailing, _right_arg} = pop_comments(right_arg, true, false)

    doc =
      concat(
        group(left),
        with_next_break_fits(next_break_fits?(right_arg, state), right, fn right ->
          right = nest(glue(op, right), 2, :break)
          if value_comments == [], do: right, else: force_unfit(right)
        end)
      )

    {doc, state}
  end

  # #PID's and #Ref's may appear on regular AST
  # Other foreign structures, such as maps and structs,
  # may appear from Macro.to_string, so we stick a limit,
  # although they won't be formatted accordingly.
  defp quoted_to_algebra_without_comments(unknown, _context, state) do
    {inspect(unknown, printable_limit: :infinity), state}
  end

  ## Blocks

  defp block_to_algebra([{:->, _, _} | _] = paren_fun, state) do
    paren_fun_to_algebra(paren_fun, state)
  end

  defp block_to_algebra({:__block__, meta, []}, state) do
    block_args_to_algebra([], formatted_trailing_comments(meta), state)
    |> prepend_block_comments(meta)
  end

  defp block_to_algebra({:__block__, meta, [_, _ | _] = args}, state) do
    block_args_to_algebra(args, formatted_trailing_comments(meta), state)
    |> prepend_block_comments(meta)
  end

  defp block_to_algebra({:__block__, meta, [_]} = block, state) do
    {trailing_comments, meta} = Keyword.pop(meta, :trailing_comments, [])

    if trailing_comments != [] do
      {:__block__, _, [arg]} = block
      {doc, state} = quoted_to_algebra({:__block__, meta, [arg]}, :block, state)
      {append_comments(doc, trailing_comments), state}
    else
      block_args_to_algebra([block], [], state)
    end
  end

  defp block_to_algebra(block, state) do
    block_args_to_algebra([block], [], state)
  end

  defp block_args_to_algebra(args, trailing_comments, state) do
    quoted_to_algebra = fn {kind, meta, _} = arg, _args, state ->
      newlines = meta[:end_of_expression][:newlines] || 1
      {doc, state} = quoted_to_algebra(arg, :block, state)
      {{doc, block_next_line(kind), newlines}, state}
    end

    {args_docs, _comments?, state} =
      quoted_to_algebra_with_comments(args, [], trailing_comments, state, quoted_to_algebra)

    case args_docs do
      [] -> {@empty, state}
      [line] -> {line, state}
      lines -> {lines |> Enum.reduce(&line(&2, &1)) |> force_unfit(), state}
    end
  end

  defp prepend_block_comments({doc, state}, meta) do
    comments = meta |> Keyword.get(:leading_comments, []) |> format_comments(:leading)
    {prepend_comments(doc, comments), state}
  end

  defp block_next_line(:@), do: @empty
  defp block_next_line(_), do: break("")

  ## Operators

  defp maybe_unary_op_to_algebra(fun, _meta, args, context, state) do
    with [arg] <- args,
         {_, _} <- Code.Identifier.unary_op(fun) do
      unary_op_to_algebra(fun, arg, context, state)
    else
      _ -> :error
    end
  end

  defp unary_op_to_algebra(op, arg, context, state) do
    {doc, state} = quoted_to_algebra(arg, force_many_args_or_operand(context, :operand), state)

    # not and ! are nestable, all others are not.
    doc =
      case arg do
        {^op, _, [_]} when op in [:!, :not] -> doc
        _ -> wrap_in_parens_if_operator(doc, arg)
      end

    # not requires a space unless the doc was wrapped in parens.
    op_string =
      if op == :not do
        "not "
      else
        Atom.to_string(op)
      end

    {color_doc(op_string, :operator, state.inspect_opts) |> concat(doc), state}
  end

  defp maybe_binary_op_to_algebra(fun, meta, args, context, state) do
    with [left, right] <- args,
         {_, _} <- augmented_binary_op(fun) do
      binary_op_to_algebra(fun, Atom.to_string(fun), meta, left, right, context, state)
    else
      _ -> :error
    end
  end

  # There are five kinds of operators.
  #
  #   1. no space binary operators, for example,  1..2
  #   2. no newline binary operators, for example, left in right
  #   3. strict newlines before a left precedent operator, for example, foo |> bar |> baz
  #   4. strict newlines before a right precedent operator, for example, foo when bar when baz
  #   5. flex newlines after the operator, for example, foo ++ bar ++ baz
  #
  # Cases 1, 2 and 5 are handled fairly easily by relying on the
  # operator precedence and making sure nesting is applied only once.
  #
  # Cases 3 and 4 are the complex ones, as it requires passing the
  # strict or flex mode around.
  defp binary_op_to_algebra(op, op_string, meta, left_arg, right_arg, context, state) do
    %{operand_nesting: nesting} = state
    binary_op_to_algebra(op, op_string, meta, left_arg, right_arg, context, state, nesting)
  end

  defp binary_op_to_algebra(op, op_string, meta, left_arg, right_arg, context, state, _nesting)
       when op in @right_new_line_before_binary_operators do
    op_info = augmented_binary_op(op)
    op_string = op_string <> " "
    left_context = left_op_context(context)
    right_context = right_op_context(context)

    operands = unwrap_right(right_arg, op, right_context, [{{:root, left_context}, left_arg}])

    fun = fn
      {{:root, context}, arg}, _args, state ->
        {doc, state} = binary_operand_to_algebra(arg, context, state, op, op_info, :left, 2)
        {{doc, @empty, 1}, state}

      {{kind, context}, arg}, _args, state ->
        {doc, state} = binary_operand_to_algebra(arg, context, state, op, op_info, kind, 0)
        doc = doc |> nest_by_length(op_string) |> force_keyword(arg)
        {{concat(op_string, doc), @empty, 1}, state}
    end

    {doc, state} = operand_to_algebra_with_comments(operands, meta, state, fun)

    if keyword?(right_arg) and context in [:parens_arg, :no_parens_arg] do
      {wrap_in_parens(doc), state}
    else
      {doc, state}
    end
  end

  defp binary_op_to_algebra(op, _, meta, left_arg, right_arg, context, state, _nesting)
       when op in @pipeline_operators do
    op_info = augmented_binary_op(op)
    left_context = left_op_context(context)
    right_context = right_op_context(context)
    pipes = unwrap_pipes(left_arg, left_context, [{{op, right_context}, right_arg}])

    fun = fn
      {{:root, context}, arg}, _args, state ->
        {doc, state} = binary_operand_to_algebra(arg, context, state, op, op_info, :left, 2)
        {{doc, @empty, 1}, state}

      {{op, context}, arg}, _args, state ->
        op_info = augmented_binary_op(op)
        op_string = Atom.to_string(op) <> " "
        {doc, state} = binary_operand_to_algebra(arg, context, state, op, op_info, :right, 0)
        {{concat(op_string, doc), @empty, 1}, state}
    end

    operand_to_algebra_with_comments(pipes, meta, state, fun)
  end

  # TODO: We can remove this workaround once we remove
  # ?rearrange_uop from the parser on v2.0.
  # (! left) in right
  # (not left) in right
  defp binary_op_to_algebra(:in, "in", meta, {op, _, [_]} = left, right, context, state, nesting)
       when op in [:not, :!] do
    left = {:__block__, [], [left]}
    binary_op_to_algebra(:in, "in", meta, left, right, context, state, nesting)
  end

  defp binary_op_to_algebra(op, op_string, meta, left_arg, right_arg, context, state, nesting) do
    op_info = augmented_binary_op(op)
    left_context = left_op_context(context)
    right_context = right_op_context(context)

    {left, state} =
      binary_operand_to_algebra(left_arg, left_context, state, op, op_info, :left, 2)

    {right, state} =
      binary_operand_to_algebra(right_arg, right_context, state, op, op_info, :right, 0)

    {op_string, right} =
      cond do
        op in @no_space_binary_operators ->
          {op_string, group(right)}

        op in @no_newline_binary_operators ->
          {" " <> op_string <> " ", group(right)}

        true ->
          eol? = eol?(meta, state) or operand_leading_comments?(right_arg)

          next_break_fits? =
            op in @next_break_fits_operators and next_break_fits?(right_arg, state) and not eol?

          {" " <> op_string,
           with_next_break_fits(next_break_fits?, right, fn right ->
             right = nest(concat(break(), right), nesting, :break)
             if eol?, do: force_unfit(right), else: right
           end)}
      end

    op_doc = color_doc(op_string, :operator, state.inspect_opts)
    doc = concat(concat(group(left), op_doc), group(right))
    {append_comments(doc, Keyword.get(meta, :trailing_comments, [])), state}
  end

  # TODO: We can remove this workaround once we remove
  # ?rearrange_uop from the parser on v2.0.
  # (! left) in right
  # (not left) in right
  defp binary_operand_to_algebra(
         {:__block__, _, [{op, _meta, [arg]}]},
         context,
         state,
         :in,
         _parent_info,
         :left,
         _nesting
       )
       when op in [:not, :!] do
    {doc, state} = unary_op_to_algebra(op, arg, context, state)
    {wrap_in_parens(doc), state}
  end

  # |> var
  # |> var()
  defp binary_operand_to_algebra(
         {var, meta, var_context},
         context,
         %{migrate_call_parens_on_pipe: true} = state,
         :|>,
         _parent_info,
         :right,
         _nesting
       )
       when is_atom(var) and is_atom(var_context) do
    operand = {var, meta, []}
    quoted_to_algebra(operand, context, state)
  end

  # |> var.fun
  # |> var.fun()
  defp binary_operand_to_algebra(
         {{:., _, [_, fun]} = call, meta, []},
         context,
         %{migrate_call_parens_on_pipe: true} = state,
         :|>,
         _parent_info,
         :right,
         _nesting
       )
       when is_atom(fun) do
    meta = Keyword.put_new_lazy(meta, :closing, fn -> [line: meta[:line]] end)
    quoted_to_algebra({call, meta, []}, context, state)
  end

  defp binary_operand_to_algebra(operand, context, state, parent_op, parent_info, side, nesting) do
    {parent_assoc, parent_prec} = parent_info

    with {op, _meta, [_left, _right]} <- operand,
         op_info = augmented_binary_op(op),
         {_assoc, prec} <- op_info do
      {leading_comments, _trailing, {op, meta, [left, right]}} =
        pop_comments(operand, true, false)

      leading_comments = format_comments(leading_comments, :leading)
      op_string = Atom.to_string(op)

      cond do
        parent_assoc == side and op == parent_op and op not in @required_parens_even_when_parent ->
          op
          |> binary_op_to_algebra(op_string, meta, left, right, context, state, nesting)
          |> prepend_binary_operand_comments(leading_comments)

        (parent_op in @required_parens_on_binary_operands and op not in @no_space_binary_operators) or
          (op in @required_parens_logical_binary_operands and
             parent_op in @required_parens_logical_binary_operands) or parent_prec > prec or
            (parent_prec == prec and parent_assoc != side) ->
          {operand, state} =
            binary_op_to_algebra(op, op_string, meta, left, right, context, state, 2)

          operand = prepend_comments(operand, leading_comments)

          if leading_comments == [] do
            {wrap_in_parens(operand), state}
          else
            {"(" |> line(operand) |> nest(2) |> line(")") |> force_unfit(), state}
          end

        true ->
          op
          |> binary_op_to_algebra(op_string, meta, left, right, context, state, 2)
          |> prepend_binary_operand_comments(leading_comments)
      end
    else
      {:&, _, [arg]}
      when not is_integer(arg) and side == :left
      when not is_integer(arg) and parent_assoc == :left and parent_prec > @ampersand_prec ->
        {doc, state} = quoted_to_algebra(operand, context, state)
        {wrap_in_parens(doc), state}

      _ ->
        quoted_to_algebra(operand, context, state)
    end
  end

  defp prepend_binary_operand_comments({doc, state}, comments) do
    {prepend_comments(doc, comments), state}
  end

  defp unwrap_pipes({op, _meta, [left, right]}, context, acc)
       when op in @pipeline_operators do
    left_context = left_op_context(context)
    right_context = right_op_context(context)
    unwrap_pipes(left, left_context, [{{op, right_context}, right} | acc])
  end

  defp unwrap_pipes(left, context, acc) do
    [{{:root, context}, left} | acc]
  end

  defp unwrap_right({op, _meta, [left, right]}, op, context, acc) do
    left_context = left_op_context(context)
    right_context = right_op_context(context)
    unwrap_right(right, op, right_context, [{{:left, left_context}, left} | acc])
  end

  defp unwrap_right(right, _op, context, acc) do
    acc = [{{:right, context}, right} | acc]
    Enum.reverse(acc)
  end

  defp operand_to_algebra_with_comments(operands, meta, state, fun) do
    {docs, comments?, state} =
      quoted_to_algebra_with_comments(operands, [], formatted_trailing_comments(meta), state, fun)

    if comments? or eol?(meta, state) do
      {docs |> Enum.reduce(&line(&2, &1)) |> force_unfit(), state}
    else
      {docs |> Enum.reduce(&glue(&2, &1)), state}
    end
  end

  ## Module attributes

  # @Foo
  # @Foo.Bar
  defp module_attribute_to_algebra(_meta, {:__aliases__, _, [_, _ | _]} = quoted, _context, state) do
    {doc, state} = quoted_to_algebra(quoted, :parens_arg, state)
    {concat(concat("@(", doc), ")"), state}
  end

  # @foo bar
  # @foo(bar)
  defp module_attribute_to_algebra(_meta, {name, call_meta, [_] = args} = expr, context, state)
       when is_atom(name) and name not in [:__block__, :__aliases__] do
    if Macro.classify_atom(name) == :identifier do
      {{call_doc, state}, wrap_in_parens?} =
        call_args_to_algebra(args, call_meta, context, :skip_unless_many_args, false, state)

      doc =
        "@#{name}"
        |> string()
        |> concat(call_doc)

      doc = if wrap_in_parens?, do: wrap_in_parens(doc), else: doc
      {doc, state}
    else
      unary_op_to_algebra(:@, expr, context, state)
    end
  end

  # @foo
  # @(foo.bar())
  defp module_attribute_to_algebra(_meta, quoted, context, state) do
    unary_op_to_algebra(:@, quoted, context, state)
  end

  ## Capture operator

  defp capture_to_algebra(integer, _context, state) when is_integer(integer) do
    {"&" <> Integer.to_string(integer), state}
  end

  defp capture_to_algebra(arg, context, state) do
    {doc, state} = capture_target_to_algebra(arg, context, state)

    case format_to_string(doc) do
      <<"&", _::binary>> -> {concat("& ", doc), state}
      <<int, _::binary>> when int in ?0..?9 -> {concat("& ", doc), state}
      _ -> {concat("&", doc), state}
    end
  end

  defp capture_target_to_algebra(
         {:/, _, [{{:., _, [target, fun]}, _, []}, {:__block__, _, [arity]}]},
         _context,
         state
       )
       when is_atom(fun) and is_integer(arity) do
    {target_doc, state} = remote_target_to_algebra(target, state)
    fun = Macro.inspect_atom(:remote_call, fun, escape: &escape_atom/2)
    {target_doc |> nest(1) |> concat(string(".#{fun}/#{arity}")), state}
  end

  defp capture_target_to_algebra(
         {:/, _, [{name, _, var_context}, {:__block__, _, [arity]}]},
         _context,
         state
       )
       when is_atom(name) and is_atom(var_context) and is_integer(arity) do
    {string("#{name}/#{arity}"), state}
  end

  defp capture_target_to_algebra(arg, context, state) do
    {doc, state} = quoted_to_algebra(arg, context, state)
    {wrap_in_parens_if_operator(doc, arg), state}
  end

  ## Calls (local, remote and anonymous)

  # expression.{arguments}
  defp remote_to_algebra({{:., _, [target, :{}]}, meta, args}, _context, state) do
    {target_doc, state} = remote_target_to_algebra(target, state)
    {call_doc, state} = tuple_to_algebra(meta, args, :break, state)
    {concat(concat(target_doc, "."), call_doc), state}
  end

  # expression.(arguments)
  defp remote_to_algebra({{:., _, [target]}, meta, args}, context, state) do
    {target_doc, state} = remote_target_to_algebra(target, state)

    {{call_doc, state}, wrap_in_parens?} =
      call_args_to_algebra(args, meta, context, :required, true, state)

    doc = concat(concat(target_doc, "."), call_doc)
    doc = if wrap_in_parens?, do: wrap_in_parens(doc), else: doc
    {doc, state}
  end

  # Mod.function()
  # var.function
  # expression.function(arguments)
  defp remote_to_algebra({{:., _, [target, fun]}, meta, args}, context, state)
       when is_atom(fun) do
    {target_doc, state} = remote_target_to_algebra(target, state)

    fun_doc =
      Macro.inspect_atom(:remote_call, fun, escape: &escape_atom/2)
      |> string()
      |> color_doc(:call, state.inspect_opts)

    remote_doc = target_doc |> concat(".") |> concat(fun_doc)

    if args == [] and not remote_target_is_a_module?(target) and not meta?(meta, :closing) do
      {remote_doc, state}
    else
      {{call_doc, state}, wrap_in_parens?} =
        call_args_to_algebra(args, meta, context, :skip_if_do_end, true, state)

      doc = concat(remote_doc, call_doc)
      doc = if wrap_in_parens?, do: wrap_in_parens(doc), else: doc
      {doc, state}
    end
  end

  # call(call)(arguments)
  defp remote_to_algebra({target, meta, args}, context, state) do
    {target_doc, state} = quoted_to_algebra(target, :no_parens_arg, state)

    {{call_doc, state}, wrap_in_parens?} =
      call_args_to_algebra(args, meta, context, :required, true, state)

    doc = concat(target_doc, call_doc)
    doc = if wrap_in_parens?, do: wrap_in_parens(doc), else: doc
    {doc, state}
  end

  defp remote_target_is_a_module?(target) do
    case target do
      {:__MODULE__, _, context} when is_atom(context) -> true
      {:__block__, _, [atom]} when is_atom(atom) -> true
      {:__aliases__, _, _} -> true
      _ -> false
    end
  end

  defp remote_target_to_algebra({:fn, _, [_ | _]} = quoted, state) do
    # This change is not semantically required but for beautification.
    {doc, state} = quoted_to_algebra(quoted, :no_parens_arg, state)
    {wrap_in_parens(doc), state}
  end

  defp remote_target_to_algebra(quoted, state) do
    quoted_to_algebra_with_parens_if_operator(quoted, :no_parens_arg, state)
  end

  # function(arguments)
  defp local_to_algebra(fun, meta, args, context, state) when is_atom(fun) do
    skip_parens =
      cond do
        meta?(meta, :closing) ->
          :skip_if_only_do_end

        local_without_parens?(fun, length(args), state.locals_without_parens) ->
          :skip_unless_many_args

        true ->
          :skip_if_do_end
      end

    {{call_doc, state}, wrap_in_parens?} =
      call_args_to_algebra(args, meta, context, skip_parens, true, state)

    doc =
      fun
      |> Atom.to_string()
      |> string()
      |> color_doc(:call, state.inspect_opts)
      |> concat(call_doc)

    doc = if wrap_in_parens?, do: wrap_in_parens(doc), else: doc
    {doc, state}
  end

  # parens may be one of:
  #
  #   * :skip_unless_many_args - skips parens unless we are the argument context
  #   * :skip_if_only_do_end - skip parens if we are do-end and the only arg
  #   * :skip_if_do_end - skip parens if we are do-end
  #   * :required - never skip parens
  #
  defp call_args_to_algebra([], meta, _context, _parens, _list_to_keyword?, state) do
    {args_doc, _join, state} =
      args_to_algebra_with_comments([], meta, false, :none, :break, state, &{&1, &2})

    {{surround("(", args_doc, ")"), state}, false}
  end

  defp call_args_to_algebra(args, meta, context, parens, list_to_keyword?, state) do
    {rest, last} = split_last(args)

    if blocks = do_end_blocks(meta, last, state) do
      {call_doc, state} =
        case rest do
          [] when parens == :required ->
            {"() do", state}

          [] ->
            {" do", state}

          _ ->
            no_parens? = parens not in [:required, :skip_if_only_do_end]
            meta = Keyword.delete(meta, :trailing_comments)

            call_args_to_algebra_no_blocks(meta, rest, no_parens?, list_to_keyword?, " do", state)
        end

      {blocks_doc, state} = do_end_blocks_to_algebra(blocks, state)
      call_doc = call_doc |> concat(blocks_doc) |> line("end") |> force_unfit()
      {{call_doc, state}, context in [:no_parens_arg, :no_parens_one_arg]}
    else
      no_parens? =
        parens == :skip_unless_many_args and
          context in [:block, :operand, :no_parens_one_arg, :parens_one_arg]

      res =
        call_args_to_algebra_no_blocks(meta, args, no_parens?, list_to_keyword?, @empty, state)

      {res, false}
    end
  end

  defp call_args_to_algebra_no_blocks(meta, args, skip_parens?, list_to_keyword?, extra, state) do
    {left, right} = split_last(args)
    {keyword?, right} = last_arg_to_keyword(right, list_to_keyword?, skip_parens?)

    context =
      if left == [] and not keyword? do
        if skip_parens?, do: :no_parens_one_arg, else: :parens_one_arg
      else
        if skip_parens?, do: :no_parens_arg, else: :parens_arg
      end

    args = if keyword?, do: left ++ right, else: left ++ [right]
    many_eol? = match?([_, _ | _], args) and eol?(meta, state)
    no_generators? = no_generators?(args)
    to_algebra_fun = &quoted_to_algebra(&1, context, &2)

    {args_doc, next_break_fits?, state} =
      if left != [] and keyword? and no_generators? do
        join = if force_args?(left) or many_eol?, do: :line, else: :break

        {left_doc, _join, state} =
          args_to_algebra_with_comments(
            left,
            Keyword.drop(meta, [:closing, :trailing_comments]),
            skip_parens?,
            :force_comma,
            join,
            state,
            to_algebra_fun
          )

        join = if force_args?(right) or force_args?(args) or many_eol?, do: :line, else: :break

        {right_doc, _join, state} =
          args_to_algebra_with_comments(right, meta, false, :none, join, state, to_algebra_fun)

        right_doc = apply(Inspect.Algebra, join, []) |> concat(right_doc)

        args_doc =
          if skip_parens? do
            left_doc
            |> concat(group(right_doc, :optimistic))
            |> nest(:cursor, :break)
          else
            right_doc =
              right_doc
              |> nest(2, :break)
              |> concat(break(""))
              |> concat(")")
              |> group(:optimistic)

            concat(nest(left_doc, 2, :break), right_doc)
          end

        {args_doc, true, state}
      else
        join = if force_args?(args) or many_eol?, do: :line, else: :break
        next_break_fits? = join == :break and next_break_fits?(right, state)
        last_arg_mode = if next_break_fits?, do: :next_break_fits, else: :none

        {args_doc, _join, state} =
          args_to_algebra_with_comments(
            args,
            meta,
            skip_parens?,
            last_arg_mode,
            join,
            state,
            to_algebra_fun
          )

        # If we have a single argument, then we won't have an option to break
        # before the "extra" part, so we ungroup it and build it later.
        args_doc = ungroup_if_group(args_doc)

        args_doc =
          if skip_parens? do
            nest(args_doc, :cursor, :break)
          else
            nest(args_doc, 2, :break) |> concat(break("")) |> concat(")")
          end

        {args_doc, next_break_fits?, state}
      end

    doc =
      cond do
        left != [] and keyword? and skip_parens? and no_generators? ->
          " "
          |> concat(args_doc)
          |> nest(2)
          |> concat(extra)

        skip_parens? ->
          " "
          |> concat(args_doc)
          |> concat(extra)

        true ->
          "("
          |> concat(break(""))
          |> nest(2, :break)
          |> concat(args_doc)
          |> concat(extra)
      end

    if next_break_fits? do
      {group(doc, :pessimistic), state}
    else
      {group(doc), state}
    end
  end

  defp no_generators?(args) do
    not Enum.any?(args, &match?({:<-, _, [_, _]}, &1))
  end

  defp do_end_blocks(meta, [{{:__block__, _, [:do]}, _} | rest] = blocks, state) do
    if meta?(meta, :do) or can_force_do_end_blocks?(rest, state) do
      Enum.map(blocks, fn {{:__block__, meta, [key]}, value} ->
        {key, Keyword.get(meta, :leading_comments, []), value}
      end)
    end
  end

  defp do_end_blocks(_, _, _), do: nil

  defp can_force_do_end_blocks?(rest, state) do
    state.force_do_end_blocks and
      Enum.all?(rest, fn {{:__block__, _, [key]}, _} -> key in @do_end_keywords end)
  end

  defp do_end_blocks_to_algebra([{:do, comments, value} | blocks], state) do
    {acc, state} = do_end_block_to_algebra(@empty, comments, value, state)

    Enum.reduce(blocks, {acc, state}, fn {key, comments, value}, {acc, state} ->
      {doc, state} = do_end_block_to_algebra(Atom.to_string(key), comments, value, state)
      {line(acc, doc), state}
    end)
  end

  # Comments on the keyword itself (such as `else # comment`)
  # are moved to the beginning of the block body
  defp do_end_block_to_algebra(key_doc, comments, value, state) do
    {value_doc, state} = clauses_to_algebra(value, state)

    case prepend_comments(value_doc, format_comments(comments, :leading)) do
      @empty -> {key_doc, state}
      value_doc -> {key_doc |> line(value_doc) |> nest(2), state}
    end
  end

  ## Interpolation

  defp list_interpolated?(entries) do
    Enum.all?(entries, fn
      {{:., _, [Kernel, :to_string]}, _, [_]} -> true
      entry when is_binary(entry) -> true
      _ -> false
    end)
  end

  defp interpolated?(entries) do
    Enum.all?(entries, fn
      {:"::", _, [{{:., _, [Kernel, :to_string]}, _, [_]}, {:binary, _, _}]} -> true
      entry when is_binary(entry) -> true
      _ -> false
    end)
  end

  defp prepend_heredoc_line([entry | entries]) when is_binary(entry) do
    ["\n" <> entry | entries]
  end

  defp prepend_heredoc_line(entries) do
    ["\n" | entries]
  end

  defp list_interpolation_to_algebra([entry | entries], escape, state, acc, last)
       when is_binary(entry) do
    acc = concat(acc, escape_string(entry, escape))
    list_interpolation_to_algebra(entries, escape, state, acc, last)
  end

  defp list_interpolation_to_algebra([entry | entries], escape, state, acc, last) do
    {{:., _, [Kernel, :to_string]}, _meta, [quoted]} = entry
    {doc, state} = interpolation_to_algebra(quoted, state)
    list_interpolation_to_algebra(entries, escape, state, concat(acc, doc), last)
  end

  defp list_interpolation_to_algebra([], _escape, state, acc, last) do
    {concat(acc, last), state}
  end

  defp interpolation_to_algebra([entry | entries], escape, state, acc, last)
       when is_binary(entry) do
    acc = concat(acc, escape_string(entry, escape))
    interpolation_to_algebra(entries, escape, state, acc, last)
  end

  defp interpolation_to_algebra([entry | entries], escape, state, acc, last) do
    {:"::", _, [{{:., _, [Kernel, :to_string]}, _meta, [quoted]}, {:binary, _, _}]} = entry
    {doc, state} = interpolation_to_algebra(quoted, state)
    interpolation_to_algebra(entries, escape, state, concat(acc, doc), last)
  end

  defp interpolation_to_algebra([], _escape, state, acc, last) do
    {concat(acc, last), state}
  end

  defp interpolation_to_algebra(quoted, %{skip_eol: skip_eol} = state) do
    {doc, state} = block_to_algebra(quoted, %{state | skip_eol: true})
    {no_limit(surround("\#{", doc, "}")), %{state | skip_eol: skip_eol}}
  end

  ## Sigils

  defp maybe_sigil_to_algebra(fun, meta, args, state) do
    with <<"sigil_", name::binary>> <- Atom.to_string(fun),
         [{:<<>>, _, entries}, modifiers] when is_list(modifiers) <- args,
         opening_delimiter when not is_nil(opening_delimiter) <- meta[:delimiter] do
      doc = <<?~, name::binary, opening_delimiter::binary>>

      entries =
        case Map.fetch(state.sigils, String.to_charlist(name)) do
          {:ok, callback} ->
            metadata = [
              file: state.file,
              line: meta[:line],
              sigil: String.to_unsafe_atom(name),
              modifiers: modifiers,
              opening_delimiter: opening_delimiter
            ]

            case callback.(hd(entries), metadata) do
              iodata when is_binary(iodata) or is_list(iodata) ->
                [IO.iodata_to_binary(iodata)]

              other ->
                raise ArgumentError,
                      "expected sigil callback to return iodata, got: #{inspect(other)}"
            end

          :error ->
            entries
        end

      if opening_delimiter in [@double_heredoc, @single_heredoc] do
        closing_delimiter = concat(opening_delimiter, List.to_string(modifiers))

        {doc, state} =
          entries
          |> prepend_heredoc_line()
          |> interpolation_to_algebra(opening_delimiter, state, doc, closing_delimiter)

        {force_unfit(doc), state}
      else
        escape = closing_sigil_delimiter(opening_delimiter)
        closing_delimiter = concat(escape, List.to_string(modifiers))
        interpolation_to_algebra(entries, escape, state, doc, closing_delimiter)
      end
    else
      _ ->
        :error
    end
  end

  defp closing_sigil_delimiter("("), do: ")"
  defp closing_sigil_delimiter("["), do: "]"
  defp closing_sigil_delimiter("{"), do: "}"
  defp closing_sigil_delimiter("<"), do: ">"
  defp closing_sigil_delimiter(other) when other in ["\"", "'", "|", "/"], do: other

  ## Bitstrings

  defp bitstring_to_algebra(meta, args, state) do
    last = length(args) - 1
    join = if eol?(meta, state), do: :line, else: :flex_break
    to_algebra_fun = &bitstring_segment_to_algebra(&1, &2, last)

    {args_doc, join, state} =
      args
      |> Enum.with_index()
      |> args_to_algebra_with_comments(meta, false, :none, join, state, to_algebra_fun)

    if join == :flex_break do
      {"<<" |> concat(args_doc) |> nest(2) |> concat(">>") |> group(), state}
    else
      {surround("<<", args_doc, ">>"), state}
    end
  end

  defp bitstring_segment_to_algebra({{:<-, meta, [left, right]}, i}, state, last) do
    left = {{:special, :bitstring_segment}, meta, [left, last]}
    {doc, state} = quoted_to_algebra({:<-, meta, [left, right]}, :parens_arg, state)
    {bitstring_wrap_parens(doc, i, last), state}
  end

  defp bitstring_segment_to_algebra({{:"::", _, [segment, spec]}, i}, state, last) do
    {doc, state} = quoted_to_algebra(segment, :parens_arg, state)

    {spec, state} =
      bitstring_spec_to_algebra(spec, state, state.migrate_bitstring_modifiers, :"::")

    spec = wrap_in_parens_if_inspected_atom(spec)
    spec = if i == last, do: bitstring_wrap_parens(spec, i, last), else: spec

    doc =
      doc
      |> bitstring_wrap_parens(i, -1)
      |> concat("::")
      |> concat(spec)

    {doc, state}
  end

  defp bitstring_segment_to_algebra({segment, i}, state, last) do
    {doc, state} = quoted_to_algebra(segment, :parens_arg, state)
    {bitstring_wrap_parens(doc, i, last), state}
  end

  defp bitstring_spec_to_algebra({op, _, [left, right]}, state, normalize_modifiers, paren_op)
       when op in [:-, :*] do
    normalize_modifiers = normalize_modifiers && op != :*
    {left, state} = bitstring_spec_to_algebra(left, state, normalize_modifiers, op)
    {right, state} = bitstring_spec_element_to_algebra(right, state, normalize_modifiers)
    doc = concat(concat(left, Atom.to_string(op)), right)
    doc = if paren_op == :*, do: wrap_in_parens(doc), else: doc
    {doc, state}
  end

  defp bitstring_spec_to_algebra(spec, state, normalize_modifiers, _paren_op) do
    bitstring_spec_element_to_algebra(spec, state, normalize_modifiers)
  end

  defp bitstring_spec_element_to_algebra(
         {atom, meta, empty_args},
         state,
         _normalize_modifiers = true
       )
       when is_atom(atom) and empty_args in [nil, []] do
    empty_args = bitstring_spec_normalize_empty_args(atom)
    quoted_to_algebra_with_parens_if_operator({atom, meta, empty_args}, :parens_arg, state)
  end

  defp bitstring_spec_element_to_algebra(spec_element, state, _normalize_modifiers) do
    quoted_to_algebra_with_parens_if_operator(spec_element, :parens_arg, state)
  end

  defp bitstring_spec_normalize_empty_args(:_), do: nil

  defp bitstring_spec_normalize_empty_args(atom) do
    case :elixir_bitstring.validate_spec(atom, nil) do
      :none -> []
      _ -> nil
    end
  end

  defp bitstring_wrap_parens(doc, i, last) when i == 0 or i == last do
    string = format_to_string(doc)

    if (i == 0 and String.starts_with?(string, ["~", "<<"])) or
         (i == last and String.ends_with?(string, ">>")) do
      wrap_in_parens(doc)
    else
      doc
    end
  end

  defp bitstring_wrap_parens(doc, _, _), do: doc

  ## Literals

  defp list_to_algebra(meta, args, state) do
    join = if eol?(meta, state), do: :line, else: :break
    fun = &quoted_to_algebra(&1, :parens_arg, &2)

    {args_doc, _join, state} =
      args_to_algebra_with_comments(args, meta, false, :none, join, state, fun)

    left_bracket = color_doc("[", :list, state.inspect_opts)
    right_bracket = color_doc("]", :list, state.inspect_opts)

    {surround(left_bracket, args_doc, right_bracket), state}
  end

  defp map_to_algebra(meta, name_doc, [{:|, pipe_meta, [left, right]}], state) do
    trailing_comments = Keyword.get(pipe_meta, :trailing_comments, [])
    join = if eol?(meta, state) or trailing_comments != [], do: :line, else: :break
    fun = &quoted_to_algebra(&1, :parens_arg, &2)
    {left_doc, state} = fun.(left, state)

    {right_doc, _join, state} =
      args_to_algebra_with_comments(right, meta, false, :none, join, state, fun)

    right_doc = append_comments(right_doc, trailing_comments)

    args_doc =
      left_doc
      |> wrap_in_parens_if_binary_operator(left)
      |> glue(concat("| ", nest(right_doc, 2)))

    do_map_to_algebra(name_doc, args_doc, state)
  end

  defp map_to_algebra(meta, name_doc, args, state) do
    join = if eol?(meta, state), do: :line, else: :break
    fun = &quoted_to_algebra(&1, :parens_arg, &2)

    {args_doc, _join, state} =
      args_to_algebra_with_comments(args, meta, false, :none, join, state, fun)

    do_map_to_algebra(name_doc, args_doc, state)
  end

  defp do_map_to_algebra(name_doc, args_doc, state) do
    name_doc = "%" |> concat(name_doc) |> concat("{") |> color_doc(:map, state.inspect_opts)
    {surround(name_doc, args_doc, color_doc("}", :map, state.inspect_opts)), state}
  end

  defp tuple_to_algebra(meta, args, join, state) do
    join = if eol?(meta, state), do: :line, else: join
    fun = &quoted_to_algebra(&1, :parens_arg, &2)

    {args_doc, join, state} =
      args_to_algebra_with_comments(args, meta, false, :none, join, state, fun)

    left_bracket = color_doc("{", :tuple, state.inspect_opts)
    right_bracket = color_doc("}", :tuple, state.inspect_opts)

    if join == :flex_break do
      {left_bracket |> concat(args_doc) |> nest(1) |> concat(right_bracket) |> group(), state}
    else
      {surround(left_bracket, args_doc, right_bracket), state}
    end
  end

  defp atom_to_algebra(atom, _, inspect_opts) when atom in [true, false] do
    Atom.to_string(atom) |> color_doc(:boolean, inspect_opts)
  end

  defp atom_to_algebra(nil, _, inspect_opts) do
    Atom.to_string(nil) |> color_doc(nil, inspect_opts)
  end

  defp atom_to_algebra(:\\, meta, inspect_opts) do
    # Since we parse strings without unescaping, the atoms
    # :\\ and :"\\" have the same representation, so we need
    # to check the delimiter and handle them accordingly.
    string =
      case Keyword.get(meta, :delimiter) do
        "\"" -> ":\"\\\\\""
        _ -> ":\\\\"
      end

    string(string) |> color_doc(:atom, inspect_opts)
  end

  defp atom_to_algebra(atom, _, inspect_opts) do
    string = Atom.to_string(atom)

    iodata =
      if Macro.classify_atom(atom) in [:unquoted, :identifier] do
        [?:, string]
      else
        [?:, ?", String.replace(string, "\"", "\\\""), ?"]
      end

    iodata |> IO.iodata_to_binary() |> string() |> color_doc(:atom, inspect_opts)
  end

  defp integer_to_algebra(text, inspect_opts) do
    case text do
      <<?0, ?x, rest::binary>> ->
        "0x" <> String.upcase(rest)

      <<?0, base, _::binary>> = digits when base in [?b, ?o] ->
        digits

      <<??, _::binary>> = char ->
        char

      decimal ->
        insert_underscores(decimal)
    end
    |> color_doc(:number, inspect_opts)
  end

  defp float_to_algebra(text, inspect_opts) do
    [int_part, decimal_part] = :binary.split(text, ".")
    decimal_part = String.downcase(decimal_part)

    string = insert_underscores(int_part) <> "." <> decimal_part
    color_doc(string, :number, inspect_opts)
  end

  defp insert_underscores("-" <> digits) do
    "-" <> insert_underscores(digits)
  end

  defp insert_underscores(digits) do
    byte_size = byte_size(digits)

    cond do
      digits =~ "_" ->
        digits

      byte_size >= 6 ->
        offset = rem(byte_size, 3)
        {prefix, rest} = String.split_at(digits, offset)
        do_insert_underscores(prefix, rest)

      true ->
        digits
    end
  end

  defp do_insert_underscores(acc, ""), do: acc

  defp do_insert_underscores("", <<next::binary-3, rest::binary>>),
    do: do_insert_underscores(next, rest)

  defp do_insert_underscores(acc, <<next::binary-3, rest::binary>>),
    do: do_insert_underscores(<<acc::binary, "_", next::binary>>, rest)

  defp escape_heredoc(string, escape) do
    string = String.replace(string, escape, "\\" <> escape)
    heredoc_to_algebra(["" | String.split(string, "\n")])
  end

  defp escape_string(string, <<_, _, _>> = escape) do
    string = String.replace(string, escape, "\\" <> escape)
    heredoc_to_algebra(String.split(string, "\n"))
  end

  defp escape_string(string, escape) when is_binary(escape) do
    string
    |> String.replace(escape, "\\" <> escape)
    |> String.split("\n")
    |> Enum.reverse()
    |> Enum.map(&string/1)
    |> Enum.reduce(&concat(&1, concat(nest(line(), :reset), &2)))
  end

  defp heredoc_to_algebra([string]) do
    string(string)
  end

  defp heredoc_to_algebra(["" | rest]) do
    rest
    |> heredoc_line()
    |> concat(heredoc_to_algebra(rest))
  end

  defp heredoc_to_algebra([string | rest]) do
    string
    |> string()
    |> concat(heredoc_line(rest))
    |> concat(heredoc_to_algebra(rest))
  end

  defp heredoc_line(["", _ | _]), do: nest(line(), :reset)
  defp heredoc_line(["\r", _ | _]), do: nest(line(), :reset)
  defp heredoc_line(_), do: line()

  defp args_to_algebra_with_comments(args, meta, skip_parens?, last_arg_mode, join, state, fun) do
    arg_to_algebra = fn arg, args, state ->
      {doc, state} = fun.(arg, state)

      doc =
        case args do
          [_ | _] ->
            concat_to_last_group(doc, ",")

          [] when last_arg_mode == :force_comma ->
            concat_to_last_group(doc, ",")

          [] when last_arg_mode == :next_break_fits ->
            doc |> ungroup_if_group() |> group(:optimistic)

          [] when last_arg_mode == :none ->
            doc
        end

      {{doc, @empty, 1}, state}
    end

    # If skipping parens, we cannot extract the comments of the first
    # argument as there is no place to move them to, so we handle it now.
    {args, acc, state} =
      case args do
        [head | tail] when skip_parens? ->
          {doc_triplet, state} = arg_to_algebra.(head, tail, state)
          {tail, [doc_triplet], state}

        _ ->
          {args, [], state}
      end

    closing_leading_comments = formatted_closing_leading_comments(meta)
    acc = add_comments_to_acc(acc, closing_leading_comments)

    {args_docs, comments?, state} =
      quoted_to_algebra_with_comments(
        args,
        acc,
        [],
        state,
        arg_to_algebra
      )

    comments? = comments? or closing_leading_comments != []

    cond do
      args_docs == [] ->
        {@empty, :empty, state}

      join == :line or comments? ->
        {args_docs |> Enum.reduce(&line(&2, &1)) |> force_unfit(), :line, state}

      join == :break ->
        {args_docs |> Enum.reduce(&glue(&2, &1)), :break, state}

      join == :flex_break ->
        {args_docs |> Enum.reduce(&flex_glue(&2, &1)), :flex_break, state}
    end
  end

  ## Anonymous functions

  defp anon_fun_to_algebra(
         [{:->, meta, [fun_args, _body] = args}] = clauses,
         state,
         multi_clauses_style
       ) do
    # Comments in the arguments are only kept next to them
    # when the clause starts on its own line
    multi_clauses_style = multi_clauses_style or comments?(fun_args)

    if comments = meta[:leading_comments] do
      clauses = [{:->, Keyword.delete(meta, :leading_comments), args}]

      {doc, state} =
        anon_fun_to_algebra_without_comments(clauses, state, multi_clauses_style)

      {prepend_comments(doc, format_comments(comments, :leading)), state}
    else
      anon_fun_to_algebra_without_comments(clauses, state, multi_clauses_style)
    end
  end

  defp anon_fun_to_algebra(clauses, state, multi_clauses_style) do
    anon_fun_to_algebra_without_comments(clauses, state, multi_clauses_style)
  end

  # fn -> block end
  defp anon_fun_to_algebra_without_comments(
         [{:->, _meta, [[], body]}] = clauses,
         state,
         _multi_clauses_style
       ) do
    {body_doc, state} = block_to_algebra(body, state)
    break_or_line = clause_break_or_line(clauses, state)

    doc =
      "fn ->"
      |> concat(break_or_line)
      |> concat(body_doc)
      |> nest(2)
      |> concat(break_or_line)
      |> concat("end")
      |> maybe_force_clauses(clauses, state)
      |> group()

    {doc, state}
  end

  # fn x -> y end
  # fn x ->
  #   y
  # end
  defp anon_fun_to_algebra_without_comments(
         [{:->, _meta, [args, body]}] = clauses,
         state,
         false = _multi_clauses_style
       ) do
    {args_doc, state} = clause_args_to_algebra_with_comments(args, state)
    {body_doc, state} = block_to_algebra(body, state)

    head =
      args_doc
      |> ungroup_if_group()
      |> concat(" ->")
      |> nest(:cursor)
      |> group()

    break_or_line = clause_break_or_line(clauses, state)

    doc =
      "fn "
      |> concat(head)
      |> concat(break_or_line)
      |> concat(body_doc)
      |> nest(2)
      |> concat(break_or_line)
      |> concat("end")
      |> maybe_force_clauses(clauses, state)
      |> group()

    {doc, state}
  end

  # fn
  #   args1 ->
  #     block1
  #   args2 ->
  #     block2
  # end
  defp anon_fun_to_algebra_without_comments(clauses, state, _multi_clauses_style) do
    {clauses_doc, state} = clauses_to_algebra(clauses, state)
    {"fn" |> line(clauses_doc) |> nest(2) |> line("end") |> force_unfit(), state}
  end

  ## Type functions

  defp paren_fun_to_algebra([{:->, _meta, [args, body]}] = clauses, state) do
    # Comments in the arguments are only kept next to them when the
    # clause starts on its own line, and trailing comments in the body
    # must be followed by a newline before the closing paren
    {_leading, trailing, _body} = pop_comments(body, false, true)

    if comments?(args) or trailing != [] do
      paren_clauses_to_algebra(clauses, state)
    else
      single_paren_fun_to_algebra(clauses, state)
    end
  end

  defp paren_fun_to_algebra(clauses, state) do
    paren_clauses_to_algebra(clauses, state)
  end

  # (-> block)
  defp single_paren_fun_to_algebra([{:->, _meta, [[], body]}] = clauses, state) do
    {body_doc, state} = block_to_algebra(body, state)

    doc =
      "(-> "
      |> concat(nest(body_doc, :cursor))
      |> concat(")")
      |> maybe_force_clauses(clauses, state)
      |> group()

    {doc, state}
  end

  # (x -> y)
  # (x ->
  #    y)
  defp single_paren_fun_to_algebra([{:->, _meta, [args, body]}] = clauses, state) do
    {args_doc, state} = clause_args_to_algebra_with_comments(args, state)
    {body_doc, state} = block_to_algebra(body, state)
    break_or_line = clause_break_or_line(clauses, state)

    doc =
      args_doc
      |> ungroup_if_group()
      |> concat(" ->")
      |> group()
      |> concat(break_or_line |> concat(body_doc) |> nest(2))
      |> wrap_in_parens()
      |> maybe_force_clauses(clauses, state)
      |> group()

    {doc, state}
  end

  # (
  #   args1 ->
  #     block1
  #   args2 ->
  #     block2
  # )
  defp paren_clauses_to_algebra(clauses, state) do
    {clauses_doc, state} = clauses_to_algebra(clauses, state)
    {"(" |> line(clauses_doc) |> nest(2) |> line(")") |> force_unfit(), state}
  end

  ## Clauses

  defp multi_line_clauses?(clauses, state) do
    Enum.any?(clauses, fn {:->, meta, [_, block]} ->
      eol?(meta, state) or multi_line_block?(block)
    end)
  end

  defp multi_line_block?({:__block__, _, [_, _ | _]}), do: true
  defp multi_line_block?(_), do: false

  defp clause_break_or_line(clauses, state) do
    if multi_line_clauses?(clauses, state), do: line(), else: break()
  end

  defp maybe_force_clauses(doc, clauses, state) do
    if multi_line_clauses?(clauses, state), do: force_unfit(doc), else: doc
  end

  defp clauses_to_algebra([{:->, _, _} | _] = clauses, state) do
    [clause | clauses] = clauses
    {clause_doc, state} = clause_to_algebra(clause, state)

    {clauses_doc, state} =
      Enum.reduce(clauses, {clause_doc, state}, fn clause, {doc_acc, state_acc} ->
        {clause_doc, state_acc} = clause_to_algebra(clause, state_acc)

        doc_acc =
          doc_acc
          |> concat(maybe_empty_line())
          |> line(clause_doc)

        {doc_acc, state_acc}
      end)

    {clauses_doc |> maybe_force_clauses([clause | clauses], state) |> group(), state}
  end

  defp clauses_to_algebra(other, state) do
    case block_to_algebra(other, state) do
      {@empty, state} -> {@empty, state}
      {doc, state} -> {group(doc), state}
    end
  end

  defp clause_to_algebra({:->, meta, args} = clause, state) do
    if comments = meta[:leading_comments] do
      clause = {:->, Keyword.delete(meta, :leading_comments), args}
      {doc, state} = clause_to_algebra_without_comments(clause, state)
      {prepend_comments(doc, format_comments(comments, :leading)), state}
    else
      clause_to_algebra_without_comments(clause, state)
    end
  end

  defp clause_to_algebra_without_comments({:->, _meta, [[], body]}, state) do
    {body_doc, state} = block_to_algebra(body, state)
    {"() ->" |> glue(body_doc) |> nest(2), state}
  end

  defp clause_to_algebra_without_comments({:->, _meta, [args, body]}, state) do
    %{operand_nesting: nesting} = state

    state = %{state | operand_nesting: nesting + 2}
    {args_doc, state} = clause_args_to_algebra_with_comments(args, state)

    state = %{state | operand_nesting: nesting}
    {body_doc, state} = block_to_algebra(body, state)

    doc =
      args_doc
      |> ungroup_if_group()
      |> concat(" ->")
      |> group()
      |> concat(break() |> concat(body_doc) |> nest(2))

    {doc, state}
  end

  defp clause_args_to_algebra_with_comments(args, state) do
    arg_to_algebra = fn arg, _args, state ->
      {doc, state} = clause_args_to_algebra(arg, state)
      {{doc, @empty, 1}, state}
    end

    {args_docs, comments?, state} =
      quoted_to_algebra_with_comments([args], [], [], state, arg_to_algebra)

    if comments? do
      {Enum.reduce(args_docs, &line(&2, &1)), state}
    else
      {Enum.reduce(args_docs, &glue(&2, &1)), state}
    end
  end

  # fn a, b, c when d -> e end
  defp clause_args_to_algebra([{:when, meta, args}], state) do
    {args, right} = split_last(args)

    # If there are any keywords, wrap them in lists
    args =
      Enum.map(args, fn
        [_ | _] = keyword -> {:__block__, [], [keyword]}
        other -> other
      end)

    left = {{:special, :clause_args}, meta, [args]}
    binary_op_to_algebra(:when, "when", meta, left, right, :no_parens_arg, state)
  end

  # fn () -> e end
  defp clause_args_to_algebra([], state) do
    {"()", state}
  end

  # fn a, b, c -> e end
  defp clause_args_to_algebra(args, state) do
    many_args_to_algebra(args, state, &quoted_to_algebra(&1, :no_parens_arg, &2))
  end

  ## Quoted helpers for comments

  defp quoted_to_algebra_with_comments(args, acc, trailing_comments, state, fun) do
    {reverse_docs, comments?, state} =
      each_quoted_to_algebra_with_comments(args, acc, state, false, fun)

    reverse_docs = add_comments_to_acc(reverse_docs, trailing_comments)
    docs = merge_algebra_with_comments(Enum.reverse(reverse_docs), @empty)
    {docs, comments? or trailing_comments != [], state}
  end

  defp each_quoted_to_algebra_with_comments([], acc, state, comments?, _fun) do
    {acc, comments?, state}
  end

  defp each_quoted_to_algebra_with_comments([arg | args], acc, state, comments?, fun) do
    {leading_comments, trailing_comments, arg} = pop_comments(arg)

    acc = add_comments_to_acc(acc, leading_comments)
    {doc_triplet, state} = fun.(arg, args, state)
    acc = add_comments_to_acc([doc_triplet | acc], trailing_comments)

    each_quoted_to_algebra_with_comments(
      args,
      acc,
      state,
      comments? or leading_comments != [] or trailing_comments != [],
      fun
    )
  end

  defp pop_comments(quoted) do
    {leading, trailing, quoted} = pop_comments(quoted, true, true)
    {format_comments(leading, :leading), format_comments(trailing), quoted}
  end

  defp pop_comments({form, meta, args} = quoted, pop_leading?, pop_trailing?)
       when is_list(meta) do
    {leading, meta} = pop_comment_metadata(meta, :leading_comments, pop_leading?)
    {trailing, meta} = pop_comment_metadata(meta, :trailing_comments, pop_trailing?)

    {leading, form, args} =
      cond do
        not pop_leading? or leading != [] ->
          {leading, form, args}

        binary_operator?(quoted) ->
          {leading, args} = pop_left_operand_comments(args)
          {leading, form, args}

        true ->
          pop_call_target_comments(form, args)
      end

    {leading, trailing, {form, meta, args}}
  end

  defp pop_comments({left, right}, pop_leading?, pop_trailing?) do
    {leading, trailing, left} = pop_comments(left, pop_leading?, pop_trailing?)

    {right_leading, right_trailing, right} =
      pop_comments(
        right,
        pop_leading? and leading == [],
        pop_trailing? and trailing == []
      )

    {leading ++ right_leading, trailing ++ right_trailing, {left, right}}
  end

  defp pop_comments(list, pop_leading?, pop_trailing?) when is_list(list) do
    {list, {leading, trailing}} =
      Enum.map_reduce(list, {[], []}, fn quoted, {leading, trailing} ->
        {new_leading, new_trailing, quoted} = pop_comments(quoted, pop_leading?, pop_trailing?)
        {quoted, {leading ++ new_leading, trailing ++ new_trailing}}
      end)

    {leading, trailing, list}
  end

  defp pop_comments(quoted, _pop_leading?, _pop_trailing?), do: {[], [], quoted}

  # The left operand of an operator is written first, so its leading
  # comments are written before the whole operator.
  defp pop_left_operand_comments([{_, meta, _} = left | right]) when is_list(meta) do
    {leading, _trailing, left} = pop_comments(left, true, false)
    {leading, [left | right]}
  end

  defp pop_left_operand_comments(args), do: {[], args}

  # The target of an access, remote call, or anonymous function call
  # is written first, so its leading comments are written before the
  # whole call.
  defp pop_call_target_comments({:., _, [Access, :get]} = form, [target, arg]) do
    {leading, _trailing, target} = pop_comments(target, true, false)
    {leading, form, [target, arg]}
  end

  defp pop_call_target_comments({:., dot_meta, [target | rest]}, args) do
    {leading, _trailing, target} = pop_comments(target, true, false)
    {leading, {:., dot_meta, [target | rest]}, args}
  end

  defp pop_call_target_comments(form, args), do: {[], form, args}

  defp pop_comment_metadata(meta, key, true), do: Keyword.pop(meta, key, [])
  defp pop_comment_metadata(meta, _key, false), do: {[], meta}

  defp formatted_trailing_comments(meta) do
    meta
    |> Keyword.get(:trailing_comments, [])
    |> format_comments()
  end

  defp formatted_closing_leading_comments(meta) do
    meta
    |> Keyword.get(:closing, [])
    |> Keyword.get(:leading_comments, [])
    |> format_comments()
  end

  defp add_comments_to_acc(acc, comments) do
    Enum.reduce(comments, acc, fn comment, acc ->
      %{previous_eol_count: previous, next_eol_count: next, text: doc} = comment
      [{doc, @empty, next} | add_previous_to_acc(acc, previous)]
    end)
  end

  defp add_previous_to_acc([{doc, next_line, newlines} | acc], 0),
    do: [{doc, next_line, max(newlines, 1)} | acc]

  defp add_previous_to_acc([{doc, next_line, _newlines} | acc], previous),
    do: [{doc, next_line, previous} | acc]

  defp add_previous_to_acc(acc, _previous),
    do: acc

  defp append_comments(doc, []) do
    doc
  end

  defp append_comments(doc, comments) do
    acc = if doc == @empty, do: [], else: [{doc, @empty, 1}]

    acc
    |> add_comments_to_acc(format_comments(comments))
    |> Enum.reverse()
    |> merge_algebra_with_comments(@empty)
    |> Enum.reduce(&line(&2, &1))
  end

  defp prepend_comments(doc, []) do
    doc
  end

  defp prepend_comments(doc, comments) do
    comments = add_comments_to_acc([], comments)
    comments = if doc == @empty, do: comments, else: [{doc, @empty, 1} | comments]

    comments
    |> Enum.reverse()
    |> merge_algebra_with_comments(@empty)
    |> Enum.reduce(&line(&2, &1))
  end

  # Below are the rules for line rendering in the formatter:
  #
  #   1. respect the user's choice
  #   2. and add empty lines around expressions that take multiple lines
  #      (except for module attributes)
  #   3. empty lines are collapsed as to not exceed more than one
  #
  defp merge_algebra_with_comments([{doc, next_line, newlines} | docs], left) do
    right = if newlines >= @newlines, do: line(), else: next_line

    doc =
      if left != @empty do
        concat(left, doc)
      else
        doc
      end

    doc =
      if docs != [] and right != @empty do
        concat(doc, concat(collapse_lines(2), right))
      else
        doc
      end

    [group(doc) | merge_algebra_with_comments(docs, right)]
  end

  defp merge_algebra_with_comments([], _) do
    []
  end

  ## Quoted helpers

  defp left_op_context(context), do: force_many_args_or_operand(context, :parens_arg)
  defp right_op_context(context), do: force_many_args_or_operand(context, :operand)

  defp force_many_args_or_operand(:no_parens_one_arg, _choice), do: :no_parens_arg
  defp force_many_args_or_operand(:parens_one_arg, _choice), do: :parens_arg
  defp force_many_args_or_operand(:no_parens_arg, _choice), do: :no_parens_arg
  defp force_many_args_or_operand(:parens_arg, _choice), do: :parens_arg
  defp force_many_args_or_operand(:operand, choice), do: choice
  defp force_many_args_or_operand(:block, choice), do: choice

  defp quoted_to_algebra_with_parens_if_operator(ast, context, state) do
    {doc, state} = quoted_to_algebra(ast, context, state)
    {wrap_in_parens_if_operator(doc, ast), state}
  end

  defp wrap_in_parens_if_operator(doc, {:__block__, _, [expr]}) do
    wrap_in_parens_if_operator(doc, expr)
  end

  defp wrap_in_parens_if_operator(doc, quoted) do
    if operator?(quoted) and not module_attribute_read?(quoted) and not integer_capture?(quoted) do
      wrap_in_parens(doc)
    else
      doc
    end
  end

  defp wrap_in_parens_if_binary_operator(doc, quoted) do
    if binary_operator?(quoted) do
      wrap_in_parens(doc)
    else
      doc
    end
  end

  defp wrap_in_parens_if_inspected_atom(":" <> _ = doc) do
    "(" <> doc <> ")"
  end

  defp wrap_in_parens_if_inspected_atom(doc) do
    doc
  end

  defp wrap_in_parens(doc) do
    concat(concat("(", nest(doc, :cursor)), ")")
  end

  defp many_args_to_algebra([arg | args], state, fun) do
    Enum.reduce(args, fun.(arg, state), fn arg, {doc_acc, state_acc} ->
      {arg_doc, state_acc} = fun.(arg, state_acc)
      {glue(concat(doc_acc, ","), arg_doc), state_acc}
    end)
  end

  defp module_attribute_read?({:@, _, [{var, _, var_context}]})
       when is_atom(var) and is_atom(var_context) do
    Macro.classify_atom(var) == :identifier
  end

  defp module_attribute_read?(_), do: false

  defp integer_capture?({:&, _, [integer]}) when is_integer(integer), do: true
  defp integer_capture?(_), do: false

  defp operator?(quoted) do
    unary_operator?(quoted) or binary_operator?(quoted)
  end

  # We convert ..// into two operators for simplicity,
  # so we need to augment the binary table.
  defp augmented_binary_op(:"//"), do: {:right, 190}
  defp augmented_binary_op(op), do: Code.Identifier.binary_op(op)

  defp binary_operator?(quoted) do
    case quoted do
      {op, _, [_, _, _]} when op in @multi_binary_operators -> true
      {op, _, [_, _]} when is_atom(op) -> augmented_binary_op(op) != :error
      _ -> false
    end
  end

  defp unary_operator?(quoted) do
    case quoted do
      {op, _, [_]} when is_atom(op) -> Code.Identifier.unary_op(op) != :error
      _ -> false
    end
  end

  defp with_next_break_fits(condition, doc, fun) do
    if condition do
      doc
      |> group(:optimistic)
      |> fun.()
      |> group(:pessimistic)
    else
      doc
      |> group()
      |> fun.()
      |> group()
    end
  end

  defp next_break_fits?({:{}, meta, args}, state) do
    eol_or_comments?(meta, args, state)
  end

  defp next_break_fits?({:__block__, meta, [{left, right}]}, state) do
    eol_or_comments?(meta, [left, right], state)
  end

  defp next_break_fits?({:<<>>, meta, [_ | _] = entries}, state) do
    meta[:delimiter] == ~s["""] or
      (not interpolated?(entries) and eol_or_comments?(meta, entries, state))
  end

  # TODO: Remove this clause on Elixir v2.0 once single-quoted charlists are removed
  defp next_break_fits?({{:., _, [List, :to_charlist]}, meta, [[_ | _]]}, _state) do
    meta[:delimiter] == ~s[''']
  end

  defp next_break_fits?({{:., _, [_left, :{}]}, _, _}, _state) do
    true
  end

  defp next_break_fits?({:__block__, meta, [string]}, _state) when is_binary(string) do
    meta[:delimiter] == ~s["""]
  end

  defp next_break_fits?({:__block__, meta, [list]}, _state) when is_list(list) do
    meta[:delimiter] != ~s[']
  end

  defp next_break_fits?({form, _, [_ | _]}, _state) when form in [:fn, :%{}, :%] do
    true
  end

  defp next_break_fits?({fun, meta, args}, _state) when is_atom(fun) and is_list(args) do
    meta[:delimiter] in [@double_heredoc, @single_heredoc] and
      fun |> Atom.to_string() |> String.starts_with?("sigil_")
  end

  defp next_break_fits?({{:__block__, _, [atom]}, expr}, state) when is_atom(atom) do
    next_break_fits?(expr, state)
  end

  defp next_break_fits?(_, _state) do
    false
  end

  defp eol_or_comments?(meta, args, state) do
    eol?(meta, state) or meta[:closing][:leading_comments] != nil or
      Enum.any?(args, &comments?/1)
  end

  defp comments?(quoted) do
    {leading, trailing, _quoted} = pop_comments(quoted, true, true)
    leading != [] or trailing != []
  end

  # A literal list is a keyword or (... -> ...)
  defp last_arg_to_keyword([_ | _] = arg, _list_to_keyword?, _skip_parens?) do
    {keyword?(arg), arg}
  end

  # This is a list of tuples, it can be converted to keywords.
  defp last_arg_to_keyword(
         {:__block__, _meta, [[_ | _] = arg]} = block,
         true,
         skip_parens?
       ) do
    cond do
      not keyword?(arg) ->
        {false, block}

      skip_parens? and leading_comments?(hd(arg)) ->
        {false, block}

      skip_parens? ->
        {true, arg}

      true ->
        {true, arg}
    end
  end

  # Otherwise we don't have a keyword.
  defp last_arg_to_keyword(arg, _list_to_keyword?, _skip_parens?) do
    {false, arg}
  end

  defp leading_comments?({{_, meta, _}, _}) when is_list(meta) do
    Keyword.has_key?(meta, :leading_comments)
  end

  defp leading_comments?(_), do: false

  defp operand_leading_comments?(quoted) do
    {leading, _trailing, _quoted} = pop_comments(quoted, true, false)
    leading != []
  end

  defp force_args?(args) do
    match?([_ | _], args) and force_args?(args, %{})
  end

  defp force_args?([[arg | _] | args], lines) do
    force_args?([arg | args], lines)
  end

  defp force_args?([arg | args], lines) do
    line =
      case arg do
        {{_, meta, _}, _} -> meta[:line]
        {_, meta, _} -> meta[:line]
      end

    cond do
      is_nil(line) -> force_args?(args, lines)
      Map.has_key?(lines, line) -> false
      true -> force_args?(args, Map.put(lines, line, true))
    end
  end

  defp force_args?([], lines), do: map_size(lines) >= 2

  defp force_keyword(doc, arg) do
    if force_args?(arg), do: force_unfit(doc), else: doc
  end

  defp keyword?([{_, _} | list]), do: keyword?(list)
  defp keyword?(rest), do: rest == []

  defp keyword_key?({:__block__, meta, [atom]}) when is_atom(atom),
    do: meta[:format] == :keyword

  defp keyword_key?({{:., _, [:erlang, :binary_to_atom]}, meta, [{:<<>>, _, _}, :utf8]}),
    do: meta[:format] == :keyword

  defp keyword_key?(_),
    do: false

  defp eol?(_meta, %{skip_eol: true}), do: false
  defp eol?(meta, _state), do: Keyword.get(meta, :newlines, 0) > 0

  defp meta?(meta, key) do
    is_list(meta[key])
  end

  defp escape_atom(string, char) do
    String.replace(string, <<char>>, <<?\\, char>>)
  end

  ## Algebra helpers

  # Relying on the inner document is brittle and error prone.
  # It would be best if we had a mechanism to apply this.
  defp concat_to_last_group([left | right], concat) do
    [left | concat_to_last_group(right, concat)]
  end

  defp concat_to_last_group({:doc_group, group, mode}, concat) do
    {:doc_group, concat(group, concat), mode}
  end

  defp concat_to_last_group(other, concat) do
    concat(other, concat)
  end

  defp ungroup_if_group({:doc_group, group, _mode}), do: group
  defp ungroup_if_group(other), do: other

  defp format_to_string(doc) do
    doc |> Inspect.Algebra.format(:infinity) |> IO.iodata_to_binary()
  end

  defp maybe_empty_line() do
    nest(break(""), :reset)
  end

  defp surround(left, doc, right) do
    if doc == @empty do
      concat(left, right)
    else
      group(glue(nest(glue(left, "", doc), 2, :break), "", right))
    end
  end

  defp nest_by_length(doc, string) do
    nest(doc, String.length(string))
  end

  defp split_last(list) do
    {left, [right]} = Enum.split(list, -1)
    {left, right}
  end

  defp get_charlist_quotes(:heredoc, state) do
    if state.migrate_charlists_as_sigils do
      {@sigil_c_heredoc, @double_heredoc}
    else
      {@single_heredoc, @single_heredoc}
    end
  end

  defp get_charlist_quotes({:regular, chunks}, state) do
    cond do
      !state.migrate_charlists_as_sigils -> {@single_quote, @single_quote}
      Enum.any?(chunks, &has_double_quote?/1) -> {@sigil_c_single, @single_quote}
      true -> {@sigil_c_double, @double_quote}
    end
  end

  defp has_double_quote?(chunk) do
    is_binary(chunk) and chunk =~ @double_quote
  end

  # Migration rewrites

  @bool_operators [
    :>,
    :>=,
    :<,
    :<=,
    :in
  ]
  @guards [
    :is_atom,
    :is_boolean,
    :is_nil,
    :is_number,
    :is_integer,
    :is_float,
    :is_binary,
    :is_map,
    :is_struct,
    :is_non_struct_map,
    :is_exception,
    :is_list,
    :is_tuple,
    :is_function,
    :is_reference,
    :is_pid,
    :is_port
  ]

  defp negate_condition(condition) do
    case condition do
      {neg, _, [condition]} when neg in [:!, :not] -> condition
      {op, _, [_, _]} when op in @bool_operators -> {:not, [], [condition]}
      {guard, _, [_ | _]} when guard in @guards -> {:not, [], [condition]}
      {:==, meta, [left, right]} -> {:!=, meta, [left, right]}
      {:===, meta, [left, right]} -> {:!==, meta, [left, right]}
      {:!=, meta, [left, right]} -> {:==, meta, [left, right]}
      {:!==, meta, [left, right]} -> {:===, meta, [left, right]}
      _ -> {:!, [], [condition]}
    end
  end
end
