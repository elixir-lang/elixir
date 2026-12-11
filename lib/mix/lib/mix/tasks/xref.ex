# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Mix.Tasks.Xref do
  use Mix.Task

  import Mix.Compilers.Elixir,
    only: [read_manifest: 1, source: 1, source: 2, module: 1]

  @shortdoc "Prints cross reference information"
  @manifest "compile.elixir"

  @moduledoc """
  Prints cross reference information between modules.

  The `xref` task expects a mode as first argument:

      $ mix xref MODE

  All available modes are discussed below, after a brief
  introduction to xref.

  This task is automatically re-enabled, so you can print
  information multiple times in the same Mix invocation.

  ## A brief introduction to xref

  The goal of `xref` is to analyze the dependencies between modules
  and files. It is most commonly used to find problematic areas where
  touching one file in a project causes a large subset of the project
  to recompile. The most common cause of these problems are the so-called
  "compile-connected" files. Those are files you depend on at compile-time
  (for example, by invoking its macro or using it in the body of a module)
  which also have their own dependencies.

  The most harmful form of compile-connected dependencies are the ones
  that are also in a cycle. Imagine you have files `lib/a.ex`, `lib/b.ex`,
  and `lib/c.ex` with the following dependencies:

      lib/a.ex
      └── lib/b.ex (compile)
            └── lib/c.ex
                  └── lib/a.ex

  Because you have a compile-time dependency, any of the files `lib/a.ex`,
  `lib/b.ex`, and `lib/c.ex` depend on will cause `lib/a.ex` to recompile.
  In other words, whenever you have a cycle, **a change to any file in the
  cycle will cause all compile-time deps to recompile**. Therefore, your
  first priority to reduce constant recompilations is to remove them.
  You can spot them by running:

      $ mix xref graph --format cycles --label compile-connected

  > #### Use the --label option
  >
  > The job of `mix xref` is to explore relationships between files
  > and it is expected that most of your files are either directly
  > or indirectly connected. For this reason, it is strongly advised
  > to pass the `--label` option to filter the amount of data,
  > specifically with `compile-connected` (or `compile`) as values.

  Whenever you find a compile-time dependency, such as `lib/a.ex` pointing
  to `lib/b.ex`, there are two ways to remove them:

    1. Run `mix xref explain lib/b.ex` to understand exactly who calls into
       it and which other modules it calls

    2. Run `mix xref trace lib/a.ex` to understand where and how `lib/a.ex`
       depends on `lib/b.ex` at compile time and address it

    3. Alternatively, run `mix xref trace lib/b.ex` and make sure it does
       not depend on any other module in your project because a compile
       dependency makes those runtime dependencies also compile time by transitivity

  We outline all options for `mix xref explain` and `mix xref trace` and
  the types of dependencies over the following sections.

  If you don't have compile cycles in your project, that's a good beginning,
  but you want to avoid any compile-connected dependencies in general, as they
  may become cycles in the future. To verify the general health of your project,
  you may run:

      $ mix xref graph --format stats

  This command will show general information about the project, but focus on
  compile-connected dependencies. At the bottom, you may see the following report:

      Top 10 compile-connected files with most transitive dependencies:
        * lib/livebook/utils.ex (29 transitive dependencies, 1 compile-time dependent)
        * lib/livebook/live_markdown.ex (29 transitive dependencies, 1 compile-time dependent)
        * lib/livebook/config.ex (29 transitive dependencies, 1 compile-time dependent)

  You can see the first file, "lib/livebook/utils.ex", is depended on at
  compile-time, and depends on several other dependencies. If any of those
  transitive dependencies change, the compile-time dependents will have to
  recompile too. Use `mix xref explain lib/livebook/utils.ex` to understand
  these relationships and explore next steps.

  Finally, this task also provides low-level access to the underlying dependency
  graph. For example, you can list all files that depend on a given file at
  compile-time with:

      $ mix xref graph --sink lib/livebook/utils.ex --label compile --only-nodes

  And you can find the files lib/livebook/utils.ex depends on like this:

      $ mix xref graph --source lib/livebook/utils.ex --only-nodes

  Let's explore dependency types next and then learn what which
  `mix xref` command does in detail.

  ### Dependency types

  Elixir tracks three types of dependencies between modules: compile,
  exports, and runtime. If a module has a compile time dependency on
  another module, the caller module has to be recompiled whenever the
  callee changes (or any dependency of the callee changes).
  Let's see an example:

      # lib/a.ex
      defmodule A do
        @hello B.hello()
        def hello, do: @hello
      end

      # lib/b.ex
      defmodule B do
        def hello, do: "hello"
        def world, do: C.world()
      end

      # lib/c.ex
      defmodule C do
        def world, do: "world"
      end

  If `C.world/0` changes, `B` is marked as stale. `B` does not need to
  be recompiled, because it depends on `C` at runtime, but anything that
  depends on `B` at compile-time has to recompile, and that includes `A`.

  Compile-time dependencies are typically added when using macros or
  when invoking functions in the module body (outside of functions).
  This type of transitive compile-time dependencies, such as `A`
  depending on `C` at compile-time through `B`, are called compile-connected.

  Export dependencies are compile time dependencies on the module API,
  namely structs and its public definitions. For example, if you import
  a module but only use its functions, it is an export dependency. If
  you use a struct, it is an export dependency too. Export dependencies
  are only recompiled if the module API changes. Note, however, that compile
  time dependencies have higher precedence than exports. Therefore if
  you import a module and use its macros, it is a compile time dependency.

  Runtime dependencies are added whenever you invoke another module
  inside a function. Modules with runtime dependencies do not have
  to be compiled when the callee changes, unless there is a transitive
  compile or an outdated export time dependency between them.

  ## mix xref explain FILE

  Lists the files that depend on the given file at compile time and
  the files the given file depends on. It is typically used on the
  compile-connected files reported by `mix xref graph --format stats`,
  to understand which files are recompiled because of them and why.
  This mode is available since v1.21.0. Example:

      $ mix xref explain lib/b.ex
      lib/b.ex has 1 compile-time dependent and 4 transitive dependencies.

      Compile-time dependents:
        * lib/a.ex

      Direct dependencies of lib/b.ex (and the transitive dependencies of each):
        * lib/a.ex (4)
        * lib/c.ex (2)
        * lib/e.ex (0)

  Each compile-time dependent is recompiled whenever the given file or any
  of its transitive dependencies changes. In the example above, `lib/a.ex`
  is recompiled whenever `lib/b.ex` or any of the four files it depends on,
  directly or indirectly, changes. The number next to each direct dependency
  is its own number of transitive dependencies, which helps finding the
  dependencies to remove first.

  ## mix xref trace FILE

  Compiles the given file listing all dependencies within the same app.
  It includes the type and line for each one. Example:

      $ mix xref trace lib/my_app/router.ex

  The `--label` option may be given to keep only certain traces
  (compile, runtime or export):

      $ mix xref trace lib/my_app/router.ex --label compile

  If you have an umbrella application, we also recommend using the
  `--include-siblings` flag to see the dependencies from sibling
  applications. The `trace` command is not currently supported at the
  umbrella root.

  ### Example

  Imagine the given file lib/b.ex:

      defmodule B do
        import A
        A.macro()
        macro()
        A.fun()
        fun()
        def calls_macro, do: A.macro()
        def calls_fun, do: A.fun()
        def calls_struct, do: %A{}
      end

  `mix xref trace` will print:

      lib/b.ex:2: require A (export)
      lib/b.ex:3: call A.macro/0 (compile)
      lib/b.ex:4: import call A.macro/0 (compile)
      lib/b.ex:5: call A.fun/0 (compile)
      lib/b.ex:6: import call A.fun/0 (compile)
      lib/b.ex:7: call A.macro/0 (compile)
      lib/b.ex:8: call A.fun/0 (runtime)
      lib/b.ex:9: struct A (export)

  ## mix xref graph

  Emits a file dependency graph where an edge from `A` to `B` indicates
  that `A` (source) depends on `B` (sink).

      $ mix xref graph --format stats

  For any non-small project, the output of `mix xref graph` itself, without
  any additional flags, is not useful: once your project grows, it is hard
  to gather actionable feedback by looking at the graph as a whole. Instead,
  `mix xref graph` is better used as a "database", which can help you answer
  queries about your project.

  The following options are accepted:

    * `--exclude` - path to exclude. Can be repeated to exclude multiple paths.

    * `--label` - only shows relationships with the given label.
      The labels are "compile-connected", "compile", "export" and "runtime".
      By default, the `--label` option does not change how the graph is computed,
      it simply filters the printed graph to show only relationships with the given
      label. However, you can pass `--only-direct` to trim the graph to only the
      nodes that have the direct relationship given by label.

    * `--group` - provide comma-separated paths to consider as a group. Dependencies
      from and into multiple files of the group are considered a single dependency.
      Dependencies between the group elements are ignored. This is useful when you
      are computing compile and compile-connected dependencies and you want a
      series of files to be treated as one. The group is printed using the first path,
      with a `+` suffix. Can be repeated to create multiple groups.

    * `--only-direct` - keeps only files with the direct relationship
      given by `--label`

    * `--only-nodes` - only shows the node names (no edges).
      Generally useful with the `--sink` flag

    * `--source` - displays all files that the given source file
      references (directly or indirectly). Can be repeated to display
      references from multiple sources.

    * `--sink` - displays all files that reference the given file
      (directly or indirectly). Can be repeated.

    * `--min-cycle-size` - controls the minimum cycle size on formats
      like `stats` and `cycles`

    * `--min-cycle-label` - controls the minimum number of dependencies
      with the given `--label` on a cycle

    * `--min-transitive-dependencies` - controls the minimum number of
      transitive dependencies a file must have for compile-time dependencies
      on it to be considered compile-connected. It requires `--label compile-connected`
      and defaults to 1

    * `--format` - can be set to one of:

      * `pretty` - prints the graph to the terminal using Unicode characters.
        Each prints each file followed by the files it depends on. This is the
        default except on Windows;

      * `plain` - the same as pretty except ASCII characters are used instead of
        Unicode characters. This is the default on Windows;

      * `stats` - prints general statistics about the graph, including the
        compile-connected files with most transitive dependencies;

      * `cycles` - prints all strongly connected cycles in the graph;

      * `dot` - produces a DOT graph description, by default written to `xref_graph.dot`
        in the current directory.  See the documentation for the `--output` option to
        learn how to control where the file is written and other related details.

      * `json` *(since v1.19.0)* - produces a JSON file, by default written to
        `xref_graph.json` in the current directory.  See the documentation for the
        `--output` option to learn how to control where the file is written and other
        related details.

        The JSON format is always a two level map of maps. The top level keys
        specify source files, with their values containing maps whose keys specify
        sink files and whose values specify the type of relationship, which will
        be one of `compile`, `export` or `runtime`. Files which have no dependencies
        will be present in the top level map, and will have empty maps for values.

    * `--output` *(since v1.15.0)* - can be used to override the location of
      the files created by the `dot` and `json` formats. It can be set to

      * `-` - prints the output to standard output;

      * a path - writes the output graph to the given path

      If the output file already exists then it will be renamed in place
      to have a `.bak` suffix, possibly overwriting any existing `.bak` file.
      If this rename fails a fatal exception will be thrown.

  The `--source` and `--sink` options are particularly useful when trying to understand
  how the modules in a particular file interact with the whole system. You can combine
  those options with `--label` and `--only-nodes` to get all files that exhibit a certain
  property, for example:

      # To show all compile-connected relationships
      $ mix xref graph --label compile-connected

      # To get the tree that depend on lib/foo.ex at compile time
      $ mix xref graph --label compile --sink lib/foo.ex

      # To get all files that depend on lib/foo.ex at compile time
      $ mix xref graph --label compile --sink lib/foo.ex --only-nodes

      # To get all paths between two files
      $ mix xref graph --source lib/foo.ex --sink lib/bar.ex

      # To show general statistics about the graph
      $ mix xref graph --format stats

      # To show all cycles with at least one compile-time dependency
      $ mix xref graph --format cycles --label compile-connected

  ### Understanding the printed graph

  When `mix xref graph` runs, it will print a tree of the following
  format. Imagine the following code:

      # lib/a.ex
      defmodule A do
        IO.puts B.hello()
      end

      # lib/b.ex
      defmodule B do
        def hello, do: C.world()
      end

      # lib/c.ex
      defmodule C do
        def world, do: "hello world"
      end

  It will print:

      $ mix xref graph
      lib/a.ex
      └── lib/b.ex (compile)
      lib/b.ex
      └── lib/c.ex
      lib/c.ex

  This tree means that `lib/a.ex` depends on `lib/b.ex` at compile
  time. And `lib/b.ex` depends on `lib/c.ex` at runtime. This is often
  problematic because if `lib/c.ex` changes, `lib/a.ex` also has to
  recompile due to this indirect compile time dependency. When you pass
  `--label compile`, the graph shows only the compile-time dependencies:

      $ mix xref graph --label compile
      lib/a.ex
      └── lib/b.ex (compile)

  The `--label compile` flag removes all non-compile dependencies. However,
  this can be misleading because having direct compile time dependencies is
  not necessarily an issue. The biggest concern are the transitive compile
  time dependencies. You can get all compile time dependencies that cause
  transitive compile time dependencies by using `--label compile-connected`:

      $ mix xref graph --label compile-connected
      lib/a.ex
      └── lib/b.ex (compile)

  The above says `lib/a.ex` depends on `lib/b.ex` and that causes transitive
  compile time dependencies - as we know, `lib/a.ex` also depends on `lib/c.ex`.
  We can retrieve those transitive dependencies by passing `lib/b.ex` as
  `--source` to `mix xref graph`:

      $ mix xref graph --source lib/b.ex
      lib/b.ex
      └── lib/c.ex

  Similarly, you can use the `--label compile` and the `--sink` flag to find
  all compile time dependencies that will recompile once the sink changes:

      $ mix xref graph --label compile --sink lib/c.ex
      lib/a.ex
      └── lib/b.ex (compile)

  If you have an umbrella application, we also recommend using the
  `--include-siblings` flag to see the dependencies from sibling
  applications. When invoked at the umbrella root, the `graph`
  command lists files from all umbrella children relative to the umbrella
  root (for example, `apps/foo/lib/foo.ex`). Inside a child, sibling files
  are relative to that child (for example, `../foo/lib/foo.ex`).
  The `--source`, `--sink`, `--exclude`, and `--group` options accept
  these displayed paths. They also accept an app-relative path such as
  `lib/foo.ex` when it identifies a single file. An exact match for a
  displayed path takes precedence.

  ### Understanding the printed cycle

  If you run `mix xref graph --format cycles`, Elixir will print cycles
  of shape:

      Cycle of length 3:

          lib/c.ex
          lib/b.ex
          lib/a.ex (compile)

  More precisely, `xref` is printing the [strongly connected components](https://en.wikipedia.org/wiki/Strongly_connected_component)
  in the dependency graph, which is (roughly speaking) the largest set of
  files which are part of a dependency cycle involving these files.

  For this reason, files may have multiple relationships between them, and
  therefore the cycles are not printed in order. The label reflects the
  highest type of relationship between the given file and any other file in
  the cycle. In the example above, it means `lib/a.ex` depends on something
  else in the cycle at compile-time.  Those are exactly the type of dependencies
  we want to avoid, and you can ask `mix xref` to only print graphs with
  with compile dependencies in them by passing the `--label` flag:

      $ mix xref graph --format cycles --label compile-connected

  ### Continuous integration checks

  Once you have addressed the cycles and the compile-connected dependencies
  in your project, you can use `--fail-above` to keep new ones from being
  introduced, for example by running the commands below in your continuous
  integration server:

      $ mix xref graph --format cycles --label compile-connected --fail-above 0
      $ mix xref graph --label compile-connected --fail-above 0

  The first one fails if there is any cycle with a compile-time dependency,
  the second one if there is any compile-connected dependency.

  In practice, not all compile-connected dependencies are a problem. For
  example, many files may depend at compile-time on a file that only depends
  on a small helper, which rarely changes. Instead of raising the threshold
  given to `--fail-above`, you can leave those dependencies out of the check
  in three different ways:

    * `--exclude lib/helper.ex` removes the given file from the graph,
      alongside all dependencies from and to it

    * `--group lib/schema.ex,lib/helper.ex` treats the given files as a
      single one. Dependencies between them are ignored and, if they do not
      depend on any other file, compile-time dependencies on them are no
      longer compile-connected

    * `--min-transitive-dependencies 5` only considers the compile-time
      dependencies on files with at least 5 transitive dependencies,
      without having to list any file:

          $ mix xref graph --label compile-connected --min-transitive-dependencies 5 --fail-above 0

      To choose the value, `mix xref graph --format stats` lists the
      compile-connected files with most transitive dependencies and
      `mix xref explain FILE` shows the number for a given file

  ## Shared options

  Those options are shared across all modes:

    * `--fail-above` - generates a failure if the relevant metric is above the
      given threshold. Applies to all modes except `mix xref graph --format stats`
      and `mix xref explain`.

    * `--include-siblings` - includes dependencies that have `:in_umbrella` set
      to true in the current project in the reports. This can be used to find
      callers or to analyze graphs between projects (it applies only to `trace`
      subcommand)

    * `--no-compile` - does not compile even if files require compilation

    * `--no-deps-check` - does not check dependencies

    * `--no-archives-check` - does not check archives

    * `--no-elixir-version-check` - does not check the Elixir version from mix.exs

  """

  @switches [
    archives_check: :boolean,
    compile: :boolean,
    deps_check: :boolean,
    elixir_version_check: :boolean,
    exclude: :keep,
    fail_above: :integer,
    format: :string,
    group: :keep,
    include_siblings: :boolean,
    label: :string,
    only_nodes: :boolean,
    only_direct: :boolean,
    sink: :keep,
    source: :keep,
    min_cycle_size: :integer,
    min_cycle_label: :integer,
    min_transitive_dependencies: :integer,
    output: :string
  ]

  @impl true
  def run(args) do
    Mix.Task.run("compile", args)
    Mix.Task.reenable("xref")

    {opts, args} = OptionParser.parse!(args, strict: @switches)

    case args do
      ["callers", module] ->
        no_umbrella!("callers")
        handle_callers(module, opts)

      ["trace", file] ->
        no_umbrella!("trace")
        handle_trace(file, opts)

      ["graph"] ->
        handle_graph(opts)

      ["explain", file] ->
        handle_explain(file, opts)

      # TODO: Remove on v2.0
      ["deprecated"] ->
        Mix.shell().error(
          "The deprecated check has been moved to the compiler and has no effect now"
        )

      # TODO: Remove on v2.0
      ["unreachable"] ->
        Mix.shell().error(
          "The unreachable check has been moved to the compiler and has no effect now"
        )

      _ ->
        Mix.raise(
          "No argument was given to xref command. Run \"mix help xref\" for more information"
        )
    end
  end

  defp no_umbrella!(task) do
    if Mix.Project.umbrella?() do
      Mix.raise(
        "mix xref #{task} is not supported in the umbrella root. Please run it inside the umbrella applications instead"
      )
    end
  end

  @doc """
  Returns a list of information of all the runtime function calls in the project.

  Each item in the list is a map with the following keys:

    * `:callee` - a tuple containing the module, function, and arity of the call
    * `:line` - an integer representing the line where the function is called
    * `:file` - a binary representing the file where the function is called
    * `:caller_module` - the module where the function is called

  This function returns an empty list when used at the root of an umbrella
  project because there is no compile manifest to extract the function call
  information from. To get the function calls of each child in an umbrella,
  execute the function at the root of each individual application.
  """
  @deprecated "Use compilation tracers described in the Code module"
  @spec calls(keyword()) :: [
          %{
            callee: {module(), atom(), arity()},
            line: integer(),
            file: String.t()
          }
        ]
  def calls(opts \\ []) do
    for {manifest, _dir} <- manifests(opts),
        {source, source(modules: modules)} <- read_manifest(manifest) |> elem(1),
        module <- modules,
        call <- collect_calls(source, module),
        do: call
  end

  defp collect_calls(source, module) do
    with [_ | _] = path <- :code.which(module),
         {:ok, {_, [debug_info: debug_info]}} <- :beam_lib.chunks(path, [:debug_info]),
         {:debug_info_v1, backend, data} <- debug_info,
         {:ok, %{definitions: defs}} <- backend.debug_info(:elixir_v1, module, data, []),
         do: walk_definitions(module, source, defs),
         else: (_ -> [])
  end

  defp walk_definitions(module, file, definitions) do
    state = %{
      file: file,
      module: module,
      calls: []
    }

    state = Enum.reduce(definitions, state, &walk_definition/2)
    state.calls
  end

  defp walk_definition({_function, _kind, meta, clauses}, state) do
    with_file_meta(state, meta, fn state ->
      Enum.reduce(clauses, state, &walk_clause/2)
    end)
  end

  defp with_file_meta(%{file: original_file} = state, meta, fun) do
    case Keyword.fetch(meta, :file) do
      {:ok, {meta_file, _}} ->
        state = fun.(%{state | file: meta_file})
        %{state | file: original_file}

      :error ->
        fun.(state)
    end
  end

  defp walk_clause({_meta, args, _guards, body}, state) do
    state = walk_expr(args, state)
    walk_expr(body, state)
  end

  # &Mod.fun/arity
  defp walk_expr({:&, meta, [{:/, _, [{{:., _, [module, fun]}, _, []}, arity]}]}, state)
       when is_atom(module) and is_atom(fun) do
    add_call(module, fun, arity, meta, state)
  end

  # Mod.fun(...)
  defp walk_expr({{:., _, [module, fun]}, meta, args}, state)
       when is_atom(module) and is_atom(fun) do
    state = add_call(module, fun, length(args), meta, state)
    walk_expr(args, state)
  end

  # %Module{...}
  defp walk_expr({:%, meta, [module, {:%{}, _meta, args}]}, state)
       when is_atom(module) and is_list(args) do
    state = add_call(module, :__struct__, 0, meta, state)
    walk_expr(args, state)
  end

  # Function call
  defp walk_expr({left, _meta, right}, state) when is_list(right) do
    state = walk_expr(right, state)
    walk_expr(left, state)
  end

  # {x, y}
  defp walk_expr({left, right}, state) do
    state = walk_expr(right, state)
    walk_expr(left, state)
  end

  # [...]
  defp walk_expr(list, state) when is_list(list) do
    Enum.reduce(list, state, &walk_expr/2)
  end

  defp walk_expr(_other, state) do
    state
  end

  defp add_call(module, fun, arity, meta, state) do
    call = %{
      callee: {module, fun, arity},
      caller_module: state.module,
      file: state.file,
      line: meta[:line]
    }

    %{state | calls: [call | state.calls]}
  end

  ## Modes

  defp handle_callers(module, opts) do
    module = parse_module(module)

    file_callers =
      for {manifest, _dir} <- manifests(opts),
          {source_path, source_entry} <- read_manifest(manifest) |> elem(1),
          reference = reference(module, source_entry),
          do: {source_path, reference}

    for {file, type} <- Enum.sort(file_callers) do
      Mix.shell().info([file, " (", type, ")"])
    end

    check_failure(:references, length(file_callers), opts[:fail_above])
  end

  defp handle_trace(file, opts) do
    set =
      for app <- apps(opts),
          modules = Application.spec(app, :modules),
          module <- modules,
          into: MapSet.new(),
          do: module

    new = [ignore_already_consolidated: true, ignore_module_conflict: true, tracers: [__MODULE__]]
    old = Code.compiler_options(new)
    ets = :ets.new(__MODULE__, [:named_table, :duplicate_bag, :public])
    :ets.insert(ets, [{:config, set, trace_label(opts[:label])}])

    try do
      Code.compile_file(file)
    else
      _ ->
        :ets.delete(ets, :modules)

        traces =
          try do
            print_traces(Enum.sort(:ets.lookup_element(__MODULE__, :entry, 2)))
          rescue
            _ -> []
          end

        check_failure(:traces, length(traces), opts[:fail_above])
    after
      :ets.delete(ets)
      Code.compiler_options(old)
    end
  end

  defp handle_graph(opts) do
    label = label_filter(opts[:label])

    if min = opts[:min_transitive_dependencies] do
      if label != :compile_connected do
        Mix.raise("--min-transitive-dependencies requires --label compile-connected")
      end

      if min <= 0 do
        Mix.raise("--min-transitive-dependencies must be greater than 0")
      end
    end

    {direct_filter, transitive_filter} =
      if opts[:only_direct], do: {label, :all}, else: {:all, label}

    {references, paths} = file_references(direct_filter, opts)
    write_graph(references, paths, transitive_filter, opts)
  end

  ## Explain

  defp handle_explain(file, opts) do
    {references, paths} = file_references(:all, opts)
    file = resolve_file(file, paths)

    if not is_map_key(references, file) do
      Mix.raise("File could not be found: #{file}")
    end

    shell = Mix.shell()

    dependents =
      Enum.sort(for {dependent, deps} <- references, {^file, :compile} <- deps, do: dependent)

    {transitive, dependencies} =
      with_digraph(references, fn graph ->
        dependencies =
          references
          |> Map.fetch!(file)
          |> Enum.map(fn {dependency, _type} ->
            {count_transitive(graph, dependency), dependency}
          end)
          |> Enum.sort(:desc)

        {count_transitive(graph, file), dependencies}
      end)

    dependents_count =
      pluralize(length(dependents), "compile-time dependent", "compile-time dependents")

    transitive_count = pluralize(transitive, "transitive dependency", "transitive dependencies")
    shell.info("#{file} has #{dependents_count} and #{transitive_count}.")

    if dependents != [] do
      shell.info("\nCompile-time dependents:")
      for dependent <- dependents, do: shell.info("  * #{dependent}")
    end

    if dependencies != [] do
      shell.info("\nDirect dependencies of #{file} (and the transitive dependencies of each):")
      for {count, dependency} <- dependencies, do: shell.info("  * #{dependency} (#{count})")
    end

    if dependents != [] and dependencies != [] do
      shell.info("""

      Each compile-time dependent is recompiled whenever #{file} or any of its
      transitive dependencies changes. To avoid it, you can either:

        1. Run "mix xref trace DEPENDENT --label compile" to find where a dependent
           depends on #{file} at compile time and remove that dependency

        2. Remove dependencies from #{file}, starting with the direct dependencies
           with most transitive dependencies\
      """)
    end

    :ok
  end

  ## Callers

  defp parse_module(module) do
    case Mix.Utils.parse_mfa(module) do
      {:ok, [module]} -> module
      _ -> Mix.raise("xref callers MODULE expects a MODULE, got: " <> module)
    end
  end

  defp reference(module, source) do
    cond do
      module in source(source, :compile_references) -> "compile"
      module in source(source, :export_references) -> "export"
      module in source(source, :runtime_references) -> "runtime"
      true -> nil
    end
  end

  ## Trace

  @doc false
  def trace({:alias_reference, meta, module}, env) when env.module != module do
    case env do
      %{function: nil} -> add_trace(:compile, :alias, module, module, meta, env)
      %{context: nil} -> add_trace(:runtime, :alias, module, module, meta, env)
      %{} -> :ok
    end
  end

  def trace({:require, meta, module, _opts}, env),
    do: add_trace(require_mode(meta), :require, module, module, meta, env)

  def trace({:struct_expansion, meta, module, _keys}, env),
    do: add_trace(struct_mode(meta, env), :struct, module, module, meta, env)

  def trace({:remote_function, meta, module, function, arity}, env),
    do: add_trace(mode(env), :call, module, {module, function, arity}, meta, env)

  def trace({:remote_macro, meta, module, function, arity}, env),
    do: add_trace(:compile, :call, module, {module, function, arity}, meta, env)

  def trace({:imported_function, meta, module, function, arity}, env),
    do: add_trace(mode(env), :import, module, {module, function, arity}, meta, env)

  def trace({:imported_macro, meta, module, function, arity}, env),
    do: add_trace(:compile, :import, module, {module, function, arity}, meta, env)

  def trace(_event, _env),
    do: :ok

  defp require_mode(meta), do: if(meta[:from_macro], do: :compile, else: :export)

  defp struct_mode(_meta, _env), do: :export

  defp mode(%{function: nil}), do: :compile
  defp mode(_), do: :runtime

  defp add_trace(mode, type, module, module_or_mfa, meta, env) do
    [{:config, modules, label}] = :ets.lookup(__MODULE__, :config)

    if module in modules and (label == nil or mode == label) do
      line = meta[:line] || env.line
      :ets.insert(__MODULE__, {:entry, {env.file, line, module_or_mfa, mode, type}})
    end

    :ok
  end

  defp print_traces(entries) do
    # We don't want to show aliases if there is an entry of the same type
    non_aliases =
      for {_file, _line, module_or_mfa, mode, type} <- entries,
          type != :alias,
          into: %{},
          do: {{trace_module(module_or_mfa), mode}, []}

    shell = Mix.shell()

    for {file, line, module_or_mfa, mode, type} <- entries,
        type != :alias or not Map.has_key?(non_aliases, {module_or_mfa, mode}) do
      shell.info([
        Exception.format_file_line(Path.relative_to_cwd(file), line),
        ?\s,
        trace_type(type),
        ?\s,
        format_module_or_mfa(module_or_mfa),
        " (#{mode})"
      ])

      :ok
    end
  end

  defp trace_type(:import), do: "import call"
  defp trace_type(other), do: Atom.to_string(other)

  defp trace_label(nil), do: nil
  defp trace_label("compile"), do: :compile
  defp trace_label("export"), do: :export
  defp trace_label("runtime"), do: :runtime
  defp trace_label(other), do: Mix.raise("Unknown --label #{other} in mix xref trace")

  defp trace_module({m, _, _}), do: m
  defp trace_module(m), do: m

  defp format_module_or_mfa({m, f, a}), do: Exception.format_mfa(m, f, a)
  defp format_module_or_mfa(m), do: inspect(m)

  ## Graph

  defp merge_groups(file_references, comma_separated_groups, paths) do
    for group_paths <- comma_separated_groups,
        reduce: {file_references, %{}} do
      {file_references, aliases} ->
        group_paths
        |> String.split(",", trim: true)
        |> Enum.map(&resolve_file(&1, paths))
        |> check_files(file_references, :group)
        |> group(file_references, aliases)
    end
  end

  @type_order %{
    compile: 0,
    export: 1,
    nil: 2
  }

  # Group the given paths.
  # In graph theory vocabulary, this is done by vertex identification
  # and removal of edges between contracting vertices.
  defp group(paths, file_references, aliases) do
    group_name = hd(paths) <> "+"
    aliases = paths |> Map.new(&{&1, group_name}) |> Map.merge(aliases)

    # Merge the references *from* the paths to group
    {from_group, file_references} = Map.split(file_references, paths)

    file_references =
      Map.put(file_references, group_name, merge_references_from_group(from_group))

    # Remap the references *to* the merged group
    file_references =
      Map.new(file_references, fn {file, references} ->
        {file, remap_references_to_group(references, aliases, group_name)}
      end)

    # Remove the resulting reference from the merged group to itself, if there is one
    file_references = Map.update!(file_references, group_name, &List.keydelete(&1, group_name, 0))

    {file_references, aliases}
  end

  # Calculate the references from the merged group by concatenating all the references
  # from its components; in case of duplicates keep the one with the most important type.
  defp merge_references_from_group(file_references_to_merge) do
    file_references_to_merge
    |> Map.values()
    |> Enum.concat()
    |> Enum.sort_by(fn {_ref, type} -> @type_order[type] end)
    |> Enum.uniq_by(fn {ref, _type} -> ref end)
    |> Enum.sort()
  end

  defp remap_references_to_group(references, aliases, group_name) do
    case Enum.split_with(references, fn {ref, _type} -> Map.has_key?(aliases, ref) end) do
      {[], _all_references} ->
        references

      {refs_to_merge, other_refs} ->
        type =
          refs_to_merge
          |> Enum.map(fn {_ref, type} -> type end)
          |> Enum.min_by(&@type_order[&1])

        Enum.sort([{group_name, type} | other_refs])
    end
  end

  defp exclude(file_references, nil), do: file_references

  defp exclude(file_references, excluded) do
    excluded_set = MapSet.new(excluded)

    file_references
    |> Map.drop(excluded)
    |> Map.new(fn {key, list} ->
      {key, Enum.reject(list, fn {ref, _kind} -> MapSet.member?(excluded_set, ref) end)}
    end)
  end

  defp label_filter(nil), do: :all
  defp label_filter("compile"), do: :compile
  defp label_filter("export"), do: :export
  defp label_filter("runtime"), do: nil
  defp label_filter("compile-connected"), do: :compile_connected
  defp label_filter(other), do: Mix.raise("Unknown --label #{other} in mix xref graph")

  defp file_references(:compile_connected, _opts) do
    Mix.raise("Cannot use --only-direct with --label=compile-connected")
  end

  defp file_references(filter, opts) do
    module_sources_list =
      for {manifest_path, dir} <- manifests(opts),
          {manifest_modules, manifest_sources} = read_manifest(manifest_path),
          {module, module(sources: sources)} <- manifest_modules,
          source_path <- sources,
          source_entry = manifest_sources[source_path],
          do: {module, graph_source_path(source_path, dir), source_path, source_entry}

    module_sources = Map.new(module_sources_list, fn {module, file, _, _} -> {module, file} end)

    references =
      Map.new(module_sources_list, fn {current, file, _, source_entry} ->
        source(
          runtime_references: runtime,
          export_references: exports,
          compile_references: compile
        ) = source_entry

        compile_references =
          modules_to_nodes(compile, :compile, current, file, module_sources, filter)

        export_references =
          modules_to_nodes(exports, :export, current, file, module_sources, filter)

        runtime_references =
          modules_to_nodes(runtime, nil, current, file, module_sources, filter)

        references =
          runtime_references
          |> Map.merge(export_references)
          |> Map.merge(compile_references)
          |> Enum.to_list()

        {file, references}
      end)

    # Exact graph paths take precedence over app-relative names.
    paths =
      for {_, file, path, _} <- module_sources_list,
          not is_map_key(references, path),
          uniq: true,
          do: {path, file}

    {references, Enum.group_by(paths, &elem(&1, 0), &elem(&1, 1))}
  end

  defp graph_source_path(path, nil), do: path
  defp graph_source_path(path, dir), do: Path.absname(path, dir)

  defp modules_to_nodes(_, label, _, _, _, filter) when filter != :all and label != filter do
    %{}
  end

  defp modules_to_nodes(modules, label, current, file, module_sources, _filter) do
    for module <- modules,
        module != current,
        source_path = module_sources[module],
        file != source_path,
        do: {source_path, label},
        into: %{}
  end

  @humanize_option %{
    group: "Group files",
    source: "Sources",
    sink: "Sinks",
    exclude: "Excluded files"
  }

  defp resolve_file(file, paths) do
    case paths do
      %{^file => [path]} ->
        path

      %{^file => candidates} ->
        Mix.raise(
          "#{file} is ambiguous, use one of: #{candidates |> Enum.sort() |> Enum.join(", ")}"
        )

      %{} ->
        file
    end
  end

  defp get_files(what, opts, file_references, aliases, paths) do
    files =
      for path <- Keyword.get_values(opts, what) do
        file = resolve_file(path, paths)
        Map.get(aliases, file, file)
      end

    check_files(files, file_references, what)
  end

  defp check_files(files, file_references, what) do
    case files -- Map.keys(file_references) do
      [_ | _] = missing ->
        Mix.raise("#{@humanize_option[what]} could not be found: #{Enum.join(missing, ", ")}")

      _ ->
        :ok
    end

    if files == [], do: nil, else: files
  end

  defp write_graph(all_references, paths, filter, opts) do
    {all_references, aliases} =
      merge_groups(all_references, Keyword.get_values(opts, :group), paths)

    all_references =
      exclude(all_references, get_files(:exclude, opts, all_references, aliases, paths))

    sources = get_files(:source, opts, all_references, aliases, paths)
    sinks = get_files(:sink, opts, all_references, aliases, paths)

    file_references =
      cond do
        sinks -> sink_tree(all_references, sinks)
        sources -> source_tree(all_references, sources)
        true -> all_references
      end

    {found, count} =
      case opts[:format] do
        "dot" ->
          {roots, callback, count} =
            roots_and_callback(file_references, filter, sources, sinks, opts)

          file_spec =
            Mix.Utils.write_dot_graph!(
              "xref_graph.dot",
              "xref graph",
              Enum.sort(roots),
              callback,
              opts
            )

          if file_spec != "-" do
            png_file_spec = (file_spec |> Path.rootname() |> Path.basename()) <> ".png"

            """
            Generated "#{Path.relative_to_cwd(file_spec)}". To generate a PNG:

               dot -Tpng #{inspect(file_spec)} -o #{inspect(png_file_spec)}

            For more options see https://www.graphviz.org/.
            """
            |> String.trim_trailing()
            |> Mix.shell().info()
          end

          {:references, count}

        "stats" ->
          print_stats(file_references, filter, opts)
          {:stats, 0}

        "cycles" ->
          {:cycles, print_cycles(file_references, filter, opts)}

        "json" ->
          {roots, callback, count} =
            roots_and_callback(file_references, filter, sources, sinks, opts)

          file_spec =
            Mix.Utils.write_json_tree!("xref_graph.json", Enum.sort(roots), callback, opts)

          if file_spec != "-" do
            Mix.shell().info("Generated \"#{file_spec}\".")
          end

          {:references, count}

        other when other in [nil, "plain", "pretty"] ->
          {roots, callback, count} =
            roots_and_callback(file_references, filter, sources, sinks, opts)

          Mix.Utils.print_tree(Enum.sort(roots), callback, opts)

          if sources do
            # We compute the tree again in case sinks are also given
            file_references = source_tree(all_references, sources)
            print_sources_cycles(file_references, sources, opts)
          end

          {:references, count}

        other ->
          Mix.raise("Unknown --format #{other} in mix xref graph")
      end

    check_failure(found, count, opts[:fail_above])
  end

  defp source_tree(file_references, keys) do
    Enum.reduce(keys, %{}, fn key, acc ->
      source_tree(file_references, key, acc)
    end)
  end

  defp source_tree(file_references, key, acc) do
    nodes = file_references[key]

    if is_nil(nodes) or Map.has_key?(acc, key) do
      acc
    else
      acc = Map.put(acc, key, nodes)

      Enum.reduce(nodes, acc, fn {key, _type}, acc ->
        source_tree(file_references, key, acc)
      end)
    end
  end

  defp sink_tree(file_references, keys) do
    tree =
      file_references
      |> invert_references()
      |> source_tree(keys)
      |> invert_references()

    # Sinks without references inside the tree are not
    # keys after inverting, so we add them back as nodes
    Enum.reduce(keys, tree, &Map.put_new(&2, &1, []))
  end

  defp invert_references(file_references) do
    Enum.reduce(file_references, %{}, fn {file, references}, acc ->
      Enum.reduce(references, acc, fn {file_reference, type}, acc ->
        Map.update(acc, file_reference, [{file, type}], &[{file, type} | &1])
      end)
    end)
  end

  defp roots_and_callback(file_references, filter, sources, sinks, opts) do
    # Filter according to non direct label
    file_references = transitive_filter(file_references, filter, opts)

    # If a label is given, remove empty root nodes
    file_references =
      if opts[:label] do
        for {_, [_ | _]} = pair <- file_references, into: %{}, do: pair
      else
        file_references
      end

    roots =
      if sources do
        Enum.map(sources, &{&1, nil})
      else
        file_references
        |> Map.drop(sinks || [])
        |> Enum.map(&{elem(&1, 0), nil})
      end

    callback = fn {file, type} ->
      children = if opts[:only_nodes], do: [], else: Map.get(file_references, file, [])
      type = type && "(#{type})"
      {{file, type}, Enum.sort(children)}
    end

    {roots, callback, count_references(file_references)}
  end

  defp count_references(file_references) do
    Enum.reduce(file_references, 0, fn {_, refs}, total -> total + length(refs) end)
  end

  defp transitive_filter_fn(file_references, :compile_connected, opts) do
    if min = opts[:min_transitive_dependencies] do
      # Only files with compile-time dependents can be compile-connected,
      # so we only compute the transitive dependencies of those
      files = for {_file, deps} <- file_references, {dep, :compile} <- deps, uniq: true, do: dep

      connected =
        with_digraph(file_references, fn graph ->
          for file <- files, count_transitive(graph, file) >= min, into: MapSet.new(), do: file
        end)

      fn {key, type} -> type == :compile and MapSet.member?(connected, key) end
    else
      fn {key, type} -> type == :compile and match?([_ | _], file_references[key] || []) end
    end
  end

  defp transitive_filter_fn(_file_references, filter, _opts),
    do: fn {_key, type} -> type == filter end

  defp transitive_filter(file_references, :all, _opts), do: file_references

  defp transitive_filter(file_references, filter, opts) do
    filter_fn = transitive_filter_fn(file_references, filter, opts)

    for {key, children} <- file_references,
        into: %{},
        do: {key, Enum.filter(children, filter_fn)}
  end

  defp print_stats(references, filter, opts) do
    with_digraph(references, fn graph ->
      shell = Mix.shell()

      counters =
        Enum.reduce(references, %{compile: 0, export: 0, nil: 0}, fn {_, deps}, acc ->
          Enum.reduce(deps, acc, fn {_, value}, acc ->
            Map.update!(acc, value, &(&1 + 1))
          end)
        end)

      shell.info("Tracked files: #{map_size(references)} (nodes)")
      shell.info("Compile dependencies: #{counters.compile} (edges)")
      shell.info("Exports dependencies: #{counters.export} (edges)")
      shell.info("Runtime dependencies: #{counters.nil} (edges)")
      shell.info("Cycles: #{length(cycles(graph, filter, opts))}")

      filter_fn = transitive_filter_fn(references, filter, opts)

      outgoing =
        references
        |> Enum.map(fn {file, _} -> {out_stats_filter(graph, file, filter, filter_fn), file} end)
        |> Enum.sort(:desc)
        |> Enum.take(10)

      shell.info("\nTop #{length(outgoing)} files with most outgoing dependencies:")
      for {count, file} <- outgoing, do: shell.info("  * #{file} (#{count})")

      incoming =
        references
        |> Enum.map(fn {file, _} -> {in_stats_filter(graph, file, filter, filter_fn), file} end)
        |> Enum.sort(:desc)
        |> Enum.take(10)

      shell.info("\nTop #{length(incoming)} files with most incoming dependencies:")
      for {count, file} <- incoming, do: shell.info("  * #{file} (#{count})")

      compile_connected_fn = transitive_filter_fn(references, :compile_connected, opts)

      # Maps each compile-connected file to the number
      # of files that depend on it at compile time
      compile_connected =
        for {_file, deps} <- references,
            {dep, _type} = pair <- deps,
            compile_connected_fn.(pair),
            reduce: %{} do
          acc -> Map.update(acc, dep, 1, &(&1 + 1))
        end

      transitive =
        compile_connected
        |> Enum.map(fn {file, dependents} ->
          {count_transitive(graph, file), dependents, file}
        end)
        |> Enum.sort(:desc)
        |> Enum.take(10)

      if transitive == [] do
        shell.info("\nNo compile-connected files found")
      else
        shell.info(
          "\nTop #{length(transitive)} compile-connected files with most transitive dependencies:"
        )

        for {count, dependents, file} <- transitive do
          count = pluralize(count, "transitive dependency", "transitive dependencies")
          dependents = pluralize(dependents, "compile-time dependent", "compile-time dependents")
          shell.info("  * #{file} (#{count}, #{dependents})")
        end
      end
    end)
  end

  defp count_transitive(graph, file) do
    length(:digraph_utils.reachable([file], graph)) - 1
  end

  defp pluralize(0, _singular, plural), do: "no #{plural}"
  defp pluralize(1, singular, _plural), do: "1 #{singular}"
  defp pluralize(count, _singular, plural), do: "#{count} #{plural}"

  defp out_stats_filter(graph, file, :all, _filter_fn), do: :digraph.out_degree(graph, file)

  defp out_stats_filter(graph, file, _filter, filter_fn) do
    graph
    |> :digraph.out_neighbours(file)
    |> Enum.count(fn v ->
      {_edge, _v1, _v2, label} = :digraph.edge(graph, {file, v})
      filter_fn.({v, label})
    end)
  end

  defp in_stats_filter(graph, file, :all, _filter_fn), do: :digraph.in_degree(graph, file)

  defp in_stats_filter(graph, file, _filter, filter_fn) do
    graph
    |> :digraph.in_neighbours(file)
    |> Enum.count(fn v ->
      {_edge, _v1, _v2, label} = :digraph.edge(graph, {v, file})
      filter_fn.({file, label})
    end)
  end

  defp with_digraph(references, callback) do
    graph = :digraph.new()

    try do
      for {file, _} <- references do
        :digraph.add_vertex(graph, file)
      end

      for {file, deps} <- references, {dep, label} <- deps do
        :digraph.add_edge(graph, {file, dep}, file, dep, label)
      end

      callback.(graph)
    after
      :digraph.delete(graph)
    end
  end

  defp cycles(graph, filter, opts) do
    # Vertices order in cyclic_strong_components/1 return is arbitrary and changes between
    # OTP versions, sorting is necessary to make the output stable across versions.
    cycles =
      graph
      |> :digraph_utils.cyclic_strong_components()
      |> Enum.map(&{length(&1), add_labels(&1, graph)})

    cycles =
      if min = opts[:min_cycle_size] do
        Enum.filter(cycles, &(elem(&1, 0) >= min))
      else
        cycles
      end

    min_cycle_label =
      if integer = opts[:min_cycle_label] do
        if filter == :all do
          Mix.raise("--min-cycle-label requires the --label option to be given")
        end

        if integer <= 0 do
          Mix.raise("--min-cycle-label must be greater than 0")
        end

        integer
      else
        1
      end

    # :compile_connected is the same as :compile
    if cycle_fn = cycle_filter_fn(filter) do
      Enum.filter(cycles, fn {_length, cycle} ->
        Enum.count_until(cycle, cycle_fn, min_cycle_label) == min_cycle_label
      end)
    else
      cycles
    end
  end

  # In cycles, a compile connected is compile
  defp cycle_filter_fn(:all), do: nil
  defp cycle_filter_fn(:compile_connected), do: cycle_filter_fn(:compile)
  defp cycle_filter_fn(filter), do: fn {_node, type} -> type == filter end

  defp add_labels(vertices, graph) do
    set = MapSet.new(vertices)

    vertices
    |> Enum.map(fn v ->
      {v,
       graph
       |> :digraph.out_neighbours(v)
       |> cycle_label(set, graph, v, false)}
    end)
    |> Enum.sort()
  end

  defp cycle_label([out | outs], set, graph, v, export?) do
    case out in set && :digraph.edge(graph, {v, out}) do
      {_, _, _, :compile} -> :compile
      {_, _, _, :export} -> cycle_label(outs, set, graph, v, true)
      _ -> cycle_label(outs, set, graph, v, export?)
    end
  end

  defp cycle_label([], _set, _graph, _v, export?) do
    if export?, do: :export, else: nil
  end

  defp print_cycles(references, filter, opts) do
    with_digraph(references, fn graph ->
      shell = Mix.shell()

      case graph |> cycles(filter, opts) |> Enum.sort(:desc) do
        [] ->
          shell.info("No cycles found")
          0

        cycles ->
          shell.info("#{length(cycles)} cycles found. Showing them in decreasing size:\n")

          for {length, cycle} <- cycles do
            meta =
              cycle
              |> Enum.reduce({0, 0}, fn
                {_, :compile}, {compile, export} -> {compile + 1, export}
                {_, :export}, {compile, export} -> {compile, export + 1}
                {_, _}, {compile, export} -> {compile, export}
              end)
              |> case do
                {0, 0} ->
                  ""

                {compile, export} ->
                  info =
                    if(compile > 0, do: ["#{compile} compile"], else: []) ++
                      if(export > 0, do: ["#{export} export"], else: [])

                  " (" <> Enum.join(info, ", ") <> ")"
              end

            shell.info("Cycle of length #{length}#{meta}:\n")

            for {node, type} <- cycle do
              shell.info(
                case type do
                  :compile -> [:red, "    #{node} (compile)"]
                  :export -> "    #{node} (export)"
                  _ -> "    #{node}"
                end
              )
            end

            shell.info("")
          end

          length(cycles)
      end
    end)
  end

  defp print_sources_cycles(references, sources, opts) do
    with_digraph(references, fn graph ->
      shell = Mix.shell()

      graph
      |> cycles(:compile, opts)
      |> Enum.sort(:desc)
      |> Enum.each(fn {length, cycle} ->
        if source = Enum.find(sources, &List.keymember?(cycle, &1, 0)) do
          shell.info("""

          WARNING: Source #{source} is part of a cycle of #{length} nodes \
          and this cycle has a compile dependency. Therefore source and the \
          whole cycle will recompile whenever any of the files they depend \
          on change. Run "mix xref graph --format stats --label compile-connected" \
          to print compilation cycles and "mix help xref" for information on \
          removing them\
          """)
        end
      end)
    end)
  end

  ## Helpers

  defp apps(opts) do
    siblings =
      if opts[:include_siblings] do
        for %{scm: Mix.SCM.Path, opts: opts, app: app} <- Mix.Dep.cached(),
            opts[:in_umbrella],
            do: app
      else
        []
      end

    [Mix.Project.config()[:app] | siblings]
  end

  defp manifests(opts) do
    deps =
      cond do
        Mix.Project.umbrella?() ->
          Mix.Dep.Umbrella.cached()

        opts[:include_siblings] ->
          for %{scm: Mix.SCM.Path, opts: opts} = dep <- Mix.Dep.cached(),
              opts[:in_umbrella],
              do: dep

        true ->
          []
      end

    siblings =
      for %{opts: opts} <- deps do
        {Path.join([opts[:build], ".mix", @manifest]),
         Path.relative_to_cwd(opts[:dest], force: true)}
      end

    [{Path.join(Mix.Project.manifest_path(), @manifest), nil} | siblings]
  end

  defp check_failure(found, count, max_count)
       when not is_nil(max_count) and count > max_count do
    Mix.raise("Too many #{found} (found: #{count}, permitted: #{max_count})")
  end

  defp check_failure(_, _, _) do
    :ok
  end
end
