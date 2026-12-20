# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Mix.Compilers.Erlang do
  @moduledoc false

  @manifest_vsn 3

  @typedoc """
  Options for `compile/6`.
  """
  @type compile_opts :: [
          all_warnings: boolean(),
          force: boolean(),
          parallel: boolean() | MapSet.t(Path.t()),
          preload: (-> term()),
          verbose: boolean()
        ]

  @doc """
  Compiles the given `mappings`.

  `mappings` is a list of `{src, dest}` pairs, where the source
  extensions are compiled into the destination extension,
  automatically invoking the callback for each stale pair (or for
  all if `force` is `true`) and removing files that no longer have
  a source, while keeping the `manifest` up to date.

  A pair is stale if its source changed since it was last compiled.
  Sources are tracked by size, modification time, and digest, so
  changes are detected even if a source is replaced by an older file.

  ## Options

    * `:all_warnings` - a flag to disable showing all previous warnings

    * `:force` - forces compilation regardless of changes

    * `:parallel` - a mapset of files to compile in parallel

    * `:preload` - any code that must be preloaded if any pending
      entry needs to be compiled

    * `:verbose` - a flag to enable verbose printing

  ## Examples

  For example, a simple compiler for Lisp Flavored Erlang
  would be implemented like:

      manifest = Path.join(Mix.Project.manifest_path(), "compile.lfe")
      dest = Mix.Project.compile_path()

      compile(manifest, [{"src", dest}], :lfe, :beam, opts, fn input, output ->
        :lfe_comp.file(
          to_erl_file(input),
          [{:outdir, Path.dirname(output)}, :return, :report]
        )
      end)

  The command above will:

    1. look for files ending with the `lfe` extension in `src` path
       and their `beam` counterpart in `ebin` path

    2. for each stale file (or for all if `force` is `true`),
       invoke the callback passing the calculated input
       and output

    3. update the manifest with the newly compiled outputs

    4. remove any output in the manifest that does not
       have an equivalent source

  The callback must return `{:ok, term, warnings}` or
  `{:error, errors, warnings}` in case of error. This function returns
  `{status, diagnostics}` as specified in `Mix.Task.Compiler`.
  """
  @spec compile(
          Path.t(),
          [{Path.t(), Path.t()}],
          atom(),
          atom(),
          compile_opts,
          (Path.t(), Path.t() -> {:ok, term(), [term()]} | {:error, [term()], [term()]})
        ) :: {Mix.Task.Compiler.status(), [Mix.Task.Compiler.Diagnostic.t()]}
  def compile(manifest, mappings, src_ext, dest_ext, opts, callback)
      when is_atom(src_ext) and is_atom(dest_ext) and is_list(opts) do
    entries =
      for {src, dest} <- mappings,
          target <- extract_entries(src, src_ext, dest, dest_ext),
          do: target

    if preload = entries != [] && opts[:preload] do
      preload.()
    end

    compile_entries(manifest, entries, src_ext, dest_ext, opts, callback)
  end

  @doc false
  # Compiles the given `{src, dest, deps}` entries, where deps are other
  # files dest depends on (such as headers). The source and deps of each
  # entry are stored in the manifest and dest is compiled if they change.
  def compile_entries(manifest, mappings, src_ext, dest_ext, opts, callback) do
    # Get the previous entries from the manifest
    timestamp = System.os_time(:second)
    {entries, old_cache_key, snapshots} = read_manifest_and_cache_key(manifest)
    old_entries = Map.new(entries, &{elem(&1, 0), &1})
    cwd = File.cwd!()

    mappings =
      for {src, dest, deps} <- mappings do
        {dest, {src, Enum.map([src | deps], &Path.relative_to(&1, cwd))}}
      end

    files = for {_dest, {_src, files}} <- mappings, file <- files, uniq: true, do: file

    # If forced or the cache key changed, all entries and files are stale
    {stale, changed} =
      if opts[:force] || opts[:cache_key] != old_cache_key do
        {mappings, Map.from_keys(files, true)}
      else
        changed = changed_files(files, snapshots)

        stale =
          Enum.filter(mappings, fn {dest, {_src, files}} ->
            stale_entry?(Map.get(old_entries, dest), files, changed)
          end)

        {stale, changed}
      end

    # Files to remove are the ones in the manifest but they no longer have a source
    dests = Map.new(mappings)
    removed = for {dest, _, _} <- entries, not is_map_key(dests, dest), do: dest

    # Remove manifest entries with no source
    Enum.each(removed, &File.rm/1)
    verbose = opts[:verbose]

    # Clear stale and removed files from manifest
    stale_dests = Map.new(stale)

    entries =
      Enum.filter(entries, fn {dest, _warnings, _files} ->
        is_map_key(dests, dest) and not is_map_key(stale_dests, dest)
      end)

    if Keyword.get(opts, :all_warnings, true), do: show_warnings(entries)

    if stale == [] and removed == [] do
      {:noop, manifest_warnings(entries)}
    else
      Mix.Utils.compiling_n(length(stale), src_ext)
      Mix.Project.ensure_structure()
      Mix.ensure_application!(:crypto)

      # We snapshot changed files before compiling, so any change made
      # during compilation is picked up in the next run. Unchanged files
      # keep their snapshots, as they may be used by entries which are
      # not recompiled (while all entries using changed files are stale).
      snapshots =
        changed
        |> Map.keys()
        |> Mix.Utils.snapshot_files(cwd)
        |> Enum.reduce(snapshots, &Map.put(&2, elem(&1, 0), &1))

      # Let's prepend the newly created path so compiled files
      # can be accessed still during compilation (for behaviours
      # and what not). Note we don't want to cache this path as
      # we will write to it.
      Code.prepend_path(Mix.Project.compile_path())

      {parallel, serial} =
        case opts[:parallel] || false do
          true -> {stale, []}
          false -> {[], stale}
          parallel -> Enum.split_with(stale, fn {_dest, {src, _}} -> src in parallel end)
        end

      serial_results = Enum.map(serial, &do_compile(&1, callback, timestamp, verbose))

      parallel_results =
        parallel
        |> Task.async_stream(&do_compile(&1, callback, timestamp, verbose),
          timeout: :infinity,
          ordered: false
        )
        |> Enum.map(fn {:ok, result} -> result end)

      # Compile stale files and print the results
      {status, new_entries, warnings, errors} =
        Enum.reduce(serial_results ++ parallel_results, {:ok, [], [], []}, &combine_results/2)

      # Only store the new cache key on success, so failed files are
      # recompiled in the next run
      cache_key = if status == :ok, do: opts[:cache_key], else: old_cache_key
      snapshots = Map.take(snapshots, files)
      write_manifest(manifest, entries ++ new_entries, cache_key, snapshots, timestamp)

      # Return status and diagnostics
      warnings = manifest_warnings(entries) ++ to_diagnostics(warnings, :warning)

      if dest_ext == :beam do
        lazy_modules_diff = fn ->
          {changed, added} =
            stale
            |> Enum.map(&elem(&1, 0))
            |> Enum.split_with(&is_map_key(old_entries, &1))

          modules_diff(added, changed, removed, timestamp)
        end

        Mix.Task.Compiler.notify_modules_compiled(lazy_modules_diff)
      end

      case status do
        :ok ->
          {:ok, warnings}

        :error ->
          errors = to_diagnostics(errors, :error)
          {:error, warnings ++ errors}
      end
    end
  end

  @deprecated "Use Mix.ensure_application!(app) plus Application.ensure_all_started(app) instead"
  def ensure_application!(app, _input) do
    Mix.ensure_application!(app)
    {:ok, _} = Application.ensure_all_started(app)
  end

  @doc """
  Removes compiled files for the given `manifest`.
  """
  def clean(manifest) do
    contents = read_manifest(manifest)
    File.rm(manifest)
    Enum.each(contents, fn {file, _, _} -> File.rm(file) end)
  end

  @doc """
  Converts the given `file` to a format accepted by
  the Erlang compilation tools.
  """
  def to_erl_file(file) do
    to_charlist(file)
  end

  @doc """
  Asserts that the `:erlc_paths` configuration option that many Mix tasks
  rely on is valid.

  Raises a `Mix.Error` exception if the option is not valid, returns `:ok`
  otherwise.
  """
  def assert_valid_erlc_paths(erlc_paths) do
    if is_list(erlc_paths) do
      :ok
    else
      Mix.raise(":erlc_paths should be a list of paths, got: #{inspect(erlc_paths)}")
    end
  end

  @doc """
  Returns the output paths in the manifest.
  """
  def outputs(manifest) do
    manifest |> read_manifest() |> Enum.map(&elem(&1, 0))
  end

  @doc """
  Retrieves all diagnostics from the given manifest.
  """
  def diagnostics(manifest) do
    entries = read_manifest(manifest)
    manifest_warnings(entries)
  end

  defp extract_entries(src_dir, src_ext, dest_dir, dest_ext) do
    files = Mix.Utils.extract_files(List.wrap(src_dir), List.wrap(src_ext))

    for file <- files do
      module = module_from_artifact(file)
      {file, Path.join(dest_dir, module <> "." <> to_string(dest_ext)), []}
    end
  end

  # Returns the given files that are new or changed. Each file is
  # checked once, even if used by several entries (such as headers).
  defp changed_files(files, snapshots) do
    if snapshots != %{} do
      Mix.ensure_application!(:crypto)
    end

    for file <- files, changed_file?(Map.get(snapshots, file)), into: %{}, do: {file, true}
  end

  defp changed_file?(nil), do: true
  defp changed_file?(snapshot), do: Mix.Utils.stale_snapshot?(snapshot)

  # An entry is stale if it was not compiled, if its files are not the
  # same (for example, a header was removed or resolves to a different
  # file), if its output is missing, or if any of its files changed
  defp stale_entry?(nil, _files, _changed), do: true

  defp stale_entry?({dest, _warnings, old_files}, files, changed) do
    old_files != files or not File.exists?(dest) or Enum.any?(files, &is_map_key(changed, &1))
  end

  defp module_from_artifact(artifact) do
    artifact |> Path.basename() |> Path.rootname()
  end

  # The manifest file contains a list of {dest, warnings, files} tuples,
  # where files are the source and deps of dest, the cache key used by
  # the compiler, and a map with the snapshots of all files
  defp read_manifest(file) do
    {entries, _cache_key, _snapshots} = read_manifest_and_cache_key(file)
    entries
  end

  defp read_manifest_and_cache_key(file) do
    try do
      file |> File.read!() |> :erlang.binary_to_term()
    rescue
      _ -> {[], nil, %{}}
    else
      {@manifest_vsn, data, cache_key, snapshots} when is_list(data) ->
        {data, cache_key, snapshots}

      _ ->
        {[], nil, %{}}
    end
  end

  defp write_manifest(file, entries, cache_key, snapshots, timestamp) do
    File.mkdir_p!(Path.dirname(file))
    File.write!(file, :erlang.term_to_binary({@manifest_vsn, entries, cache_key, snapshots}))
    File.touch!(file, timestamp)
  end

  defp do_compile({output, {input, files}}, callback, timestamp, verbose) do
    case callback.(input, output) do
      {:ok, _, warnings} ->
        File.touch!(output, timestamp)
        verbose && Mix.shell().info("Compiled #{input}")
        {:ok, [{output, warnings, files}], warnings, []}

      {:error, errors, warnings} ->
        {:error, [], warnings, errors}

      {:ok, _} ->
        IO.warn(
          "returning {:ok, contents} in the Mix.Compilers.Erlang.compile/6 callback is deprecated " <>
            "The callback should return {:ok, contents, warnings} or {:error, errors, warnings}"
        )

        {:ok, [], [], []}

      :error ->
        IO.warn(
          "returning :error in the Mix.Compilers.Erlang.compile/6 callback is deprecated " <>
            "The callback should return {:ok, contents, warnings} or {:error, errors, warnings}"
        )

        {:error, [], [], []}
    end
  end

  defp combine_results(result1, result2) do
    {status1, new_entries1, warnings1, errors1} = result1
    {status2, new_entries2, warnings2, errors2} = result2
    status = if status1 == :error or status2 == :error, do: :error, else: :ok
    {status, new_entries1 ++ new_entries2, warnings1 ++ warnings2, errors1 ++ errors2}
  end

  defp manifest_warnings(entries) do
    Enum.flat_map(entries, fn {_, warnings, _} ->
      to_diagnostics(warnings, :warning)
    end)
  end

  defp to_diagnostics(warnings_or_errors, severity) do
    for {file, issues} <- warnings_or_errors,
        file = if(?/ in file, do: Path.absname(file), else: List.to_string(file)),
        {location, module, data} <- issues do
      %Mix.Task.Compiler.Diagnostic{
        file: file,
        source: file,
        position: location_normalize(location),
        message: to_string(module.format_error(data)),
        severity: severity,
        compiler_name: to_string(module),
        details: data
      }
    end
  end

  defp show_warnings(entries) do
    for {_, warnings, _} <- entries,
        {file, issues} <- warnings,
        {location, module, message} <- issues do
      message = "#{file}:#{location_to_string(location)} warning: #{module.format_error(message)}"

      IO.puts(:stderr, message)
    end
  end

  defp location_normalize({line, column})
       when is_integer(line) and line >= 1 and is_integer(column) and column >= 0,
       do: {line, column}

  defp location_normalize(line) when is_integer(line) and line >= 1, do: line
  defp location_normalize(_), do: 0

  defp location_to_string({line, column}), do: "#{line}:#{column}:"
  defp location_to_string(0), do: ""
  defp location_to_string(line), do: "#{line}:"

  defp modules_diff(added, changed, removed, timestamp) do
    %{
      added: modules_from_paths(added),
      changed: modules_from_paths(changed),
      removed: modules_from_paths(removed),
      timestamp: timestamp
    }
  end

  defp modules_from_paths(paths) do
    Enum.map(paths, &module_from_path/1)
  end

  defp module_from_path(path) do
    path |> Path.basename() |> Path.rootname() |> String.to_unsafe_atom()
  end
end
