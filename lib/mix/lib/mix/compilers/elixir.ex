# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Mix.Compilers.Elixir do
  @moduledoc false

  @manifest_vsn 42
  @checkpoint_vsn 5

  import Record

  defrecord :module, [:kind, :sources, :export, :recompile?, :timestamp]

  defrecord :source,
    size: 0,
    mtime: 0,
    digest: nil,
    compile_references: [],
    export_references: [],
    runtime_references: [],
    compile_env: [],
    external: [],
    compile_warnings: [],
    runtime_warnings: [],
    modules: []

  @doc """
  Compiles stale Elixir files.

  It expects a `manifest` file, the source directories, the destination
  directory, the cache key based on compiler configuration, external
  manifests, and external modules, followed by opts.

  The `manifest` is written down with information including dependencies
  between modules, which helps it recompile only the modules that
  have changed at runtime.
  """
  def compile(manifest, srcs, dest, new_cache_key, new_parent_manifests, new_parents, opts) do
    Mix.ensure_application!(:crypto)
    modified = Mix.Utils.last_modified(manifest)
    config_mtime = config_mtime()
    project_mtime = Mix.Utils.last_modified(Mix.Project.project_file())
    new_parents = :ordsets.from_list(new_parents)

    # We fetch the time from before we read files so any future
    # change to files are still picked up by the compiler. This
    # timestamp is used when writing BEAM files and the manifest.
    timestamp = System.os_time(:second)
    all_paths = Mix.Utils.extract_files(srcs, [:ex])

    {all_modules, all_sources, all_local_exports, old_parents, old_cache_key, old_cwd,
     old_deps_config, old_project_mtime, old_config_mtime, old_protocols_and_impls} =
      parse_manifest(manifest, dest)

    # In case we aborted in the middle of a verification,
    # we need to delete all modules that we wrote to disk.
    # In the future, we may want to make it so we only run
    # the verification again.
    aborted_verification? =
      case parse_checkpoint(:verify, manifest) do
        {:ok, modules} ->
          for module <- modules do
            File.rm(Path.join(dest, Atom.to_string(module) <> ".beam"))
          end

          true

        _ ->
          false
      end

    # Prepend ourselves early because of __mix_recompile__? checks
    # and also that, in case of nothing compiled, we already need
    # ourselves available in the path.
    File.mkdir_p!(dest)
    Code.prepend_path(dest)

    # If modules have been added or removed from the Erlang compiler,
    # we need to recompile all references to old and new modules.
    stale =
      if old_parents != new_parents or
           Mix.Utils.stale?(new_parent_manifests, [modified]) do
        :ordsets.union(old_parents, new_parents)
      else
        []
      end

    local_deps = Enum.reject(Mix.Dep.cached(), & &1.scm.fetchable?())

    # If mix.exs has changed, recompile anything that calls Mix.Project.
    stale =
      if project_mtime > old_project_mtime,
        do: [Mix.Project | stale],
        else: stale

    # If the lock has changed or a local dependency was added or removed,
    # we need to traverse lock/config files.
    config_changed? = config_changed?(config_mtime, old_config_mtime)

    deps_changed? =
      config_changed? or local_deps_changed?(old_deps_config, local_deps)

    # If a configuration is only accessed at compile-time, we don't need to
    # track modules, only the compile env. So far this is only true for Elixir's
    # dbg callback.
    compile_env_apps = deps_config_compile_env_apps(old_deps_config)

    {force?, stale, new_deps_config} =
      cond do
        !!opts[:force] or is_nil(old_deps_config) or old_cache_key != new_cache_key ->
          {true, stale, deps_config(local_deps, opts)}

        Keyword.get(opts, :check_cwd, true) and old_cwd != File.cwd!() ->
          debug_recompile("current working directory has changed")
          {true, stale, deps_config(local_deps, opts)}

        deps_changed? or compile_env_apps != [] ->
          new_deps_config = deps_config(local_deps, opts)
          removed_appsets = old_deps_config.local -- new_deps_config.local
          local_apps = merge_appset(old_deps_config.local, new_deps_config.local, [])
          config_apps = merge_appset(old_deps_config.config, new_deps_config.config, local_apps)
          apps = merge_appset(old_deps_config.lock, new_deps_config.lock, config_apps)

          cond do
            removed_appsets != [] ->
              removed_apps = Keyword.keys(removed_appsets)
              debug_recompile("path dependencies were removed: #{inspect(removed_apps)}")
              {true, stale, new_deps_config}

            Mix.Project.config()[:app] in apps ->
              debug_recompile("dependency configuration changed")
              {true, stale, new_deps_config}

            true ->
              app_modules = Mix.AppLoader.read_cache()

              apps_stale =
                apps
                |> deps_on()
                |> Enum.flat_map(fn {app, _} ->
                  new_modules = Application.spec(app, :modules) || []

                  if old_modules = app_modules[app] do
                    :ordsets.union(old_modules, :ordsets.from_list(new_modules))
                  else
                    new_modules
                  end
                end)

              compile_env_apps = compile_env_apps ++ config_apps

              compile_env_stale =
                for {_, source(compile_env: compile_env, modules: modules)} <- all_sources,
                    Enum.any?(compile_env_apps, &List.keymember?(compile_env, &1, 0)),
                    module <- modules,
                    do: module

              stale = (stale ++ compile_env_stale) ++ apps_stale
              {false, stale, new_deps_config}
          end

        true ->
          {false, stale, update_deps_config(old_deps_config, opts)}
      end

    {stale_modules, stale_exports, all_local_exports, protocols_and_impls, unread_manifests,
     read_local_deps?} =
      stale_local_deps(local_deps, manifest, stale, modified, timestamp, all_local_exports)

    prev_paths = Map.keys(all_sources)
    removed = prev_paths -- all_paths
    {sources, removed_modules} = remove_removed_sources(all_sources, removed)

    tracers = Keyword.get_lazy(opts, :tracers, fn -> Code.get_compiler_option(:tracers) end)

    {modules, exports, changed, sources_stats, moduleless} =
      if force? do
        compiler_info_from_force(manifest, all_paths, all_modules, dest, tracers)
      else
        compiler_info_from_updated(
          manifest,
          all_paths -- prev_paths,
          all_modules,
          all_sources,
          removed,
          Map.merge(stale_modules, removed_modules),
          Map.merge(stale_exports, removed_modules),
          dest,
          tracers
        )
      end

    stale = changed -- removed

    # Hold files which may use, at compile time, modules that are
    # waiting for an export check. They are compiled in a later cycle.
    {ready, held} = hold_files(stale, %{}, modules, sources)

    {sources, stale_exports} =
      update_stale_sources(sources, stale, removed_modules, sources_stats)

    # Umbrellas and shared builds consolidate after compilation
    consolidation_status =
      if Mix.Project.umbrella?() or Mix.Project.config()[:build_path] do
        :off
      else
        # Protocols are consolidated before verification but the manifest
        # is only written after, so we must force consolidation if aborted
        Mix.Compilers.Protocol.status(config_changed? or aborted_verification?, opts)
      end

    consolidate? =
      consolidation_status == :force or (deps_changed? and consolidation_status != :off)

    reinfer? = old_deps_config[:infer_signatures] != new_deps_config[:infer_signatures]

    if stale != [] or stale_modules != %{} or removed != [] or consolidate? or reinfer? do
      path = opts[:purge_consolidation_path_if_stale]

      # The consolidation path may have already been pruned from the
      # code path by compile.all, so we always purge its modules
      if is_binary(path) do
        Code.delete_path(path)
        purge_modules_in_path(path)
      end

      if ready != [] do
        Mix.Utils.compiling_n(length(ready), :ex)
      end

      Mix.Project.ensure_structure()
      previous_opts = set_compiler_opts(opts)

      try do
        # Local dependencies which have not changed since our last compilation
        # were not read above, but their protocols and implementations must
        # still be given to consolidation, otherwise they are seen as removed
        protocols_and_impls =
          if consolidation_status == :off,
            do: protocols_and_impls,
            else: protocols_and_impls_from_manifests(unread_manifests, protocols_and_impls)

        consolidation = {consolidation_status, old_protocols_and_impls, protocols_and_impls}

        state = %{
          modules: %{},
          exports: exports,
          sources: sources,
          changed: [],
          held: held,
          pending_modules: modules,
          moduleless: moduleless,
          stale_exports: stale_exports,
          consolidation: consolidation,
          tracers: tracers
        }

        # Modules from removed files and modules previously defined by stale files
        # (which are in stale_exports) are verified as changed, so the runtime
        # dependents of modules which no longer exist warn
        changed_modules = Map.merge(stale_modules, stale_exports)

        # Signatures may be inferred from modules in other applications,
        # so modules which depend on stale modules from them are inferred again
        reinfer = if reinfer?, do: :all, else: stale_modules
        compiler_loop(manifest, ready, changed_modules, dest, timestamp, reinfer, opts, state)
      else
        {:ok, %{runtime_warnings: runtime_warnings, compile_warnings: compile_warnings}, state} ->
          %{
            modules: modules,
            sources: sources,
            pending_modules: pending_modules,
            consolidation: protocols_and_impls
          } = state

          previous_warnings =
            if Keyword.get(opts, :all_warnings, true),
              do: previous_warnings(sources, true),
              else: []

          runtime_warnings = Enum.map(runtime_warnings, &diagnostic/1)
          compile_warnings = Enum.map(compile_warnings, &diagnostic/1)
          sources = apply_warnings(sources, runtime_warnings, compile_warnings)

          write_manifest(
            manifest,
            Map.merge(modules, pending_modules),
            sources,
            all_local_exports,
            new_parents,
            new_cache_key,
            new_deps_config,
            project_mtime,
            config_mtime,
            protocols_and_impls,
            timestamp
          )

          put_compile_env(sources)
          all_warnings = previous_warnings ++ runtime_warnings ++ compile_warnings

          lazy_modules_diff = fn ->
            modules_diff(modules, stale_exports, all_modules, timestamp)
          end

          Mix.Task.Compiler.notify_modules_compiled(lazy_modules_diff)
          unless_warnings_as_errors(opts, {:ok, all_warnings})

        {:error, errors, %{runtime_warnings: r_warnings, compile_warnings: c_warnings}, state} ->
          {errors, warnings} =
            if opts[:warnings_as_errors],
              do: {errors ++ r_warnings ++ c_warnings, []},
              else: {errors, r_warnings ++ c_warnings}

          # In case of errors, we show all previous warnings and all new ones.
          errors = Enum.map(errors, &diagnostic/1)
          warnings = Enum.map(warnings, &diagnostic/1)
          all_warnings = Keyword.get(opts, :all_warnings, errors == [])
          {:error, previous_warnings(state.sources, all_warnings) ++ warnings ++ errors}
      after
        Code.compiler_options(previous_opts)
      end
    else
      # Only the dependencies changed but nothing was recompiled,
      # so we need to update the config_mtime configuration but
      # keep its original timestamp so recompilation does not cascade.
      cond do
        deps_changed? ->
          write_manifest(
            manifest,
            all_modules,
            all_sources,
            all_local_exports,
            old_parents,
            old_cache_key,
            old_deps_config,
            old_project_mtime,
            config_mtime,
            old_protocols_and_impls,
            modified
          )

        # Local dependencies were checked and nothing changed, so we bump the
        # manifest to avoid checking them again within the same second.
        read_local_deps? and timestamp > modified ->
          File.touch!(manifest, timestamp)

        true ->
          :ok
      end

      all_warnings = Keyword.get(opts, :all_warnings, true)
      previous_warnings = previous_warnings(sources, all_warnings)
      unless_warnings_as_errors(opts, {:noop, previous_warnings})
    end
  end

  # We track the mtime of each config file alongside the config mtime,
  # so we can detect when a config file is removed or replaced by an
  # older one. We skip the lock files, as umbrella children compiled
  # from the umbrella root also include the root lock, and those are
  # only touched to force recompilation (so newer mtimes suffice).
  defp config_mtime() do
    files =
      for {file, mtime} <- Mix.ProjectStack.config_mtimes(),
          not String.ends_with?(file, "compile.lock"),
          into: %{},
          do: {file, mtime}

    {Mix.Project.config_mtime(), files}
  end

  defp config_changed?({mtime, files}, {old_mtime, old_files}),
    do: mtime > old_mtime or files != old_files

  defp deps_config(local_deps, opts) do
    # If you change this config, you need to bump @manifest_vsn
    %{
      local: Enum.sort(Enum.map(local_deps, &{&1.app, true})),
      lock:
        Mix.Dep.Lock.read()
        |> Map.take(Mix.Project.deps_apps())
        |> Enum.sort(),
      config: Enum.sort(Mix.Tasks.Loadconfig.read_compile()),
      dbg: Application.fetch_env!(:elixir, :dbg_callback),
      infer_signatures: opts[:infer_signatures]
    }
  end

  defp update_deps_config(deps_config, opts) do
    %{deps_config | infer_signatures: opts[:infer_signatures]}
  end

  defp local_deps_changed?(deps_config, local_deps) do
    is_map(deps_config) and Enum.sort(Enum.map(local_deps, &{&1.app, true})) != deps_config.local
  end

  defp deps_config_compile_env_apps(deps_config) do
    if deps_config[:dbg] != Application.fetch_env!(:elixir, :dbg_callback) do
      [:elixir]
    else
      []
    end
  end

  @doc """
  Removes compiled files for the given `manifest`.
  """
  def clean(manifest, compile_path) do
    {modules, _} = read_manifest(manifest)
    _ = File.rm(manifest)

    Enum.each(modules, fn {module, _} ->
      File.rm(beam_path(compile_path, module))
    end)
  end

  @doc """
  Reads the manifest for external consumption.
  """
  def read_manifest(manifest) do
    try do
      manifest |> File.read!() |> :erlang.binary_to_term()
    rescue
      _ -> {[], []}
    else
      {@manifest_vsn, modules, sources, _, _, _, _, _, _, _, _} -> {modules, sources}
      _ -> {[], []}
    end
  end

  @doc false
  # Reads the manifest including its Erlang modules (parents)
  def read_manifest_with_parents(manifest) do
    try do
      manifest |> File.read!() |> :erlang.binary_to_term()
    rescue
      _ -> {%{}, %{}, []}
    else
      {@manifest_vsn, modules, sources, _, parents, _, _, _, _, _, _} ->
        {modules, sources, parents}

      _ ->
        {%{}, %{}, []}
    end
  end

  @doc """
  Retrieves all diagnostics from the given manifest.
  """
  def diagnostics(manifest) do
    {_, sources} = read_manifest(manifest)
    previous_warnings(sources, false)
  end

  defp compiler_info_from_force(manifest, all_paths, all_modules, dest, tracers) do
    # A config, path dependency or manifest has changed, let's just compile everything
    for {module, _} <- all_modules,
        do: remove_and_purge(beam_path(dest, module), module)

    :elixir_env.trace(:purge_all, %{:elixir_env.new() | tracers: tracers})

    sources_stats =
      for path <- all_paths,
          into: %{},
          do: {path, Mix.Utils.last_modified_and_size(path)}

    # Now that we have deleted all beams, remember to remove the manifest.
    # This is important in case mix compile --force fails, otherwise we
    # would have an outdated manifest.
    File.rm(manifest)

    {%{}, %{}, all_paths, sources_stats, []}
  end

  # If the user does a change, compilation fails, and then they revert
  # the change, the mtime will have changed but the .beam files will
  # be missing and the digest is the same, so we need to check if .beam
  # files are available. Checking the first .beam file is enough, as
  # they would be all removed. If there are no modules, then we can rely
  # purely on digests.
  defp missing_beam_file?(dest, [mod | _]), do: not File.exists?(beam_path(dest, mod))
  defp missing_beam_file?(_dest, []), do: false

  defp compiler_info_from_updated(
         manifest,
         new_paths,
         all_modules,
         all_sources,
         removed,
         stale_modules,
         stale_exports,
         dest,
         tracers
       ) do
    {checkpoint_stale_modules, checkpoint_stale_exports, checkpoint_changed} =
      case parse_checkpoint(:update, manifest) do
        {:ok, {_, _, _} = data} -> data
        :error -> {%{}, %{}, %{}}
      end

    stale_modules = Map.merge(checkpoint_stale_modules, stale_modules)
    stale_exports = Map.merge(checkpoint_stale_exports, stale_exports)

    modules_to_mix_check =
      for {module, module(recompile?: true)} <- all_modules,
          not Map.has_key?(stale_modules, module),
          do: module

    _ = Code.ensure_all_loaded(modules_to_mix_check)

    modules_to_recompile =
      for {:ok, {module, true}} <-
            Task.async_stream(
              modules_to_mix_check,
              fn module ->
                {module,
                 function_exported?(module, :__mix_recompile__?, 0) and
                   module.__mix_recompile__?()}
              end,
              ordered: false,
              timeout: :infinity
            ),
          into: %{} do
        {module, true}
      end

    sources_stats =
      for path <- new_paths,
          into: mtimes_and_sizes(all_sources),
          do: {path, Mix.Utils.last_modified_and_size(path)}

    # Sources that have changed on disk or
    # any modules associated with them need to be recompiled.
    # We also collect sources without modules, see update_stale_entries.
    {changed, moduleless} =
      Enum.reduce(all_sources, {checkpoint_changed, []}, fn
        {source,
         source(external: external, size: size, mtime: mtime, digest: digest, modules: modules)},
        {acc, moduleless} ->
          {last_mtime, last_size} = Map.fetch!(sources_stats, source)
          moduleless = if modules == [], do: [source | moduleless], else: moduleless

          cond do
            Enum.any?(external, &stale_external?(&1, sources_stats)) or
                has_any_key?(modules_to_recompile, modules) ->
              {Map.put(acc, source, true), moduleless}

            size != last_size or
              has_any_key?(stale_modules, modules) or
                (last_mtime != mtime and
                   (missing_beam_file?(dest, modules) or digest_changed?(source, digest))) ->
              {Map.put(acc, source, true), moduleless}

            true ->
              {acc, moduleless}
          end
      end)

    # Once we added semantic recompilation, the following can happen:
    #
    # 1. The user changes config/mix.exs/__mix_recompile__?
    # 2. We detect the change, remove .beam files and start recompilation
    # 3. Recompilation fails
    # 4. The user reverts the change
    # 5. The compiler no longer recompiles and the .beam files are missing
    #
    # Therefore, it is important for us to checkpoint any state that may
    # have lead to a compilation and which can now be reverted.
    if map_size(stale_modules) != map_size(checkpoint_stale_modules) or
         map_size(stale_exports) != map_size(checkpoint_stale_exports) or
         map_size(changed) != map_size(checkpoint_changed) do
      write_checkpoint(:update, manifest, {stale_modules, stale_exports, changed})
    end

    changed = new_paths ++ Map.keys(changed)

    {modules, exports, changed} =
      update_stale_entries(
        all_modules,
        all_sources,
        moduleless,
        removed ++ changed,
        stale_modules,
        stale_exports,
        dest,
        tracers
      )

    # Now sort the files so the ones changed more recently come first.
    # We do an optimized version of sort_by since we don't care about
    # stable sorting.
    changed =
      changed
      |> Enum.map(&{-elem(Map.fetch!(sources_stats, &1), 0), &1})
      |> Enum.sort()
      |> Enum.map(&elem(&1, 1))

    {modules, exports, changed, sources_stats, moduleless}
  end

  defp stale_external?({external, {mtime, size}, digest}, sources_stats) do
    case sources_stats do
      %{^external => {0, -1}} ->
        digest != nil

      %{^external => {last_mtime, last_size}} ->
        size != last_size or (last_mtime != mtime and digest_changed?(external, digest))
    end
  end

  defp mtimes_and_sizes(sources) do
    Enum.reduce(sources, %{}, fn {source, source(external: external)}, map ->
      map = Map.put_new_lazy(map, source, fn -> Mix.Utils.last_modified_and_size(source) end)

      Enum.reduce(external, map, fn {file, _, _}, map ->
        Map.put_new_lazy(map, file, fn -> Mix.Utils.last_modified_and_size(file) end)
      end)
    end)
  end

  defp digest_changed?(file, digest) do
    case File.read(file) do
      {:ok, binary} -> digest != digest_contents(binary)
      {:error, _} -> true
    end
  end

  defp digest_contents(contents) do
    case :erlang.system_info(:wordsize) do
      8 -> :crypto.hash(:blake2b, contents)
      _ -> :crypto.hash(:blake2s, contents)
    end
  rescue
    # Blake may not be available on all OpenSSL distribution
    _ -> :erlang.md5(contents)
  end

  defp set_compiler_opts(opts) do
    opts
    |> Keyword.take(Code.available_compiler_options())
    |> Code.compiler_options()
  end

  defp put_compile_env(sources) do
    all_compile_env =
      Enum.reduce(sources, :ordsets.new(), fn {_, source(compile_env: compile_env)}, acc ->
        :ordsets.union(compile_env, acc)
      end)

    Mix.ProjectStack.compile_env(all_compile_env)
  end

  ## Resolution

  defp remove_removed_sources(sources, removed) do
    Enum.reduce(removed, {sources, %{}}, fn file, {acc_sources, acc_modules} ->
      {source(modules: modules), acc_sources} = Map.pop(acc_sources, file)
      acc_modules = Enum.reduce(modules, acc_modules, &Map.put(&2, &1, true))
      {acc_sources, acc_modules}
    end)
  end

  # Initial definition of empty records for changed sources
  # as the compiler appends data. This may include new files,
  # so we rely on sources_stats to avoid multiple FS lookups.
  defp update_stale_sources(sources, stale, removed_modules, sources_stats) do
    Enum.reduce(stale, {sources, removed_modules}, fn file, {acc_sources, acc_modules} ->
      %{^file => {mtime, size}} = sources_stats

      modules =
        case acc_sources do
          %{^file => source(modules: modules)} -> modules
          %{} -> []
        end

      acc_modules = Enum.reduce(modules, acc_modules, &Map.put(&2, &1, true))
      {Map.put(acc_sources, file, source(size: size, mtime: mtime)), acc_modules}
    end)
  end

  # Splits the files to compile into the ones ready to compile and the
  # ones held for a later cycle.
  #
  # A pending module may be recompiled in a later cycle if it depends on the
  # exports of a module being compiled, as we only know if the exports changed
  # after compiling. We call those modules undecided. Pending modules with a
  # compile (or export) reference to undecided modules are undecided too. Then
  # modules that reach an undecided module through runtime or export references
  # are tainted, and pending modules with compile references to tainted modules
  # are undecided as well. Files that use a tainted (or held) module at compile
  # time are held until the undecided modules are settled. If a ready file needs
  # a held module, the compiler deadlocks and we release all held files.
  #
  # Held files are given as a map of file => {compile_refs, export_refs, modules},
  # as their sources are reset once they are marked as stale.
  defp hold_files(files, held, pending_modules, _sources) when pending_modules == %{} do
    {files ++ Map.keys(held), %{}}
  end

  defp hold_files(files, held, pending_modules, sources) do
    candidates =
      Enum.reduce(files, held, fn file, acc ->
        source(compile_references: compile, export_references: export, modules: modules) =
          Map.get(sources, file, source())

        Map.put(acc, file, {compile, export, modules})
      end)

    compiling =
      for {_, {_, _, modules}} <- candidates, module <- modules, into: %{}, do: {module, true}

    # Nothing is undecided unless a pending module depends on a module being compiled
    if not Enum.any?(pending_modules, &depends_on_any?(&1, compiling, sources)) do
      {Map.keys(candidates), %{}}
    else
      hold_undecided_files(candidates, compiling, pending_modules, sources)
    end
  end

  defp depends_on_any?({_module, module(sources: files)}, compiling, sources) do
    Enum.any?(files, fn file ->
      source(compile_references: compile, export_references: export) = Map.fetch!(sources, file)
      has_any_key?(compiling, compile) or has_any_key?(compiling, export)
    end)
  end

  defp hold_undecided_files(candidates, compiling, pending_modules, sources) do
    # A single graph from each reference to {module, kind}, where compile
    # edges are only kept for pending modules, as only those can be recompiled.
    graph =
      Enum.reduce(sources, %{}, fn {file, source_entry}, graph ->
        {compile, export, modules} =
          case candidates do
            %{^file => refs} ->
              refs

            %{} ->
              {source(source_entry, :compile_references),
               source(source_entry, :export_references), source(source_entry, :modules)}
          end

        runtime = source(source_entry, :runtime_references)

        Enum.reduce(modules, graph, fn module, graph ->
          graph =
            if is_map_key(pending_modules, module),
              do: add_edges(compile, {module, :compile}, graph),
              else: graph

          graph = add_edges(export, {module, :export}, graph)
          add_edges(runtime, {module, :runtime}, graph)
        end)
      end)

    seeds = for {module, true} <- compiling, do: {module, :compiling}
    held = hold_files_fixpoint(candidates, seeds, graph, pending_modules, %{}, %{})

    if map_size(held) == map_size(candidates) do
      {Map.keys(candidates), %{}}
    else
      {for({file, _} <- candidates, not is_map_key(held, file), do: file), held}
    end
  end

  # Labels modules as undecided or tainted starting from the given seeds and
  # holds the candidates that use them at compile time (or the exports of held
  # files). The modules of newly held files become seeds until nothing changes.
  defp hold_files_fixpoint(candidates, seeds, graph, pending, labels, held) do
    labels = label_modules(seeds, graph, pending, labels)

    new_held =
      for {file, {compile, export, _} = entry} <- candidates,
          not is_map_key(held, file),
          has_any_key?(labels, compile) or
            Enum.any?(export, &(Map.get(labels, &1) == :held)),
          into: %{},
          do: {file, entry}

    if new_held == %{} do
      held
    else
      seeds = for {_, {_, _, modules}} <- new_held, module <- modules, do: {module, :held}
      hold_files_fixpoint(candidates, seeds, graph, pending, labels, Map.merge(held, new_held))
    end
  end

  defp label_modules([{module, label} | rest], graph, pending, labels) do
    if label == :compiling or rank(label) > rank(Map.get(labels, module)) do
      labels = if label == :compiling, do: labels, else: Map.put(labels, module, label)

      rest =
        for {target, kind} <- Map.get(graph, module, []),
            next = next_label(label, kind, is_map_key(pending, target)),
            next != nil,
            reduce: rest,
            do: (rest -> [{target, next} | rest])

      label_modules(rest, graph, pending, labels)
    else
      label_modules(rest, graph, pending, labels)
    end
  end

  defp label_modules([], _graph, _pending, labels), do: labels

  # A compile reference to anything being compiled, undecided or tainted, or an
  # export reference to anything being compiled or undecided, makes a pending
  # module undecided. Runtime and export references to undecided or tainted
  # modules taint the module.
  defp next_label(_, :compile, _pending?), do: :undecided
  defp next_label(label, :export, true) when label in [:compiling, :undecided], do: :undecided
  defp next_label(:compiling, _kind, _pending?), do: nil
  defp next_label(_, _kind, _pending?), do: :tainted

  defp rank(nil), do: 0
  defp rank(:tainted), do: 1
  defp rank(:held), do: 2
  defp rank(:undecided), do: 3

  defp add_edges(refs, edge, graph) do
    Enum.reduce(refs, graph, &Map.update(&2, &1, [edge], fn edges -> [edge | edges] end))
  end

  # This function receives the manifest entries and some source
  # files that have changed. Then it recursively figures out
  # all the files that changed (via the module dependencies) and
  # return the non-changed entries and the removed sources.
  defp update_stale_entries(
         modules,
         _sources,
         _moduleless,
         [],
         stale_modules,
         stale_exports,
         _compile_path,
         _tracers
       )
       when stale_modules == %{} and stale_exports == %{} do
    {modules, %{}, []}
  end

  defp update_stale_entries(
         modules,
         sources,
         moduleless,
         changed,
         stale_modules,
         stale_exports,
         compile_path,
         tracers
       ) do
    changed = Map.from_keys(changed, true)
    Enum.each(changed, fn {file, true} -> trace_purge(file, sources, tracers) end)
    reducer = &remove_stale_entry(&1, &2, sources, stale_exports, compile_path, tracers)

    {pending_modules, exports, changed, stale_modules} =
      remove_stale_entries(modules, %{}, changed, stale_modules, reducer)

    # Files without modules are not reached by the entries above, so we
    # check their compile references directly. Their code runs at compile
    # time, so they have no other references that would require recompilation.
    changed =
      Enum.reduce(moduleless, changed, fn file, changed ->
        case sources do
          %{^file => source(modules: [], compile_references: compile_references)}
          when not is_map_key(changed, file) ->
            if has_any_key?(stale_modules, compile_references) do
              trace_purge(file, sources, tracers)
              Map.put(changed, file, true)
            else
              changed
            end

          %{} ->
            changed
        end
      end)

    {pending_modules, exports, Map.keys(changed)}
  end

  defp remove_stale_entries(modules, exports, old_changed, old_stale, reducer) do
    {pending_modules, exports, new_changed, new_stale} =
      Enum.reduce(modules, {modules, exports, old_changed, old_stale}, reducer)

    if map_size(new_stale) > map_size(old_stale) or map_size(new_changed) > map_size(old_changed) do
      remove_stale_entries(pending_modules, exports, new_changed, new_stale, reducer)
    else
      {pending_modules, exports, new_changed, new_stale}
    end
  end

  defp remove_stale_entry(entry, acc, sources, stale_exports, compile_path, tracers) do
    {module, module(kind: kind, sources: source_files, export: export)} = entry
    {pending_modules, exports, changed, stale_modules} = acc

    {compile_references, export_references, runtime_references} =
      Enum.reduce(source_files, {[], [], []}, fn file, {compile_acc, export_acc, runtime_acc} ->
        source(
          compile_references: compile_refs,
          export_references: export_refs,
          runtime_references: runtime_refs
        ) = Map.fetch!(sources, file)

        {compile_acc ++ compile_refs, export_acc ++ export_refs, runtime_acc ++ runtime_refs}
      end)

    cond do
      # If I changed in disk or have a compile time reference to
      # something stale or have a reference to an old export,
      # I need to be recompiled.
      has_any_key?(changed, source_files) or has_any_key?(stale_modules, compile_references) or
          has_any_key?(stale_exports, export_references) ->
        remove_and_purge(beam_path(compile_path, module), module)

        changed =
          Enum.reduce(source_files, changed, fn file, changed ->
            if is_map_key(changed, file) do
              changed
            else
              trace_purge(file, sources, tracers)
              Map.put(changed, file, true)
            end
          end)

        {Map.delete(pending_modules, module), Map.put(exports, module, export), changed,
         put_stale(stale_modules, module, kind)}

      # If I have a runtime references to something stale,
      # I am stale too.
      has_any_key?(stale_modules, runtime_references) ->
        {pending_modules, exports, changed, put_stale(stale_modules, module, kind)}

      # Otherwise, we don't store it anywhere
      true ->
        {pending_modules, exports, changed, stale_modules}
    end
  end

  # Protocols dispatch to their implementations at runtime, so
  # implementations are runtime dependencies of their protocols.
  # Therefore, if an implementation is stale, the protocol is too.
  defp put_stale(stale_modules, module, {:impl, protocol}),
    do: stale_modules |> Map.put(module, true) |> Map.put(protocol, true)

  defp put_stale(stale_modules, module, _kind),
    do: Map.put(stale_modules, module, true)

  defp trace_purge(_file, _sources, []), do: :ok

  defp trace_purge(file, sources, tracers) do
    case sources do
      %{^file => source(modules: modules)} ->
        env = %{:elixir_env.new() | file: Path.absname(file), context_modules: modules}
        :elixir_env.trace(:purge, %{env | tracers: tracers})

      %{} ->
        :ok
    end
  end

  defp has_any_key?(map, enumerable) do
    map != %{} and Enum.any?(enumerable, &Map.has_key?(map, &1))
  end

  defp stale_local_deps(local_deps, manifest, stale_modules, modified, timestamp, deps_exports) do
    base = Path.basename(manifest)

    # The stale modules so far will become both stale_modules and stale_exports,
    # as any export from a dependency needs to be recompiled.
    stale_modules = Map.from_keys(stale_modules, true)

    # Timestamps have a resolution of seconds, so a dependency compiled within
    # the same second as our manifest may have been compiled before or after we
    # last looked at it. In those cases, we compare the md5 of its modules.
    {read_deps, unread_manifests} =
      Enum.reduce(local_deps, {[], []}, fn %{opts: opts} = dep, {read, unread} ->
        manifest = Path.join([opts[:build], ".mix", base])
        dep_modified = Mix.Utils.last_modified(manifest)

        cond do
          dep_modified == 0 -> {read, unread}
          dep_modified >= modified -> {[{dep, manifest} | read], unread}
          true -> {read, [manifest | unread]}
        end
      end)

    {modules, exports, deps_exports, protocols_and_impls, read?} =
      read_local_deps(Enum.reverse(read_deps), stale_modules, modified, timestamp, deps_exports)

    {modules, exports, deps_exports, protocols_and_impls, unread_manifests, read?}
  end

  defp read_local_deps(read_deps, stale_modules, modified, timestamp, deps_exports) do
    for {%{app: app, opts: opts}, manifest} <- read_deps,
        reduce: {stale_modules, stale_modules, deps_exports, protocols_and_impls(), false} do
      {modules, exports, deps_exports, protocols_and_impls, _read?} ->
        ebin = Path.join(opts[:build], "ebin")

        {manifest_modules, manifest_sources, manifest_parents} =
          read_manifest_with_parents(manifest)

        dep_exports = Map.get(deps_exports, app, %{})

        # If the Erlang modules of the dependency changed, we consider all
        # of them stale, as we do for the Erlang modules of the project.
        {modules, exports} =
          if Mix.Utils.stale?([Path.join(Path.dirname(manifest), "compile.erlang")], [modified]) do
            {Enum.reduce(manifest_parents, modules, &Map.put(&2, &1, true)),
             Enum.reduce(manifest_parents, exports, &Map.put(&2, &1, true))}
          else
            {modules, exports}
          end

        # Update modules, exports, and dep exports based on removed modules
        {modules, exports, dep_exports} =
          Enum.reduce(dep_exports, {modules, exports, dep_exports}, fn
            {mod, _}, {modules, exports, dep_exports} ->
              case manifest_modules do
                %{^mod => _} ->
                  {modules, exports, dep_exports}

                _ ->
                  {Map.put(modules, mod, true), Map.put(exports, mod, true),
                   Map.delete(dep_exports, mod)}
              end
          end)

        dep_modules =
          for {module, module(timestamp: module_timestamp)} <- manifest_modules,
              module_timestamp > modified or
                (module_timestamp == modified and
                   beam_md5_changed?(ebin, module, dep_exports)),
              do: module

        # If any module has a compile time dependency on a changed module
        # within the dependency, they will be recompiled. However, export
        # and runtime dependencies won't have recompiled so we need to
        # propagate them to the parent app.
        #
        # Local deps are topologically sorted, so we seed the fixpoint with
        # the stale modules of previous deps, as they may be reached via
        # runtime references, and then keep only this dependency's modules.
        dep_modules = Map.from_keys(dep_modules, true)

        dep_modules =
          manifest_sources
          |> fixpoint_non_compile_modules(Map.merge(modules, dep_modules))
          |> Map.filter(fn {mod, _} -> is_map_key(manifest_modules, mod) end)

        old_dep_exports = dep_exports

        {exports, dep_exports} =
          Enum.reduce(dep_modules, {exports, dep_exports}, fn {mod, _}, {exports, dep_exports} ->
            export =
              if Code.ensure_loaded?(mod) and function_exported?(mod, :__info__, 1) do
                mod.__info__(:exports_md5)
              end

            # The md5 is only needed if the module may be compared within the
            # same second as our manifest, so we only store it in such cases.
            %{^mod => module(timestamp: module_timestamp)} = manifest_modules
            md5 = if module_timestamp >= timestamp, do: beam_md5(ebin, mod)
            dep_exports = Map.put(dep_exports, mod, {export, md5})

            # If the exports are the same, then the API did not change,
            # so we do not mark the export as stale. Note this has to
            # be very conservative. If the module is not loaded or if
            # the exports were not there, we need to consider it a stale export.
            case old_dep_exports do
              # They still match, nothing to change
              %{^mod => {^export, _}} ->
                {exports, dep_exports}

              # Now, it either matched and they are different, which means there was
              # an export at some point OR it didn't exist before, which means adding
              # it as an export is likely a no-op anyway
              _ ->
                {Map.put(exports, mod, true), dep_exports}
            end
          end)

        modules = Map.merge(modules, dep_modules)
        deps_exports = Map.put(deps_exports, app, dep_exports)

        protocols_and_impls =
          protocols_and_impls_from_modules(manifest_modules, protocols_and_impls)

        {modules, exports, deps_exports, protocols_and_impls, true}
    end
  end

  defp beam_md5_changed?(ebin, module, dep_exports) do
    case dep_exports do
      %{^module => {_, md5}} when md5 != nil -> md5 != beam_md5(ebin, module)
      %{} -> true
    end
  end

  defp beam_md5(ebin, module) do
    case :beam_lib.md5(beam_path(ebin, module) |> String.to_charlist()) do
      {:ok, {_, md5}} -> md5
      {:error, _, _} -> nil
    end
  end

  defp fixpoint_non_compile_modules(sources, modules) when modules != %{} do
    fixpoint_non_compile_modules(Map.to_list(sources), modules, false, [])
  end

  defp fixpoint_non_compile_modules(_sources, modules) do
    modules
  end

  defp fixpoint_non_compile_modules(
         [{_source_path, source_entry} = pair | sources],
         modules,
         new?,
         pending_sources
       ) do
    source(export_references: export_refs, runtime_references: runtime_refs) = source_entry

    if has_any_key?(modules, export_refs) or has_any_key?(modules, runtime_refs) do
      new_modules = Enum.reject(source(source_entry, :modules), &Map.has_key?(modules, &1))
      modules = Enum.reduce(new_modules, modules, &Map.put(&2, &1, true))
      new? = new? or new_modules != []
      fixpoint_non_compile_modules(sources, modules, new?, pending_sources)
    else
      pending_sources = [pair | pending_sources]
      fixpoint_non_compile_modules(sources, modules, new?, pending_sources)
    end
  end

  defp fixpoint_non_compile_modules([], modules, new?, pending_sources)
       when new? == false or pending_sources == [],
       do: modules

  defp fixpoint_non_compile_modules([], modules, true, pending_sources),
    do: fixpoint_non_compile_modules(pending_sources, modules, false, [])

  defp remove_and_purge(beam, module) do
    _ = File.rm(beam)

    if Code.loaded?(module) do
      :code.purge(module)
      :code.delete(module)
    end
  end

  defp purge_modules_in_path(path) do
    with {:ok, beams} <- File.ls(path) do
      Enum.each(beams, fn beam ->
        module = beam |> Path.rootname() |> String.to_unsafe_atom()

        if Code.loaded?(module) do
          :code.purge(module)
          :code.delete(module)
        end
      end)
    end
  end

  defp previous_warnings(sources, print?) do
    for {_, source(compile_warnings: compile_warnings, runtime_warnings: runtime_warnings)} <-
          sources,
        diagnostic <- compile_warnings ++ runtime_warnings do
      if print? do
        Mix.shell().print_app()
        Code.print_diagnostic(diagnostic)
      end

      diagnostic
    end
  end

  defp apply_warnings(sources, [], []) do
    sources
  end

  defp apply_warnings(sources, runtime_warnings, compile_warnings) do
    cwd = File.cwd!()
    runtime_group = Enum.group_by(runtime_warnings, & &1.source)
    compile_group = Enum.group_by(compile_warnings, & &1.source)

    for {source_path, source_entry} <- sources, into: %{} do
      source(
        runtime_warnings: runtime_warnings,
        compile_warnings: compile_warnings,
        external: external
      ) = source_entry

      keys = [
        Path.absname(source_path, cwd)
        | Enum.map(external, &(&1 |> elem(0) |> Path.absname(cwd)))
      ]

      runtime_warnings =
        case Enum.flat_map(keys, &Map.get(runtime_group, &1, [])) do
          [] -> runtime_warnings
          runtime_warnings -> runtime_warnings
        end

      compile_warnings =
        case Enum.flat_map(keys, &Map.get(compile_group, &1, [])) do
          [] -> compile_warnings
          compile_warnings -> compile_warnings
        end

      {source_path,
       source(source_entry,
         runtime_warnings: runtime_warnings,
         compile_warnings: compile_warnings
       )}
    end
  end

  defp diagnostic(
         %{
           file: file,
           position: position,
           message: message,
           severity: severity,
           stacktrace: stacktrace,
           span: span,
           source: source
         } = diagnostic
       ) do
    %Mix.Task.Compiler.Diagnostic{
      file: file,
      source: source,
      position: position,
      message: message,
      severity: severity,
      compiler_name: "Elixir",
      stacktrace: stacktrace,
      span: span,
      details: Map.get(diagnostic, :details, nil)
    }
  end

  ## Merging of lock and config files

  # Value for app didn't change
  defp merge_appset([{app, value} | old_set], [{app, value} | new_set], apps),
    do: merge_appset(old_set, new_set, apps)

  # Value for app changed
  defp merge_appset([{app, _} | old_set], [{app, _} | new_set], apps),
    do: merge_appset(old_set, new_set, [app | apps])

  # Added value for app
  defp merge_appset([{app1, _} | _] = old_set, [{app2, _} | new_set], apps)
       when app1 > app2,
       do: merge_appset(old_set, new_set, [app2 | apps])

  # Removed value for app
  defp merge_appset([{app1, _} | old_set], [{app2, _} | _] = new_set, apps)
       when app1 < app2,
       do: merge_appset(old_set, new_set, [app1 | apps])

  # One of them is done, add the others
  defp merge_appset(old_set, new_set, apps) do
    apps = Enum.reduce(old_set, apps, fn {app, _}, apps -> [app | apps] end)
    Enum.reduce(new_set, apps, fn {app, _}, apps -> [app | apps] end)
  end

  defp debug_recompile(reason) do
    if Mix.debug?() do
      Mix.shell().info("-- Recompiling #{inspect(Mix.Project.config()[:app])} because #{reason}")
    end
  end

  defp deps_on(apps) do
    apps = Map.from_keys(apps, true)
    deps_on(Mix.Dep.cached(), apps)
  end

  defp deps_on([%{app: app, deps: deps, scm: scm} | cached_deps], apps) do
    cond do
      # We have already seen this dep
      Map.has_key?(apps, app) ->
        deps_on(cached_deps, apps)

      # Local dependencies are recompiled incrementally and we track
      # the modules they recompiled in stale_local_deps
      not scm.fetchable?() ->
        deps_on(cached_deps, apps)

      # It depends on one of the apps, store it
      Enum.any?(deps, &Map.has_key?(apps, &1.app)) ->
        deps_on(cached_deps, Map.put(apps, app, true))

      # Otherwise it is unaffected
      true ->
        deps_on(cached_deps, apps)
    end
  end

  defp deps_on([], apps), do: apps

  ## Manifest handling

  @default_manifest {%{}, %{}, %{}, [], nil, nil, nil, 0, {0, %{}}, {%{}, %{}}}

  # Similar to read_manifest, but for internal consumption and with data migration support.
  defp parse_manifest(manifest, compile_path) do
    try do
      manifest |> File.read!() |> :erlang.binary_to_term()
    rescue
      _ ->
        @default_manifest
    else
      {@manifest_vsn, modules, sources, local_exports, parent, cache_key, cwd, deps_config,
       project_mtime, config_mtime, protocols_and_impls} ->
        {modules, sources, local_exports, parent, cache_key, cwd, deps_config, project_mtime,
         config_mtime, protocols_and_impls}

      # {vsn, %{module => record}, sources, ...} v22-?
      # {vsn, [module_record], sources, ...} v5-v21
      manifest when is_tuple(manifest) and is_integer(elem(manifest, 0)) ->
        purge_old_manifest(compile_path, elem(manifest, 1))

      # v1-v4
      [vsn | data] when is_integer(vsn) ->
        purge_old_manifest(compile_path, data)

      _ ->
        @default_manifest
    end
  end

  defp purge_old_manifest(compile_path, data) do
    try do
      # If data is a list, we have an old manifest and
      # we convert it to the same format as maps.
      data =
        if is_list(data) do
          for entry <- data, elem(entry, 0) == :module do
            {elem(entry, 1), entry}
          end
        else
          data
        end

      for {module, _} <- data do
        remove_and_purge(beam_path(compile_path, module), module)
      end
    rescue
      _ ->
        Mix.raise(
          "Cannot clean-up stale manifest, please run \"mix clean --deps\" manually before proceeding"
        )
    end

    @default_manifest
  end

  defp write_manifest(
         manifest,
         %{} = modules,
         %{} = sources,
         exports,
         parents,
         cache_key,
         deps_config,
         project_mtime,
         config_mtime,
         protocols_and_impls,
         timestamp
       ) do
    File.mkdir_p!(Path.dirname(manifest))

    term =
      {@manifest_vsn, modules, sources, exports, parents, cache_key, File.cwd!(), deps_config,
       project_mtime, config_mtime, protocols_and_impls}

    manifest_data = :erlang.term_to_binary(term, [:compressed])
    File.write!(manifest, manifest_data)
    File.touch!(manifest, timestamp)
    delete_checkpoints(manifest)

    # Since Elixir is a dependency itself, we need to touch the lock
    # so the current Elixir version, used to compile the files above,
    # is properly stored.
    config = Mix.Project.config()
    Mix.Dep.ElixirSCM.update(config[:build_scm], config[:deps_lock])
    :ok
  end

  defp beam_path(compile_path, module) do
    Path.join(compile_path, Atom.to_string(module) <> ".beam")
  end

  defp parse_checkpoint(type, manifest) when type in [:update, :verify] do
    try do
      (manifest <> ".#{type}.cp") |> File.read!() |> :erlang.binary_to_term()
    rescue
      _ -> :error
    else
      {@checkpoint_vsn, data} -> {:ok, data}
      _ -> :error
    end
  end

  defp write_checkpoint(type, manifest, data) when type in [:update, :verify] do
    File.mkdir_p!(Path.dirname(manifest))
    term = {@checkpoint_vsn, data}
    checkpoint_data = :erlang.term_to_binary(term)
    File.write!(manifest <> ".#{type}.cp", checkpoint_data)
  end

  defp delete_checkpoints(manifest) do
    File.rm(manifest <> ".update.cp")
    File.rm(manifest <> ".verify.cp")
  end

  defp unless_warnings_as_errors(opts, {status, all_warnings}) do
    if all_warnings != [] and opts[:warnings_as_errors] do
      message = "Compilation failed due to warnings while using the --warnings-as-errors option"
      IO.puts(:stderr, message)
      {:error, all_warnings}
    else
      {status, all_warnings}
    end
  end

  defp modules_diff(compiled_modules, previous_modules, all_modules, timestamp) do
    {changed, added} =
      compiled_modules
      |> Map.keys()
      |> Enum.split_with(&Map.has_key?(all_modules, &1))

    # Previous modules include all modules from stale and removed files,
    # so the ones which were not compiled again are the removed ones
    removed =
      for {module, _} <- previous_modules, not Map.has_key?(compiled_modules, module), do: module

    %{
      added: added,
      changed: changed,
      removed: removed,
      timestamp: timestamp
    }
  end

  ## Compiler loop
  # The compiler is invoked in a separate process so we avoid blocking its main loop.

  defp compiler_loop(manifest, stale, stale_modules, dest, timestamp, reinfer, opts, state) do
    ref = make_ref()
    parent = self()
    compilation_threshold = opts[:long_compilation_threshold] || 10
    verification_threshold = opts[:long_verification_threshold] || 10
    verbose = Keyword.get(opts, :verbose, false)
    verification = Keyword.get(opts, :verification, true)
    extra_opts = Keyword.take(opts, [:profile, :purge_compiler_modules])

    if not verification and not Mix.debug?() do
      Mix.shell().error("--no-verification flag is only recommended with MIX_DEBUG=1")
    end

    pid =
      spawn_link(fn ->
        compile_opts = [
          after_compile: fn ->
            compiler_call(parent, ref, {:after_compile, manifest, opts})
          end,
          each_cycle: fn ->
            compiler_call(parent, ref, {:each_cycle, stale_modules, dest, timestamp, reinfer})
          end,
          each_deadlock: fn ->
            compiler_call(parent, ref, {:each_deadlock, dest, timestamp})
          end,
          each_file: fn file, lexical ->
            compiler_call(parent, ref, {:each_file, file, lexical, verbose})
          end,
          each_module: fn file, module, _binary ->
            compiler_call(parent, ref, {:each_module, file, module, System.os_time(:second)})
          end,
          each_long_compilation: fn file, pid ->
            Mix.shell().info(
              "Compiling #{Path.relative_to(file, File.cwd!())} " <>
                "(it's taking more than #{compilation_threshold}s)#{debug_stacktrace(pid)}"
            )
          end,
          each_long_verification: fn module, pid ->
            Mix.shell().info(
              "Verifying #{inspect(module)} " <>
                "(it's taking more than #{verification_threshold}s)#{debug_stacktrace(pid)}"
            )
          end,
          long_compilation_threshold: compilation_threshold,
          long_verification_threshold: verification_threshold,
          beam_timestamp: timestamp,
          return_diagnostics: true,
          verification: verification
        ]

        response =
          Kernel.ParallelCompiler.compile_to_path(stale, dest, compile_opts ++ extra_opts)

        send(parent, {ref, response})
      end)

    compiler_loop(ref, pid, state, File.cwd!())
  end

  defp compiler_call(parent, ref, info) do
    send(parent, {ref, info})

    receive do
      {^ref, response} -> response
    end
  end

  defp compiler_loop(ref, pid, state, cwd) do
    receive do
      {^ref, {:after_compile, manifest, opts}} ->
        {response, state} = after_compile(manifest, state, opts)
        send(pid, {ref, response})
        compiler_loop(ref, pid, state, cwd)

      {^ref, {:each_deadlock, dest, timestamp}} ->
        {response, state} = each_deadlock(dest, timestamp, state)
        send(pid, {ref, response})
        compiler_loop(ref, pid, state, cwd)

      {^ref, {:each_cycle, stale_modules, dest, timestamp, reinfer}} ->
        {response, state} = each_cycle(stale_modules, dest, timestamp, reinfer, state)
        send(pid, {ref, response})
        compiler_loop(ref, pid, state, cwd)

      {^ref, {:each_file, file, lexical, verbose}} ->
        # Read the relevant file information and unblock the compiler
        references = Kernel.LexicalTracker.references(lexical)
        send(pid, {ref, :ok})
        state = each_file(file, references, verbose, state, cwd)
        compiler_loop(ref, pid, state, cwd)

      {^ref, {:each_module, file, module, timestamp}} ->
        # Read the relevant module information and unblock the compiler
        kind = detect_kind(module)
        external = Module.get_attribute(module, :external_resource)
        new_export = Module.get_attribute(module, :exports_md5)
        recompile? = Module.defines?(module, {:__mix_recompile__?, 0}, :def)
        send(pid, {ref, :ok})

        state =
          each_module(file, module, kind, external, new_export, recompile?, state, timestamp, cwd)

        compiler_loop(ref, pid, state, cwd)

      {^ref, {:ok, _modules, info}} ->
        {:ok, info, state}

      {^ref, {:error, errors, info}} ->
        {:error, errors, info, state}
    end
  end

  defp after_compile(manifest, state, opts) do
    %{modules: modules, pending_modules: pending_modules, consolidation: consolidation} = state
    write_checkpoint(:verify, manifest, Map.keys(modules))
    consolidation = maybe_consolidate(consolidation, modules, pending_modules, opts)
    {:ok, %{state | consolidation: consolidation}}
  end

  # Computes the next files to compile. There are two potential sources:
  #
  # * We need to go through all exports that we have confirmed that changed.
  #   When we first compile, we store all removed/changed modules as stale
  #   exports. Then, if they are not compiled again, or compiled with a
  #   different exports MD5, they remain as stale, causing the next cycle.
  #
  # * In case a module is defined in two places, we add all sources to changed
  #
  # Modules in held files have unknown exports. On deadlock, files may still be
  # compiling, so we only consider the exports of modules compiled so far, and
  # we release all held files, as one of them may be what is missing.
  defp next_files(release_held?, dest, timestamp, state) do
    %{
      modules: modules,
      sources: sources,
      changed: changed,
      held: held,
      pending_modules: pending_modules,
      moduleless: moduleless,
      stale_exports: stale_exports,
      tracers: tracers
    } = state

    known_stale_exports =
      if release_held? do
        Map.intersect(modules, stale_exports)
      else
        held_modules =
          for {_file, {_compile, _export, modules}} <- held, module <- modules, do: module

        Map.drop(stale_exports, held_modules)
      end

    {pending_modules, new_exports, changed} =
      update_stale_entries(
        pending_modules,
        sources,
        moduleless,
        changed,
        %{},
        known_stale_exports,
        dest,
        tracers
      )

    {ready, held} =
      if release_held?,
        do: {changed ++ Map.keys(held), %{}},
        else: hold_files(changed, held, pending_modules, sources)

    # Those files have been changed transitively, so we mark them as changed
    # in case compilation fails mid-cycle. The combination of the outdated
    # timestamp plus the missing BEAM files (which were removed in
    # update_stale_entries above) will cause them to be recompiled next time.
    for file <- changed do
      File.touch!(file, timestamp)
    end

    # Now we need to detect the new stale_exports.
    # This is a simplified version of update_stale_sources.
    {sources, stale_exports} =
      Enum.reduce(changed, {sources, stale_exports}, fn file, {acc_sources, acc_modules} ->
        source(size: size, digest: digest, modules: modules) = Map.fetch!(acc_sources, file)
        acc_modules = Enum.reduce(modules, acc_modules, &Map.put(&2, &1, true))
        {Map.replace!(acc_sources, file, source(size: size, digest: digest)), acc_modules}
      end)

    if ready != [] do
      Mix.Utils.compiling_n(length(ready), :ex)
    end

    state = %{
      state
      | changed: [],
        held: held,
        sources: sources,
        stale_exports: stale_exports,
        exports: Map.merge(state.exports, new_exports),
        pending_modules: pending_modules
    }

    {ready, state}
  end

  defp each_deadlock(dest, timestamp, state) do
    # If files are held, the deadlock may be caused by a file waiting on
    # a held module (for example, a new compile-time dependency). So we
    # settle what we can and release the held files.
    if state.held == %{} do
      {[], state}
    else
      next_files(true, dest, timestamp, state)
    end
  end

  defp each_cycle(stale_modules, dest, timestamp, reinfer, state) do
    {ready, state} = next_files(false, dest, timestamp, state)
    %{modules: modules, sources: sources, pending_modules: pending_modules} = state

    cond do
      ready != [] ->
        {{:compile, ready, []}, state}

      reinfer == :all ->
        sources =
          Map.new(sources, fn {source_path, source_entry} ->
            {source_path, source(source_entry, runtime_warnings: [])}
          end)

        reinfer_paths = beam_paths(Map.keys(pending_modules), dest)
        state = %{state | sources: sources}
        {{:runtime, reinfer_paths, [], []}, state}

      true ->
        # We merge stale_modules (which is a map of %{module => true} that the user changed,
        # including modules that no longer exist) into a map of modules we compiled (which
        # is a map of %{module => record}). This is fine because we only care about the keys.
        # Protocols whose implementations were added or removed are consolidated again, so
        # they are considered changed as well.
        changed_protocols = changed_protocols(state.consolidation, modules, pending_modules)

        # Modules which were not compiled but depend on stale modules from other
        # applications must have their signatures inferred again. Those are also
        # considered changed, so anything that depends on them is verified again.
        reinfer_modules =
          for {_source_path,
               source(
                 export_references: export_refs,
                 runtime_references: runtime_refs,
                 modules: source_modules
               )} <- sources,
              has_any_key?(reinfer, export_refs) or has_any_key?(reinfer, runtime_refs),
              module <- source_modules,
              not is_map_key(modules, module),
              do: module

        changed_modules =
          modules
          |> Map.merge(stale_modules)
          |> Map.merge(changed_protocols)
          |> Map.merge(Map.from_keys(reinfer_modules, true))

        # Now we do a simple pass finding anything that directly depends on the modules that
        # changed. We don't need to compute a fixpoint, because now only the directly affected
        # matter. Since references to modules in the same file are not stored, we also check
        # the modules defined by each file against changed protocols, as those are the only
        # modules that change without their files being compiled again (reinferred modules
        # are found through their references to stale modules).
        {sources, runtime_modules} =
          Enum.reduce(sources, {sources, []}, fn
            {source_path, source_entry}, {acc_sources, acc_modules} ->
              source(
                export_references: export_refs,
                runtime_references: runtime_refs,
                modules: source_modules
              ) = source_entry

              if has_any_key?(changed_modules, export_refs) or
                   has_any_key?(changed_modules, runtime_refs) or
                   has_any_key?(changed_protocols, source_modules) do
                acc_sources =
                  Map.replace!(
                    acc_sources,
                    source_path,
                    source(source_entry, runtime_warnings: [])
                  )

                new_modules =
                  Enum.reject(source_modules, &Map.has_key?(changed_modules, &1))

                {acc_sources, new_modules ++ acc_modules}
              else
                {acc_sources, acc_modules}
              end
          end)

        reinfer_paths = beam_paths(reinfer_modules, dest)
        runtime_paths = beam_paths(runtime_modules, dest)
        state = %{state | sources: sources}
        {{:runtime, reinfer_paths, runtime_paths, []}, state}
    end
  end

  defp beam_paths(modules, dest) do
    Enum.map(modules, &{&1, Path.join(dest, Atom.to_string(&1) <> ".beam")})
  end

  defp each_file(file, references, verbose, state, cwd) do
    {compile_references, export_references, runtime_references, compile_env} = references
    %{sources: sources} = state

    file = Path.relative_to(file, cwd)

    if verbose do
      Mix.shell().info("Compiled #{file}")
    end

    compile_references =
      Enum.reject(compile_references, &match?("elixir_" <> _, Atom.to_string(&1)))

    source(modules: source_modules) = source = Map.fetch!(sources, file)
    compile_references = compile_references -- source_modules
    export_references = export_references -- source_modules
    runtime_references = runtime_references -- source_modules

    source =
      source(
        source,
        # We preserve the digest if the file is recompiled but not changed
        digest: source(source, :digest) || file |> File.read!() |> digest_contents(),
        compile_references: compile_references,
        export_references: export_references,
        runtime_references: runtime_references,
        compile_env: compile_env
      )

    %{state | sources: Map.replace!(sources, file, source)}
  end

  defp each_module(file, module, kind, external, new_export, recompile?, state, timestamp, cwd) do
    %{
      modules: modules,
      exports: exports,
      sources: sources,
      changed: changed,
      pending_modules: pending_modules,
      stale_exports: stale_exports
    } = state

    file = Path.relative_to(file, cwd)
    external = process_external_resources(external, cwd)
    old_export = Map.get(exports, module)

    stale_exports =
      if old_export && old_export != new_export do
        stale_exports
      else
        Map.delete(stale_exports, module)
      end

    module_sources =
      case modules do
        %{^module => module(sources: old_sources)} -> [file | List.delete(old_sources, file)]
        %{} -> [file]
      end

    source =
      Map.get(sources, file) ||
        Mix.raise(
          "Could not find source for #{inspect(file)}. Make sure the :elixirc_paths configuration " <>
            "is a list of relative paths to the current project or absolute paths to external directories"
        )

    source =
      source(
        source,
        external: external ++ source(source, :external),
        modules: [module | source(source, :modules)]
      )

    entry =
      module(
        kind: kind,
        sources: module_sources,
        export: new_export,
        timestamp: timestamp,
        recompile?: recompile?
      )

    modules = Map.put(modules, module, entry)
    sources = Map.replace!(sources, file, source)

    # In case the module defined is pending, this is a source conflict.
    # So we need to compile all duplicates.
    changed =
      case pending_modules do
        %{^module => module(sources: sources)} -> sources ++ changed
        %{} -> changed
      end

    %{state | modules: modules, changed: changed, sources: sources, stale_exports: stale_exports}
  end

  defp detect_kind(module) do
    protocol_metadata = Module.get_attribute(module, :__impl__)

    cond do
      is_list(protocol_metadata) and protocol_metadata[:protocol] ->
        {:impl, protocol_metadata[:protocol]}

      is_list(Module.get_attribute(module, :__protocol__)) ->
        :protocol

      true ->
        :module
    end
  end

  defp process_external_resources(external, cwd) do
    for file <- external do
      digest =
        case File.read(file) do
          {:ok, binary} -> digest_contents(binary)
          {:error, _} -> nil
        end

      {Path.relative_to(file, cwd), Mix.Utils.last_modified_and_size(file), digest}
    end
  end

  defp debug_stacktrace(pid) do
    with true <- Mix.debug?(),
         {:current_stacktrace, stacktrace} <- Process.info(pid, :current_stacktrace) do
      [?\n, Exception.format_stacktrace(stacktrace)]
    else
      _ -> ""
    end
  end

  ## Consolidation

  @doc """
  Returns protocols and implementations for the given `manifest`.
  """
  def protocols_and_impls_from_paths(paths) do
    paths
    |> Enum.map(&Path.join(&1, ".mix/compile.elixir"))
    |> protocols_and_impls_from_manifests(protocols_and_impls())
  end

  defp protocols_and_impls_from_manifests(manifests, protocols_and_impls) do
    Enum.reduce(manifests, protocols_and_impls, fn manifest, acc ->
      {modules, _} = read_manifest(manifest)
      protocols_and_impls_from_modules(modules, acc)
    end)
  end

  defp protocols_and_impls_from_modules(modules, protocols_and_impls) do
    Enum.reduce(modules, protocols_and_impls, fn
      {module, module(kind: kind, timestamp: timestamp)}, {protocols, impls} ->
        case kind do
          :protocol -> {Map.put(protocols, module, timestamp), impls}
          {:impl, protocol} -> {protocols, Map.put(impls, module, protocol)}
          _ -> {protocols, impls}
        end
    end)
  end

  defp protocols_and_impls(), do: {%{}, %{}}

  defp changed_protocols({:off, _, _}, _modules, _pending_modules) do
    %{}
  end

  defp changed_protocols({_, {_, old_impls}, protocols_and_impls}, modules, pending_modules) do
    protocols_and_impls = protocols_and_impls_from_modules(modules, protocols_and_impls)
    {_, new_impls} = protocols_and_impls_from_modules(pending_modules, protocols_and_impls)

    added =
      for {impl, protocol} <- new_impls,
          not is_map_key(old_impls, impl),
          into: %{},
          do: {protocol, true}

    for {impl, protocol} <- old_impls,
        not is_map_key(new_impls, impl),
        into: added,
        do: {protocol, true}
  end

  defp maybe_consolidate({:off, _, _}, _, _, _) do
    protocols_and_impls()
  end

  defp maybe_consolidate(
         {on_or_force, old_protocols_and_impls, protocols_and_impls},
         modules,
         pending_modules,
         opts
       ) do
    protocols_and_impls = protocols_and_impls_from_modules(modules, protocols_and_impls)
    protocols_and_impls = protocols_and_impls_from_modules(pending_modules, protocols_and_impls)

    Mix.Compilers.Protocol.compile(
      on_or_force == :force,
      old_protocols_and_impls,
      protocols_and_impls,
      opts
    )

    protocols_and_impls
  end
end
