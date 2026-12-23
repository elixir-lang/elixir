# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

defmodule Module.ParallelChecker do
  @moduledoc false
  @elixir_checker_version :elixir_erl.checker_version()

  import Kernel, except: [spawn: 3]

  @type cache() :: {pid(), :ets.tid()}
  @type warning() :: term()
  @type error() :: term()
  @type mode() :: :erlang | :elixir | :protocol

  @typedoc """
  Options for `start_link/1`.
  """
  @type start_link_opts :: [
          {:max_concurrency, pos_integer()}
          | {:long_verification_threshold, pos_integer()}
          | {:each_long_verification, (module() -> term()) | (module(), pid() -> term())}
          | {:profile, :time}
          | {atom(), term()}
        ]

  @doc """
  Initializes the parallel checker process.
  """
  @spec start_link(start_link_opts()) :: {:ok, cache()}
  def start_link(opts \\ []) do
    :proc_lib.start_link(__MODULE__, :init, [opts])
  end

  @doc """
  Stops the parallel checker process.
  """
  def stop({checker, _table}) do
    send(checker, {__MODULE__, :stop})
    :ok
  end

  @doc """
  Gets the parallel checker data from pdict.
  """
  def get do
    case :erlang.get(:elixir_checker_info) do
      {parent, nil} ->
        {:ok, cache} = start_link()
        put(parent, cache)
        {parent, cache}

      {parent, cache} ->
        {parent, cache}
    end
  end

  @doc """
  Stores the parallel checker information.
  """
  def put(pid, {checker, table}) when is_pid(pid) do
    :erlang.put(:elixir_checker_info, {pid, {checker, table}})
  end

  @doc """
  Spawns a process that runs the parallel checker.
  """
  def spawn({pid, {checker, table}}, module, module_map, signatures, beam_location, log) do
    # Protocols may have been consolidated. So if we know their beam location,
    # we discard their module map on purpose and start from file.
    if beam_location != [] and Keyword.has_key?(module_map.attributes, :__protocol__) do
      spawn_and_register_cache(pid, checker, table, module, List.to_string(beam_location), log)
    else
      {mode, module_tuple} = cache_from_module_map(table, module_map, signatures)
      ref = make_ref()
      spawned = spawn_checker(ref, pid, checker, table, module, module_tuple, log)
      register_cache_and_checker(checker, mode, module, spawned, ref)
      :ok
    end
  end

  defp spawn_checker(ref, pid, checker, table, module, module_tuple, log) do
    spawn(fn ->
      mon_ref = Process.monitor(pid)
      checker_ref = Process.monitor(checker)

      receive do
        {^ref, :check, profile} ->
          # Set the compiler info so we can collect warnings
          Process.link(pid)
          :erlang.put(:elixir_compiler_info, {pid, self()})
          {warnings, errors} = check_module(module_tuple, {checker, table}, log, profile)
          send(pid, {__MODULE__, module, warnings, errors})
          send(checker, {__MODULE__, :checked, ref})

        {:DOWN, ^mon_ref, _, _, _} ->
          :ok

        {:DOWN, ^checker_ref, _, _, _} ->
          :ok
      end
    end)
  end

  defp spawn_and_register_cache(pid, checker, table, module, info, log) do
    ref = make_ref()

    spawned =
      spawn(fn ->
        mon_ref = Process.monitor(pid)
        checker_ref = Process.monitor(checker)

        receive do
          {^ref, :cache} ->
            Process.link(pid)

            location =
              case :code.which(module) do
                [_ | _] = path -> path
                _ -> info
              end

            with {:ok, binary} <- File.read(location),
                 {:ok, {_, [{:debug_info, {:debug_info_v1, backend, data}}, {~c"ExCk", exck}]}} <-
                   :beam_lib.chunks(binary, [:debug_info, ~c"ExCk"]),
                 {:ok, module_map} <- backend.debug_info(:elixir_v1, module, data, []),
                 {@elixir_checker_version, contents} <- :erlang.binary_to_term(exck) do
              mode = cache_chunk(table, module, contents)
              module_tuple = module_map_to_module_tuple(module_map)
              spawned = spawn_checker(ref, pid, checker, table, module, module_tuple, log)
              :ets.insert(table, {module, mode})
              send(checker, {__MODULE__, :cached, module, spawned, ref})
            else
              _ ->
                # Nothing to check, so we notify everyone we are done
                :ets.insert(table, {module, :uncached})
                send(checker, {__MODULE__, :cached, module, nil, ref})
                send(pid, {__MODULE__, module, [], []})
            end

          {:DOWN, ^mon_ref, _, _, _} ->
            :ok

          {:DOWN, ^checker_ref, _, _, _} ->
            :ok
        end
      end)

    register_cache(checker, module, spawned, ref)
    :ok
  end

  @doc """
  Verifies the given compilation function
  by starting a checker if one does not exist.

  See `verify/3`.
  """
  def verify(fun) do
    case :erlang.get(:elixir_compiler_info) do
      :undefined ->
        previous = :erlang.put(:elixir_checker_info, {self(), nil})

        try do
          result = fun.()

          case :erlang.get(:elixir_checker_info) do
            {_, nil} -> :ok
            {_, cache} -> verify(cache, [])
          end

          result
        after
          {_, cache} = :erlang.get(:elixir_checker_info)

          if previous != :undefined do
            :erlang.put(:elixir_checker_info, previous)
          else
            :erlang.erase(:elixir_checker_info)
          end

          cache && stop(cache)
        end

      _ ->
        # If we are during compilation, then they will be
        # reported to the compiler, which will validate them.
        fun.()
    end
  end

  @doc """
  Receives pairs of module maps and BEAM binaries.

  Returns the updated list of warnings from the verification.
  """
  @spec verify(cache(), [{module(), Path.t()}]) :: {[warning()], [error()]}
  def verify({checker, table}, runtime_files) do
    log =
      case :erlang.get(:elixir_code_diagnostics) do
        :undefined -> :standard_error
        {_, log} -> log
      end

    for {module, file} <- runtime_files do
      spawn_and_register_cache(self(), checker, table, module, file, log)
    end

    count = :gen_server.call(checker, :start, :infinity)
    {warnings, errors} = collect_results(count, [], [], log || :standard_error)

    case :erlang.get(:elixir_code_diagnostics) do
      :undefined ->
        :ok

      {tail, tail_log} ->
        :erlang.put(:elixir_code_diagnostics, {errors ++ warnings ++ tail, tail_log})
    end

    {warnings, errors}
  end

  @doc """
  Infers the signatures of the given `{module, path}` pairs again
  and writes their updated checker chunks to disk.

  This must be called before `verify/2`, so the new signatures are used.
  All modules are inferred before any of them is written, so their
  results do not depend on each other. If a `timestamp` is given, it
  becomes the modification time of the written files.
  """
  @spec reinfer(cache(), [{module(), Path.t()}], term()) :: :ok
  def reinfer(cache, modules_paths, timestamp \\ nil)
  def reinfer(_cache, [], _timestamp), do: :ok

  def reinfer(cache, modules_paths, timestamp) do
    modules_paths
    |> Task.async_stream(fn {module, path} -> reinfer_module({self(), cache}, module, path) end,
      ordered: false,
      timeout: :infinity
    )
    # Get all results first to avoid writing files
    # while we are still doing inference
    |> Enum.flat_map(fn {:ok, result} -> result end)
    |> Enum.each(fn {path, binary} ->
      File.write!(path, binary, [:raw])
      if timestamp, do: File.touch!(path, timestamp)
    end)
  end

  defp reinfer_module(cache, module, path) do
    with {:ok, binary} <- File.read(path),
         {:ok, ^module, chunks} <- :beam_lib.all_chunks(binary),
         {_, chunk} <- List.keyfind(chunks, ~c"ExCk", 0),
         {@elixir_checker_version, %{exports: exports} = contents} <-
           :erlang.binary_to_term(chunk),
         # Protocols are not inferred, their signatures come from consolidation
         false <- Map.get(contents, :mode) == :protocol do
      signatures =
        case reinfer_signatures(cache, module, List.keyfind(chunks, ~c"Dbgi", 0)) do
          {:ok, signatures} ->
            signatures

          :error ->
            if Enum.any?(exports, fn {_, info} -> Map.get(info, :sig, :none) != :none end) do
              IO.warn(
                "cannot infer the signatures of #{inspect(module)} again because it " <>
                  "was compiled without debug info, its signatures will be discarded",
                []
              )
            end

            %{}
        end

      exports =
        for {fun_arity, info} <- exports do
          {fun_arity, %{info | sig: Map.get(signatures, fun_arity, :none)}}
        end

      if exports == contents.exports do
        []
      else
        contents = %{contents | exports: exports}
        [{"ExCk", new_chunk}] = :elixir_erl.checker_chunk(contents, [:deterministic])

        {:ok, new_binary} =
          chunks
          |> List.keyreplace(~c"ExCk", 0, {~c"ExCk", new_chunk})
          |> :beam_lib.build_module()

        [{path, new_binary}]
      end
    else
      _ -> []
    end
  end

  defp reinfer_signatures(cache, module, {_, dbgi}) do
    with {:debug_info_v1, backend, data} <- :erlang.binary_to_term(dbgi),
         {:ok, %{file: file, attributes: attributes, definitions: definitions}} <-
           backend.debug_info(:elixir_v1, module, data, []) do
      {:ok, Module.Types.infer_signatures(module, file, attributes, definitions, cache)}
    else
      _ -> :error
    end
  end

  defp reinfer_signatures(_cache, _module, false), do: :error

  defp collect_results(0, warnings, errors, _device) do
    {warnings, errors}
  end

  defp collect_results(count, warnings, errors, device) do
    receive do
      {:diagnostic, %{file: file, source: source} = diagnostic, read_snippet} ->
        :elixir_errors.print_diagnostic(diagnostic, read_snippet, device)

        diagnostic = %{
          diagnostic
          | file: file && Path.absname(file),
            source: source && Path.absname(source)
        }

        if Map.get(diagnostic, :severity, :warning) == :error do
          collect_results(count, warnings, [diagnostic | errors], device)
        else
          collect_results(count, [diagnostic | warnings], errors, device)
        end

      {__MODULE__, _module, new_warnings, new_errors} ->
        collect_results(count - 1, new_warnings ++ warnings, new_errors ++ errors, device)
    end
  end

  @doc """
  Returns the export kind and deprecation reason for the given MFA from
  the cache. If the module does not exist return `:badmodule`,
  or if the function does not exist return `{:badfunction, mode}`.
  """
  @spec fetch_export(cache(), module(), atom(), arity(), boolean()) ::
          {:ok, mode(), binary() | nil, {:infer, [term()] | nil, [term()]} | :none}
          | :badmodule
          | {:badfunction, mode()}
  def fetch_export({checker, table}, module, fun, arity, force?) do
    case :ets.lookup(table, module) do
      [] ->
        if force? do
          cache_module({checker, table}, module)
          fetch_export({checker, table}, module, fun, arity, false)
        else
          :badmodule
        end

      [{_key, :uncached}] ->
        cache_module({checker, table}, module)
        fetch_export({checker, table}, module, fun, arity, false)

      [{_key, :not_found}] ->
        :badmodule

      [{_key, mode}] ->
        case :ets.lookup(table, {module, {fun, arity}}) do
          [{_key, reason, signature}] -> {:ok, mode, reason, signature}
          [] -> {:badfunction, mode}
        end
    end
  end

  ## Module checking

  defp check_module(module_tuple, cache, log, profile) do
    {module, file, line, definitions, no_warn_undefined, behaviours, impls, attrs, after_verify} =
      module_tuple

    behaviour_warnings =
      Module.Behaviour.check_behaviours_and_impls(
        module,
        file,
        line,
        behaviours,
        impls,
        definitions
      )

    type_warnings =
      profile(module, profile, fn ->
        Module.Types.warnings(module, file, attrs, definitions, no_warn_undefined, cache)
      end)

    {warnings, errors} =
      type_warnings
      |> Kernel.++(behaviour_warnings)
      |> group_diagnostics()
      |> emit_diagnostics(file, log)
      |> Enum.split_with(&(&1.severity == :warning))

    Enum.each(after_verify, fn {verify_mod, verify_fun} ->
      apply(verify_mod, verify_fun, [module])
    end)

    {warnings, errors}
  end

  defp module_map_to_module_tuple(module_map) do
    %{
      module: module,
      file: file,
      compile_opts: compile_opts,
      definitions: definitions,
      attributes: attributes,
      impls: impls,
      after_verify: after_verify
    } = module_map

    # We match on both anno and line so we can load beams compiled by older Elixir versions
    line =
      case module_map do
        %{anno: anno} -> :erl_anno.line(anno)
        %{line: line} -> line
      end

    behaviours = for {:behaviour, module} <- attributes, do: module

    no_warn_undefined =
      compile_opts
      |> extract_no_warn_undefined()
      |> merge_compiler_no_warn_undefined()

    attributes = Keyword.take(attributes, [:__protocol__, :__impl__])

    {module, file, line, definitions, no_warn_undefined, behaviours, impls, attributes,
     after_verify}
  end

  defp extract_no_warn_undefined(compile_opts) do
    for(
      {:no_warn_undefined, values} <- compile_opts,
      value <- List.wrap(values),
      do: value
    )
  end

  defp merge_compiler_no_warn_undefined(no_warn_undefined) do
    case Code.get_compiler_option(:no_warn_undefined) do
      :all -> :all
      list when is_list(list) -> no_warn_undefined ++ list
    end
  end

  ## Warning helpers

  defp group_diagnostics(triplets) do
    {ungrouped, grouped} =
      Enum.reduce(triplets, {[], %{}}, fn {module, term, location}, {ungrouped, grouped} ->
        diagnostic = module.format_diagnostic(term)

        cond do
          # Diagnostics may be skipped when already reported by another one
          diagnostic == nil ->
            {ungrouped, grouped}

          Map.get(diagnostic, :group, false) ->
            locations = MapSet.new([location])

            grouped =
              Map.update(grouped, term, {locations, diagnostic}, fn
                {locations, diagnostic} -> {MapSet.put(locations, location), diagnostic}
              end)

            {ungrouped, grouped}

          true ->
            {[{[location], diagnostic} | ungrouped], grouped}
        end
      end)

    grouped =
      Enum.map(grouped, fn {_warning, {locations, diagnostic}} ->
        {Enum.sort(locations), diagnostic}
      end)

    Enum.sort(ungrouped ++ grouped)
  end

  defp emit_diagnostics(warnings, file, log) do
    Enum.flat_map(warnings, fn {locations, diagnostic} ->
      diagnostics = Enum.map(locations, &to_diagnostic(diagnostic, file, &1))
      log && print_diagnostics(diagnostics, log)
      diagnostics
    end)
  end

  defp print_diagnostics([diagnostic], device) do
    :elixir_errors.print_diagnostic(diagnostic, true, device)
  end

  defp print_diagnostics(diagnostics, device) do
    :elixir_errors.print_diagnostics(diagnostics, device)
  end

  defp to_diagnostic(diagnostic, source, {file, position, mfa}) when is_list(position) do
    file = Path.absname(file)

    %{
      severity: :warning,
      source: source,
      file: file,
      position: position_to_tuple(position),
      stacktrace: [to_stacktrace(file, position, mfa)],
      span: nil
    }
    |> Map.merge(diagnostic)
  end

  defp position_to_tuple(position) do
    case position[:column] do
      nil -> position[:line] || 0
      col -> {position[:line], col}
    end
  end

  defp to_stacktrace(file, pos, {module, fun, arity}),
    do: {module, fun, arity, location(file, pos)}

  defp to_stacktrace(file, pos, nil),
    do: {:elixir_compiler, :__FILE__, 1, location(file, pos)}

  defp to_stacktrace(file, pos, module),
    do: {module, :__MODULE__, 0, location(file, pos)}

  defp location(file, position) do
    [{:file, String.to_charlist(Path.relative_to_cwd(file))} | position]
  end

  ## Cache

  defp cache_module({checker, table}, module) do
    if lock(checker, module) do
      object_code = :code.get_object_code(module)

      mode =
        with {^module, binary, _filename} <- object_code,
             {:ok, {^module, [{~c"ExCk", chunk}]}} <- :beam_lib.chunks(binary, [~c"ExCk"]),
             {@elixir_checker_version, contents} <- :erlang.binary_to_term(chunk) do
          # The chunk has more information, so that's our preference
          cache_chunk(table, module, contents)
        else
          _ ->
            # Otherwise, if the module is loaded, use its info
            case :erlang.module_loaded(module) do
              true ->
                {mode, exports} = info_exports(module)
                deprecated = info_deprecated(module)
                cache_info(table, module, exports, deprecated, %{})
                mode

              false ->
                # Or load exports from chunk
                with {^module, binary, _filename} <- object_code,
                     {:ok, {^module, [exports: exports]}} <- :beam_lib.chunks(binary, [:exports]) do
                  cache_info(table, module, exports, %{}, %{})
                  :erlang
                else
                  _ -> :not_found
                end
            end
        end

      :ets.insert(table, {module, mode})
      unlock(checker, module, mode)
    end
  end

  defp info_exports(module) do
    try do
      module.__info__(:functions)
    rescue
      _ -> {:erlang, module.module_info(:exports)}
    else
      functions ->
        {elixir_mode(module.module_info(:attributes)), behaviour_exports(module) ++ functions}
    end
  end

  defp info_deprecated(module) do
    Map.new(module.__info__(:deprecated))
  rescue
    _ -> %{}
  end

  defp elixir_mode(attributes) do
    if Keyword.has_key?(attributes, :__protocol__), do: :protocol, else: :elixir
  end

  defp cache_from_module_map(table, map, signatures) do
    exports =
      behaviour_exports(map) ++
        for({function, :def, _meta, _clauses} <- map.definitions, do: function)

    cache_info(table, map.module, exports, Map.new(map.deprecated), signatures)
    {elixir_mode(map.attributes), module_map_to_module_tuple(map)}
  end

  defp cache_info(table, module, exports, deprecated, sigs) do
    Enum.each(exports, fn fa ->
      reason = Map.get(deprecated, fa)
      :ets.insert(table, {{module, fa}, reason, Map.get(sigs, fa, :none)})
    end)
  end

  defp cache_chunk(table, module, contents) do
    Enum.each(contents.exports, fn {{fun, arity}, info} ->
      sig =
        case info do
          %{sig: {key, _, _} = sig} when key in [:infer, :strong] -> sig
          _ -> :none
        end

      :ets.insert(
        table,
        {{module, {fun, arity}}, Map.get(info, :deprecated), sig}
      )
    end)

    Map.get(contents, :mode, :elixir)
  end

  defp behaviour_exports(%{defines_behaviour: true}), do: [{:behaviour_info, 1}]
  defp behaviour_exports(%{defines_behaviour: false}), do: []

  defp behaviour_exports(module) when is_atom(module) do
    if function_exported?(module, :behaviour_info, 1) do
      [{:behaviour_info, 1}]
    else
      []
    end
  end

  defp lock(server, module) do
    :gen_server.call(server, {:lock, module}, :infinity)
  end

  defp unlock(server, module, mode) do
    :gen_server.call(server, {:unlock, module, mode}, :infinity)
  end

  defp register_cache_and_checker(server, mode, module, pid, ref) do
    :gen_server.cast(server, {:register_cache_and_checker, mode, module, pid, ref})
  end

  defp register_cache(server, module, pid, ref) do
    :gen_server.cast(server, {:register_cache, module, pid, ref})
  end

  ## Server callbacks

  def init(options) do
    table = :ets.new(__MODULE__, [:set, :public, {:read_concurrency, true}])
    # Mark the modules to infer from before replying, so that
    # fetch_export/5 does not find them missing.
    case :elixir_config.get(:infer_signatures) do
      false ->
        false

      applications ->
        for application <- applications do
          case :application.get_key(application, :modules) do
            {:ok, modules} ->
              :ets.insert(table, Enum.map(modules, &{&1, :uncached}))

            :undefined ->
              IO.warn(
                "cannot infer signatures from #{inspect(application)} because it is not loaded",
                []
              )
          end
        end
    end

    :proc_lib.init_ack({:ok, {self(), table}})

    schedulers =
      Keyword.get_lazy(options, :max_concurrency, fn ->
        max(:erlang.system_info(:schedulers_online), 2)
      end)

    threshold = Keyword.get(options, :long_verification_threshold, 10) * 1000

    callback =
      case Keyword.get(options, :each_long_verification, fn _module, _pid -> :ok end) do
        fun when is_function(fun, 1) -> fn module, _pid -> fun.(module) end
        fun when is_function(fun, 2) -> fun
      end

    state = %{
      waiting: %{},
      caches: [],
      checkers: [],
      spawned: %{},
      schedulers: schedulers,
      threshold: threshold,
      callback: callback,
      profile: Keyword.get(options, :profile),
      protocols: [],
      table: table
    }

    :gen_server.enter_loop(__MODULE__, [], state)
  end

  def handle_call(:start, _from, %{caches: caches, protocols: protocols, table: table} = state) do
    :ets.insert(table, Enum.map(protocols, &{&1, :uncached}))
    {:reply, length(caches), run_caches(%{state | protocols: []})}
  end

  def handle_call({:lock, module}, from, %{waiting: waiting} = state) do
    case waiting do
      %{^module => from_list} ->
        waiting = Map.put(state.waiting, module, [from | from_list])
        {:noreply, %{state | waiting: waiting}}

      %{} ->
        waiting = Map.put(state.waiting, module, [])
        {:reply, true, %{state | waiting: waiting}}
    end
  end

  def handle_call({:unlock, module, mode}, _from, state) do
    %{waiting: waiting, protocols: protocols} = state
    from_list = Map.fetch!(waiting, module)
    Enum.each(from_list, &:gen_server.reply(&1, false))

    waiting = Map.delete(waiting, module)
    protocols = if mode == :protocol, do: [module | protocols], else: protocols
    {:reply, :ok, %{state | waiting: waiting, protocols: protocols}}
  end

  def handle_info({__MODULE__, :timeout, module, pid}, state) do
    state.callback.(module, pid)
    {:noreply, state}
  end

  def handle_info({__MODULE__, :cached, module, pid, ref}, state) do
    {_nil, spawned} = Map.pop(state.spawned, ref)

    state =
      if pid do
        %{state | spawned: spawned, checkers: [{module, pid, ref} | state.checkers]}
      else
        %{state | spawned: spawned}
      end

    {:noreply, run_caches(state)}
  end

  def handle_info({__MODULE__, :checked, ref}, state) do
    {timer, spawned} = Map.pop(state.spawned, ref)
    timer && Process.cancel_timer(timer)
    {:noreply, run_checkers(%{state | spawned: spawned})}
  end

  def handle_info({__MODULE__, :stop}, state) do
    {:stop, :normal, state}
  end

  def handle_cast({:register_cache, module, pid, ref}, %{caches: caches} = state) do
    {:noreply, %{state | caches: [{module, pid, ref} | caches]}}
  end

  def handle_cast(
        {:register_cache_and_checker, mode, module, pid, ref},
        %{caches: caches, checkers: checkers} = state
      ) do
    {:noreply,
     %{state | caches: [{module, mode} | caches], checkers: [{module, pid, ref} | checkers]}}
  end

  defp run_caches(%{caches: [], spawned: spawned} = state) do
    if spawned == %{}, do: run_checkers(state), else: state
  end

  defp run_caches(%{spawned: spawned, schedulers: schedulers} = state)
       when map_size(spawned) >= schedulers do
    state
  end

  defp run_caches(%{caches: [cache | caches]} = state) do
    case cache do
      {_module, pid, ref} ->
        send(pid, {ref, :cache})
        spawned = Map.put(state.spawned, ref, nil)
        run_caches(%{state | caches: caches, spawned: spawned})

      {module, mode} ->
        :ets.insert(state.table, {module, mode})
        run_caches(%{state | caches: caches})
    end
  end

  defp run_checkers(%{checkers: []} = state) do
    state
  end

  defp run_checkers(%{spawned: spawned, schedulers: schedulers} = state)
       when map_size(spawned) >= schedulers do
    state
  end

  defp run_checkers(%{checkers: [{module, pid, ref} | checkers]} = state) do
    send(pid, {ref, :check, state.profile})
    timer = :erlang.send_after(state.threshold, self(), {__MODULE__, :timeout, module, pid})
    spawned = Map.put(state.spawned, ref, timer)
    run_checkers(%{state | checkers: checkers, spawned: spawned})
  end

  defp profile(module, :time, fun) do
    {time, result} = :timer.tc(fun)

    IO.puts(
      :stderr,
      "[profile] Type checked #{inspect(module)} in #{div(time, 1000)}ms"
    )

    result
  end

  defp profile(_module, _profile, fun) do
    fun.()
  end
end
