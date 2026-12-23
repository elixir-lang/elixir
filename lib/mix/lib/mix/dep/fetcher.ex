# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

# Module responsible for fetching (getting/updating)
# dependencies from their sources.
#
# The new_lock and old_lock mechanism exists to signal
# externally which dependencies need to be updated and
# which ones do not.
defmodule Mix.Dep.Fetcher do
  @moduledoc false

  import Mix.Dep, only: [format_dep: 1, check_lock: 1, available?: 1]

  @doc """
  Fetches all dependencies.
  """
  def all(old_lock, new_lock, opts) do
    result = Mix.Dep.Converger.converge([], new_lock, opts, &do_fetch/3)
    {apps, _deps} = do_finalize(result, old_lock, opts)
    apps
  end

  @doc """
  Fetches the dependencies with the given names and their children recursively.
  """
  def by_name(given, lock, opts) do
    names = to_app_names(given)
    {old_lock, new_lock} = Map.split(lock, names)
    fetcher = fetch_by_name(names, new_lock)

    {all_deps, {apps, _unlocked}, new_lock} =
      Mix.Dep.Converger.converge({[], MapSet.new()}, new_lock, opts, fetcher)

    {apps, deps} = do_finalize({all_deps, apps, new_lock}, old_lock, opts)

    # Check if all given dependencies are loaded or fail
    _ = Mix.Dep.filter_by_name(names, deps, opts)
    apps
  end

  defp fetch_by_name(names, lock) do
    # We track the destination of all unlocked dependencies,
    # so we can also unlock the dependencies declared by them
    fn %Mix.Dep{app: app, from: from, opts: opts} = dep, {acc, unlocked}, new_lock ->
      cond do
        # The dependency is in given names or it is a child of one,
        # so we unlock it and fetch it
        app in names or MapSet.member?(unlocked, Path.dirname(from)) ->
          dep = put_in(dep.opts[:lock], nil)
          {dep, acc, new_lock} = do_fetch(dep, acc, new_lock)
          {dep, {acc, MapSet.put(unlocked, opts[:dest])}, new_lock}

        # The lock has been changed for dependency by remote converger or it is new
        lock[app] != new_lock[app] or is_nil(lock[app]) ->
          {dep, acc, new_lock} = do_fetch(dep, acc, new_lock)
          {dep, {acc, unlocked}, new_lock}

        true ->
          {dep, {acc, unlocked}, new_lock}
      end
    end
  end

  defp do_fetch(dep, acc, lock) do
    %Mix.Dep{app: app, scm: scm, opts: opts} = dep = check_lock(dep)

    cond do
      # Dependencies that cannot be fetched are always compiled afterwards
      not scm.fetchable?() ->
        if not scm.checked_out?(opts) do
          Mix.shell().error("warning: missing dependency #{format_dep(dep)}")
        end

        {dep, [app | acc], lock}

      # If the dependency is not available or we have a lock mismatch
      out_of_date?(dep) ->
        # Mark the dependency as fetched upfront, in case updating fails,
        # gets interrupted, or corrupted.
        mark_as_fetched([dep])

        new =
          if scm.checked_out?(opts) do
            Mix.shell().info("* Updating #{format_dep(dep)}")
            scm.update(opts)
          else
            Mix.shell().info("* Getting #{format_dep(dep)}")
            scm.checkout(opts)
          end

        if new do
          dep = put_in(dep.opts[:lock], new)
          {dep, [app | acc], Map.put(lock, app, new)}
        else
          {dep, acc, lock}
        end

      # The dependency is ok or has some other error
      true ->
        {dep, acc, lock}
    end
  end

  defp out_of_date?(%Mix.Dep{status: {:lockmismatch, _}}), do: true
  defp out_of_date?(%Mix.Dep{status: :lockoutdated}), do: true
  defp out_of_date?(%Mix.Dep{status: :nolock}), do: true
  defp out_of_date?(%Mix.Dep{status: {:unavailable, _}}), do: true
  defp out_of_date?(%Mix.Dep{}), do: false

  defp do_finalize({all_deps, apps, new_lock}, old_lock, opts) do
    # Let's get the loaded versions of deps
    deps = Mix.Dep.filter_by_name(apps, all_deps, opts)

    # Note we only retrieve the parent dependencies of the updated
    # deps if all dependencies are available. This is because if a
    # dependency is missing, it could directly affect one of the
    # dependencies we are trying to compile, causing the whole thing
    # to fail.
    parent_deps =
      if Enum.all?(all_deps, &available?/1) do
        with_depending(deps, all_deps)
      else
        []
      end

    # Mark parents as fetched before we write the lock file.
    mark_as_fetched(parent_deps)

    # Merge the new lock on top of the old to guarantee we don't
    # leave out things that could not be fetched and save it.
    lock = Map.merge(old_lock, new_lock)
    Mix.Dep.Lock.write(lock, opts)

    # See if any of the deps diverged and abort.
    show_diverged!(Enum.filter(all_deps, &Mix.Dep.diverged?/1))

    {apps, all_deps}
  end

  defp mark_as_fetched(deps) do
    build_path =
      Mix.Project.build_path()
      |> Path.dirname()

    for %Mix.Dep{app: app, scm: scm} <- deps, scm.fetchable?() do
      build_path
      |> Path.join("*/lib/#{app}/.mix/compile.elixir_scm")
      |> Path.wildcard(match_dot: true)
      |> Enum.each(&File.rm/1)
    end

    :ok
  end

  defp with_depending([], _all_deps), do: []

  defp with_depending(deps, all_deps) do
    do_with_depending(all_deps, deps, MapSet.new(deps, & &1.app))
  end

  defp do_with_depending([], deps, _apps), do: deps

  defp do_with_depending([dep | rest], deps, apps) do
    if not included?(apps, dep) and Enum.any?(dep.deps, &included?(apps, &1)),
      do: do_with_depending(rest, [dep | deps], MapSet.put(apps, dep.app)),
      else: do_with_depending(rest, deps, apps)
  end

  defp included?(apps, dep), do: MapSet.member?(apps, dep.app)

  defp to_app_names(given) do
    Enum.map(given, fn app ->
      if is_binary(app), do: String.to_unsafe_atom(app), else: app
    end)
  end

  defp show_diverged!([]), do: :ok

  defp show_diverged!(deps) do
    shell = Mix.shell()
    shell.error("Dependencies have diverged:")

    Enum.each(deps, fn dep ->
      shell.error("* #{Mix.Dep.format_dep(dep)}")
      shell.error("  #{Mix.Dep.format_status(dep)}")
    end)

    Mix.raise("Can't continue due to errors on dependencies")
  end
end
