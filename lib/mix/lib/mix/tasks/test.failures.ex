# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team

defmodule Mix.Tasks.Test.Failures do
  use Mix.Task

  @compile {:no_warn_undefined, ExUnit.FailuresManifest}
  @shortdoc "Lists recorded test failures"
  @recursive true

  @moduledoc """
  Lists tests that failed the last time they ran, along with their file paths.

  This task reads the failure manifest without loading or running any tests.
  Use `mix test --failed` to rerun the recorded failures.
  """

  @impl true
  def run(_) do
    _ = Mix.Project.get!()

    shell = Mix.shell()
    shell.print_app()

    manifest_path = Mix.Tasks.Test.get_manifest_path([])

    case ExUnit.FailuresManifest.read(manifest_path) do
      failures when map_size(failures) == 0 ->
        if ExUnit.FailuresManifest.info(manifest_path) == :all do
          shell.info("The test suite could not be loaded. Run mix test to see the error.")
        else
          shell.info("No test failures recorded")
        end

      failures ->
        root =
          if parent = Mix.Project.parent_umbrella_project_file(),
            do: Path.dirname(parent),
            else: File.cwd!()

        failures
        |> Enum.map(fn {{module, name}, file} ->
          "#{Path.relative_to(file, root)} - #{name} (#{inspect(module)})"
        end)
        |> Enum.sort()
        |> Enum.each(&shell.info/1)
    end
  end
end
