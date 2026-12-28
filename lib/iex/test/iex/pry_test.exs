# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

Code.require_file("../test_helper.exs", __DIR__)

defmodule IEx.PryTest do
  use ExUnit.Case

  setup do
    on_exit(fn -> IEx.Pry.remove_breaks() end)
  end

  describe "whereami" do
    test "shows lines with radius" do
      Application.put_env(:elixir, :ansi_enabled, true)

      {:ok, contents} = IEx.Pry.whereami(__ENV__.file, 7, 2)

      assert IO.iodata_to_binary(contents) == """
                 5: Code.require_file("../test_helper.exs", __DIR__)
                 6:\s
             \e[1m    7: defmodule IEx.PryTest do
             \e[22m    8:   use ExUnit.Case
                 9:\s
             """

      {:ok, contents} = IEx.Pry.whereami(__ENV__.file, 7, 1)

      assert IO.iodata_to_binary(contents) == """
                 6:\s
             \e[1m    7: defmodule IEx.PryTest do
             \e[22m    8:   use ExUnit.Case
             """
    after
      Application.delete_env(:elixir, :ansi_enabled)
    end

    test "returns error for unknown files" do
      assert IEx.Pry.whereami("unknown", 3, 2) == :error
    end

    test "returns error for out of range lines" do
      assert IEx.Pry.whereami(__ENV__.file, 1000, 2) == :error
    end
  end

  describe "break" do
    test "sets up a breakpoint on the given module" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert instrumented?(PryExampleModule)
      assert [_] = IEx.Pry.breaks()
    end

    test "sets up multiple breakpoints in the same module" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert instrumented?(PryExampleModule)
      assert IEx.Pry.break(PryExampleModule, :one, 1) == {:ok, 2}
      assert instrumented?(PryExampleModule)
      assert [_, _] = IEx.Pry.breaks()
    end

    test "reinstruments if module has been reloaded" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert instrumented?(PryExampleModule)
      deinstrument!(PryExampleModule)
      refute instrumented?(PryExampleModule)
      assert IEx.Pry.break(PryExampleModule, :one, 1) == {:ok, 2}
      assert instrumented?(PryExampleModule)
      assert [_, _] = IEx.Pry.breaks()
    end

    test "returns ID when breakpoint is already set" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert [_] = IEx.Pry.breaks()
    end

    test "returns ID even when breakpoint is already set on deinstrument" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      deinstrument!(PryExampleModule)
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert [_] = IEx.Pry.breaks()
    end

    test "errors when setting up a break with no beam" do
      assert IEx.Pry.break(__MODULE__, :setup, 2) == {:error, :no_beam_file}
    end

    test "errors when setting up a break for unknown function" do
      assert IEx.Pry.break(PryExampleModule, :unknown, 2) == {:error, :unknown_function_arity}
    end

    test "errors for non-Elixir modules" do
      assert IEx.Pry.break(:maps, :unknown, 2) == {:error, :non_elixir_module}
    end
  end

  describe "breaks" do
    test "returns all breaks" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 1}]

      assert IEx.Pry.break(PryExampleModule, :two, 2, 10) == {:ok, 1}
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 10}]

      assert IEx.Pry.break(PryExampleModule, :one, 1, 1) == {:ok, 2}

      assert IEx.Pry.breaks() == [
               {1, PryExampleModule, {:two, 2}, 10},
               {2, PryExampleModule, {:one, 1}, 1}
             ]
    end

    test "sets negative break to 0" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      :ets.insert(IEx.Pry, {1, PryExampleModule, {:two, 2}, {[], true}, -1})
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 0}]
    end

    test "do not return break points for deinstrumented modules" do
      assert IEx.Pry.break(PryExampleModule, :one, 1) == {:ok, 1}
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:one, 1}, 1}]
      deinstrument!(PryExampleModule)
      assert IEx.Pry.breaks() == []
    end
  end

  describe "reset_break" do
    test "resets break for given ID" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.reset_break(1) == :ok
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 0}]
    end

    test "resets break for given mfa" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.reset_break(PryExampleModule, :two, 2) == :ok
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 0}]
    end

    test "returns not_found if module is deinstrumented" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      deinstrument!(PryExampleModule)
      assert IEx.Pry.reset_break(PryExampleModule, :two, 2) == :not_found
      assert IEx.Pry.breaks() == []
    end

    test "returns not_found if mfa has no break" do
      assert IEx.Pry.reset_break(PryExampleModule, :two, 2) == :not_found
    end

    test "returns not_found if ID is deinstrumented" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      deinstrument!(PryExampleModule)
      assert IEx.Pry.reset_break(1) == :not_found
      assert IEx.Pry.breaks() == []
    end

    test "returns not_found if ID has no break" do
      assert IEx.Pry.reset_break(1) == :not_found
    end
  end

  describe "remove_breaks" do
    test "removes all breaks" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.remove_breaks() == :ok
      assert IEx.Pry.breaks() == []
    end

    test "removes all breaks even if module is deinstrumented" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      deinstrument!(PryExampleModule)
      assert IEx.Pry.remove_breaks() == :ok
      assert IEx.Pry.breaks() == []
    end

    test "remove breaks in a given module" do
      assert IEx.Pry.remove_breaks(PryExampleStruct) == :ok
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      assert IEx.Pry.break(PryExampleStruct, :__struct__, 1) == {:ok, 2}
      assert IEx.Pry.remove_breaks(PryExampleStruct) == :ok
      assert IEx.Pry.breaks() == [{1, PryExampleModule, {:two, 2}, 1}]
    end

    test "remove breaks in a given module even if deinstrumented" do
      assert IEx.Pry.break(PryExampleModule, :two, 2) == {:ok, 1}
      deinstrument!(PryExampleModule)
      assert IEx.Pry.breaks() == []
    end
  end

  describe "modules that fail to load" do
    setup do
      dir = Path.join(System.tmp_dir!(), "iex-pry-#{System.unique_integer([:positive])}")
      File.mkdir_p!(dir)
      file = Path.join(dir, "pry_on_load.ex")

      File.write!(file, """
      defmodule PryOnLoad do
        @on_load :init
        def init, do: :persistent_term.get(PryOnLoad, :ok)
        def one(x), do: x
        def two(x), do: x
      end
      """)

      {:ok, [PryOnLoad], _} =
        Kernel.ParallelCompiler.compile_to_path([file], dir, return_diagnostics: true)

      {:module, PryOnLoad} = Code.ensure_loaded(PryOnLoad)

      on_exit(fn ->
        :persistent_term.erase(PryOnLoad)
        IEx.Pry.remove_breaks()
        :code.purge(PryOnLoad)
        :code.delete(PryOnLoad)
        Code.delete_path(dir)
        File.rm_rf!(dir)
      end)
    end

    test "return an error on break and keep existing breakpoints" do
      assert {:ok, struct_id} = IEx.Pry.break(PryExampleStruct, :__struct__, 0)
      assert {:ok, one_id} = IEx.Pry.break(PryOnLoad, :one, 1, 3)
      breaks = IEx.Pry.breaks()

      assert [
               {^struct_id, PryExampleStruct, {:__struct__, 0}, 1},
               {^one_id, PryOnLoad, {:one, 1}, 3}
             ] = breaks

      :persistent_term.put(PryOnLoad, :error)

      # New breakpoint
      assert IEx.Pry.break(PryOnLoad, :two, 1) == {:error, {:load_failed, :on_load_failure}}
      assert IEx.Pry.breaks() == breaks

      # Existing breakpoint
      assert IEx.Pry.break(PryOnLoad, :one, 1, 5) == {:error, {:load_failed, :on_load_failure}}
      assert IEx.Pry.breaks() == breaks

      assert_raise RuntimeError,
                   "could not set breakpoint, could not load module PryOnLoad " <>
                     "with breakpoints due to reason :on_load_failure",
                   fn -> IEx.Pry.break!(PryOnLoad, :two, 1) end
    end

    test "return an error on remove_breaks/1" do
      assert {:ok, struct_id} = IEx.Pry.break(PryExampleStruct, :__struct__, 0)
      assert {:ok, on_load_id} = IEx.Pry.break(PryOnLoad, :one, 1)
      :persistent_term.put(PryOnLoad, :error)

      assert IEx.Pry.remove_breaks(PryOnLoad) == {:error, {:load_failed, :on_load_failure}}

      # The module is still instrumented, so we keep its breakpoints without stops
      assert instrumented?(PryOnLoad)
      assert PryOnLoad.one(:ok) == :ok

      assert IEx.Pry.breaks() == [
               {struct_id, PryExampleStruct, {:__struct__, 0}, 1},
               {on_load_id, PryOnLoad, {:one, 1}, 0}
             ]

      :persistent_term.put(PryOnLoad, :ok)
      assert IEx.Pry.remove_breaks(PryOnLoad) == :ok
      refute instrumented?(PryOnLoad)
      assert [{^struct_id, _, _, _}] = IEx.Pry.breaks()
    end

    test "do not stop remove_breaks/0 from removing other breakpoints" do
      assert {:ok, id} = IEx.Pry.break(PryOnLoad, :one, 1)
      assert {:ok, _} = IEx.Pry.break(PryExampleStruct, :__struct__, 0)
      :persistent_term.put(PryOnLoad, :error)

      assert IEx.Pry.remove_breaks() == :ok
      refute instrumented?(PryExampleStruct)
      assert PryOnLoad.one(:ok) == :ok
      assert IEx.Pry.breaks() == [{id, PryOnLoad, {:one, 1}, 0}]

      # New breakpoints do not reuse the ID of the ones we kept
      assert {:ok, new_id} = IEx.Pry.break(PryExampleStruct, :__struct__, 0)
      assert new_id != id
    end
  end

  describe "annotate_quoted" do
    def annotate_quoted(block, condition \\ true) do
      {:__block__, meta, [{:=, _, [{:env, _, _}, _]} | tail]} =
        block
        |> Code.string_to_quoted!()
        |> IEx.Pry.annotate_quoted(condition, %{__ENV__ | line: 1})

      Macro.to_string({:__block__, meta, tail})
    end

    test "one expression, one line" do
      assert annotate_quoted("""
             x = 123
             y = 456
             x + y
             """) == """
             next? = true
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 1})
             x = 123
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 2})
             y = 456
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 3})
             x + y\
             """
    end

    test "one expression, multiple lines" do
      assert annotate_quoted("""
             (x = 123) &&
              (y = 456)
             x + y
             """) == """
             next? = true
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 1})
             (x = 123) && (y = 456)
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 3})
             x + y\
             """
    end

    test "one line, multiple expressions" do
      assert annotate_quoted("""
             x = 123; y = 456
             x + y
             """) == """
             next? = true
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 1})
             x = 123
             y = 456
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 2})
             x + y\
             """
    end

    test "multiple line, multiple expressions" do
      assert annotate_quoted("""
             x = 123; y =
              456
             x + y
             """) == """
             next? = true
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 1})
             x = 123
             y = 456
             next? = IEx.Pry.__next__(next?, binding(), %{env | line: 3})
             x + y\
             """
    end
  end

  defp instrumented?(module) do
    module.module_info(:attributes)[:iex_pry] == [true]
  end

  defp deinstrument!(module) do
    beam = :code.which(module)
    :code.purge(module)
    {:module, _} = :code.load_binary(module, beam, File.read!(beam))
    :ok
  end
end
