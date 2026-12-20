# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

Code.require_file("../../test_helper.exs", __DIR__)

defmodule Mix.Tasks.Compile.ErlangTest do
  use MixTest.Case
  import ExUnit.CaptureIO

  defmacro position(line, column), do: {line, column}

  @compile {:no_warn_undefined, [:custom, :transformed, :macro, :header, :other_header]}

  setup config do
    erlc_options = Map.get(config, :erlc_options, [])
    Mix.ProjectStack.post_config(erlc_options: erlc_options)
    Mix.Project.push(MixTest.Case.Sample)
    :ok
  end

  @tag erlc_options: [{:d, ~c"foo", ~c"bar"}]
  test "raises on invalid erlc_options" do
    in_fixture("compile_erlang", fn ->
      assert_raise Mix.Error, ~r/Compiling Erlang file ".*" failed/, fn ->
        capture_io(fn ->
          Mix.Tasks.Compile.Erlang.run([])
        end)
      end
    end)
  end

  test "compiles and cleans src/b.erl, src/c.erl, and src/z.erl" do
    in_fixture("compile_erlang", fn ->
      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/c.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/z.erl"]}

      assert File.regular?("_build/dev/lib/sample/ebin/b.beam")
      assert File.regular?("_build/dev/lib/sample/ebin/c.beam")
      assert File.regular?("_build/dev/lib/sample/ebin/z.beam")

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:noop, []}
      refute_received {:mix_shell, :info, ["Compiled src/b.erl"]}

      assert Mix.Tasks.Compile.Erlang.run(["--force", "--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/c.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/z.erl"]}

      assert Mix.Tasks.Compile.Erlang.clean()
      refute File.regular?("_build/dev/lib/sample/ebin/b.beam")
      refute File.regular?("_build/dev/lib/sample/ebin/c.beam")
      refute File.regular?("_build/dev/lib/sample/ebin/z.beam")
    end)
  end

  test "removes old artifact files" do
    in_fixture("compile_erlang", fn ->
      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      assert File.regular?("_build/dev/lib/sample/ebin/b.beam")

      File.rm!("src/b.erl")
      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      refute File.regular?("_build/dev/lib/sample/ebin/b.beam")

      # Removing all files also removes their artifacts
      File.rm!("src/c.erl")
      File.rm!("src/z.erl")
      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      refute File.regular?("_build/dev/lib/sample/ebin/c.beam")
      refute File.regular?("_build/dev/lib/sample/ebin/z.beam")
      assert Mix.Tasks.Compile.Erlang.run([]) == {:noop, []}
    end)
  end

  test "compilation purges the module" do
    in_fixture("compile_erlang", fn ->
      # Create the first version of the module.
      defmodule :purge_test do
        def version, do: :v1
      end

      assert :v1 == :purge_test.version()

      # Create the second version of the module (this time as Erlang source).
      File.write!("src/purge_test.erl", """
      -module(purge_test).
      -export([version/0]).
      version() -> v2.
      """)

      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}

      # If the module was not purged on recompilation, this would fail.
      assert :v2 == :purge_test.version()
    end)
  end

  test "continues even if one file fails to compile" do
    in_fixture("compile_erlang", fn ->
      file = Path.absname("src/zzz.erl")
      source = deterministic_source(file)

      File.write!(file, """
      -module(zzz).
      def zzz(), do: b
      """)

      capture_io(fn ->
        assert {:error, [diagnostic]} = Mix.Tasks.Compile.Erlang.run([])

        assert %Mix.Task.Compiler.Diagnostic{
                 compiler_name: "erl_parse",
                 file: ^source,
                 source: ^source,
                 message: "syntax error before: zzz",
                 position: position(2, 5),
                 severity: :error
               } = diagnostic
      end)

      assert File.regular?("_build/dev/lib/sample/ebin/b.beam")
      assert File.regular?("_build/dev/lib/sample/ebin/c.beam")
    end)
  end

  test "saves warnings between builds" do
    in_fixture("compile_erlang", fn ->
      file = Path.absname("src/has_warning.erl")
      source = deterministic_source(file)

      File.write!(file, """
      -module(has_warning).
      my_fn() -> ok.
      """)

      capture_io(fn ->
        assert {:ok, [diagnostic]} = Mix.Tasks.Compile.Erlang.run([])

        assert %Mix.Task.Compiler.Diagnostic{
                 file: ^source,
                 source: ^source,
                 compiler_name: "erl_lint",
                 message: "function my_fn/0 is unused",
                 position: position(2, 1),
                 severity: :warning
               } = diagnostic

        capture_io(:stderr, fn ->
          # Should return warning without recompiling file
          assert {:noop, [^diagnostic]} = Mix.Tasks.Compile.Erlang.run(["--verbose"])
          refute_received {:mix_shell, :info, ["Compiled src/has_warning.erl"]}

          assert [^diagnostic] = Mix.Tasks.Compile.Erlang.diagnostics()
          assert [^diagnostic] = Mix.Task.Compiler.diagnostics()

          # Should not return warning after changing file
          File.write!(file, """
          -module(has_warning).
          -export([my_fn/0]).
          my_fn() -> ok.
          """)

          ensure_touched(file)
          assert {:ok, []} = Mix.Tasks.Compile.Erlang.run([])
        end)
      end)
    end)
  end

  test "prints warnings from stale files with --all-warnings" do
    in_fixture("compile_erlang", fn ->
      file = Path.absname("src/has_warning.erl")

      File.write!(file, """
      -module(has_warning).
      my_fn() -> ok.
      """)

      capture_io(fn -> Mix.Tasks.Compile.Erlang.run([]) end)

      assert capture_io(:stderr, fn ->
               assert {:noop, _} = Mix.Tasks.Compile.Erlang.run([])
             end) =~ ~r"has_warning.erl:2:(1:)? warning: function my_fn/0 is unused\n"

      assert capture_io(:stderr, fn ->
               assert {:noop, _} = Mix.Tasks.Compile.Erlang.run([])
             end) =~ ~r"has_warning.erl:2:(1:)? warning: function my_fn/0 is unused\n"

      # Should not print old warnings after fixing
      File.write!(file, """
      -module(has_warning).
      """)

      ensure_touched(file)

      assert capture_io(fn ->
               Mix.Tasks.Compile.Erlang.run(["--all-warnings"])
             end) == ""
    end)
  end

  @tag erlc_options: [{:i, ~c"custom"}]
  test "recompiles files when headers in :i directories change" do
    in_fixture("compile_erlang", fn ->
      File.mkdir_p!("custom")
      File.write!("custom/custom.hrl", "-define(VALUE, 1).\n")

      File.write!("src/custom.erl", """
      -module(custom).
      -export([value/0]).
      -include("custom.hrl").
      value() -> ?VALUE.
      """)

      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      assert :custom.value() == 1

      File.write!("custom/custom.hrl", "-define(VALUE, 2).\n")
      ensure_touched("custom/custom.hrl", "_build/dev/lib/sample/ebin/custom.beam")

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/custom.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert :custom.value() == 2
    end)
  end

  test "recompiles files when headers change" do
    in_fixture("compile_erlang", fn ->
      # src/header.erl uses the header in src, src/other/other_header.erl the one in include
      File.write!("src/header.hrl", "-define(VALUE, 1).\n")
      File.write!("include/header.hrl", "-define(VALUE, include).\n")
      File.mkdir_p!("src/other")

      for {path, module} <- [
            {"src/header.erl", "header"},
            {"src/other/other_header.erl", "other_header"}
          ] do
        File.write!(path, """
        -module(#{module}).
        -export([value/0]).
        -include("header.hrl").
        value() -> ?VALUE.
        """)
      end

      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      assert :header.value() == 1
      assert :other_header.value() == :include

      # Replaced by an older one
      File.write!("src/header.hrl", "-define(VALUE, 22).\n")
      File.touch!("src/header.hrl", {{2010, 1, 1}, {0, 0, 0}})

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/header.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/other/other_header.erl"]}
      assert :header.value() == 22

      # Changed with the same size in the same second as the .beam
      %{mtime: mtime} = File.stat!("_build/dev/lib/sample/ebin/header.beam", time: :posix)
      File.write!("src/header.hrl", "-define(VALUE, 33).\n")
      File.touch!("src/header.hrl", mtime)

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/header.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/other/other_header.erl"]}
      assert :header.value() == 33

      # Removed, so it resolves to the one in include
      File.rm!("src/header.hrl")

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/header.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/other/other_header.erl"]}
      assert :header.value() == :include
      assert Mix.Tasks.Compile.Erlang.run([]) == {:noop, []}

      # Removed, so it no longer resolves
      File.rm!("include/header.hrl")

      capture_io(fn ->
        assert {:error, diagnostics} = Mix.Tasks.Compile.Erlang.run([])
        assert Enum.any?(diagnostics, &(&1.message =~ ~s(can't find include file "header.hrl")))
      end)
    end)
  end

  test "recompiles files when their parse transforms change" do
    in_fixture("compile_erlang", fn ->
      File.write!("include/transform.hrl", "-define(VALUE, 1).\n")

      File.write!("src/transform.erl", """
      -module(transform).
      -export([parse_transform/2]).
      -include("transform.hrl").
      parse_transform(Forms, _) ->
          Forms ++ [{function, 99, value, 0, [{clause, 99, [], [], [{integer, 99, ?VALUE}]}]}].
      """)

      File.write!("src/transformed.erl", """
      -module(transformed).
      -compile({parse_transform, transform}).
      -export([value/0]).
      """)

      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      assert :transformed.value() == 1

      File.write!("src/transform.erl", """
      -module(transform).
      -export([parse_transform/2]).
      -include("transform.hrl").
      parse_transform(Forms, _) ->
          Forms ++ [{function, 99, value, 0, [{clause, 99, [], [], [{integer, 99, ?VALUE + 1}]}]}].
      """)

      ensure_touched("src/transform.erl", "_build/dev/lib/sample/ebin/transform.beam")

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/transform.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/transformed.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert :transformed.value() == 2

      # Changing a header of the parse transform also recompiles
      File.write!("include/transform.hrl", "-define(VALUE, 10).\n")
      File.touch!("include/transform.hrl", {{2010, 1, 1}, {0, 0, 0}})

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/transform.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/transformed.erl"]}
      refute_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert :transformed.value() == 11
    end)
  end

  test "recompiles all files when erlc_options change" do
    in_fixture("compile_erlang", fn ->
      File.write!("src/macro.erl", """
      -module(macro).
      -export([value/0]).
      -ifdef(VALUE).
      value() -> ?VALUE.
      -else.
      value() -> undefined.
      -endif.
      """)

      assert Mix.Tasks.Compile.Erlang.run([]) == {:ok, []}
      assert :macro.value() == :undefined

      Mix.Project.pop()
      Mix.ProjectStack.post_config(erlc_options: [{:d, :VALUE, 1}])
      Mix.Project.push(MixTest.Case.Sample)

      assert Mix.Tasks.Compile.Erlang.run(["--verbose"]) == {:ok, []}
      assert_received {:mix_shell, :info, ["Compiled src/macro.erl"]}
      assert_received {:mix_shell, :info, ["Compiled src/b.erl"]}
      assert :macro.value() == 1

      assert Mix.Tasks.Compile.Erlang.run([]) == {:noop, []}
    end)
  end

  @tag erlc_options: [{:warnings_as_errors, true}]
  test "adds :debug_info to erlc_options by default" do
    in_fixture("compile_erlang", fn ->
      Mix.Tasks.Compile.Erlang.run([])
      binary = File.read!("_build/dev/lib/sample/ebin/b.beam")

      {:ok, {_, [debug_info: {:debug_info_v1, _, {debug_info, _}}]}} =
        :beam_lib.chunks(binary, [:debug_info])

      assert debug_info != :none
    end)
  end

  if :deterministic in :compile.env_compiler_options() do
    defp deterministic_source(file), do: Path.basename(file)
  else
    defp deterministic_source(file), do: file
  end
end
