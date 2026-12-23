# We disable type inference across modules by setting
# infer_signatures to [] when compiling Elixir for
# deterministic reasons. Now we do one additional pass
# using the locally inferred types to infer all types
# for stdlib itself.
ebin = Path.expand("../ebin", __DIR__)

# Validate we are loading Elixir modules and that they are all in place
[:elixir] = Code.get_compiler_option(:infer_signatures)

[_ | _] =
  modules =
  for module <- Application.spec(:elixir, :modules),
      match?("Elixir." <> _, Atom.to_string(module)) do
    module
  end

# Do a quick sanity check that some modules are defined
true = URI in modules and Version.Requirement in modules

modules_paths = for module <- modules, do: {module, Path.join(ebin, "#{module}.beam")}

{time, _} =
  :timer.tc(fn ->
    {:ok, checker} = Module.ParallelChecker.start_link()

    try do
      Module.ParallelChecker.reinfer(checker, modules_paths)
    after
      Module.ParallelChecker.stop(checker)
    end
  end)

IO.puts(:stderr, ["Type inferred stdlib in ", Integer.to_string(div(time, 1000)), "ms"])

{time, _} =
  :timer.tc(fn ->
    # We start a new one so it uses the new cache
    {:ok, checker} = Module.ParallelChecker.start_link()
    Module.ParallelChecker.verify(checker, modules_paths)
  end)

IO.puts(:stderr, ["Type checked stdlib in ", Integer.to_string(div(time, 1000)), "ms"])
