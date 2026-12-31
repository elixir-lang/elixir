<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2021 The Elixir Team
  SPDX-FileCopyrightText: 2012 Plataformatec
-->

# Changelog for Elixir v1.22

## v1.22.0-dev

### 1. Enhancements

#### Elixir

  * [Access] Allow `Access.get_and_update/3` callbacks to return `:skip`, which returns the current value and leaves the container unchanged. This is supported by `Map.get_and_update/3`, `Map.get_and_update!/3`, `Keyword.get_and_update/3`, `Keyword.get_and_update!/3`, and all accessors in the `Access` module
  * [Enum] Add `Enum.usort/1` and `Enum.usort/2`
  * [Kernel] Warn when `@impl` callbacks are implemented with the wrong definition kind, such as `defmacro` for a `@callback`
  * [Protocol] Warn on modules named after built-in types inside a protocol namespace that are not implementations of the protocol, such as `MyProtocol.Float`
  * [Record] Warn on duplicate keys in record macros

#### Mix

  * [mix deps] Support Gleam dependencies (requires Gleam v1.19+)

### 2. Bug fixes

#### Potential breaking changes

The following bug fixes may break applications relying on the broken behaviour:

  * [Kernel] `pop_in/1` and `pop_in/2` only pop the last entry in the path. Custom `Access` implementations and accessor functions must handle `:skip`, which is returned when the path goes through a `nil` value
  * [Kernel] Preserve the previous selection when `import` is given `:except`, instead of adding entries that were not previously imported
  * [Kernel] Always reset the previous selection when `import` is given `:only`, including `only: :functions`, `only: :macros`, and `only: :sigils` combined with `:except`
  * [mix xref graph] Distinguish files with the same path in different umbrella applications. Graph output and file options now use paths relative to the current directory

#### Elixir

  * [Code] Honor the `:indentation` option in the columns of heredocs in `Code.string_to_quoted/2`
  * [Code] Return an error from `Code.ensure_compiled/1` and `Code.ensure_compiled!/1` when the module fails to load during compilation, such as on a failing `@on_load`
  * [Code.Fragment] Handle multi-letter sigils in `Code.Fragment.cursor_context/2` and `Code.Fragment.surround_context/3`
  * [Exception] Accept charlist reasons from Erlang error formatters and preserve general Erlang error details alongside argument errors
  * [Kernel] Evaluate `for` options, such as `:into` and `:reduce`, before generators, so variables bound in options are not visible to generators
  * [Kernel] Fail guards using `in` and `not in` with invalid ranges, also when negated or combined with `or`
  * [Kernel] Preserve `error_info` when rescuing Erlang errors
  * [Module] Expand struct macros in match context when building documentation signatures
  * [OptionParser] Keep trailing empty quoted arguments in `OptionParser.split/1`
  * [Regex] Fix `Regex.split/3` edge cases with `:parts`, empty input, and empty matches
  * [Task] Do not lose replies that arrive after the task is down in `Task.async_stream/3`
  * [Task] Do not hang `Task.Supervisor.async_stream/4` when a task ends as `:max_children` is reached
  * [Task] Always halt the input and stop the stream monitor when `Task.async_stream/3` terminates, including on timeouts

#### ExUnit

  * [ExUnit.Assertions] Preserve the evaluation order of certain expressions in `assert/1` and `refute/1`

#### IEx

  * [IEx.Helpers] Handle module load failures in `break!/4` and other breakpoint helpers, instead of crashing and losing existing breakpoints

#### Logger

  * [Logger.Formatter] Print `false` metadata values for listed keys

#### Mix

  * [Mix] Declare `eex` as a runtime dependency of Mix, so it is no longer pruned from the code path and is included in releases that include `mix`
  * [mix compile.app] Regenerate the `.app` file when `mix.exs` is restored with an older timestamp
  * [mix compile.erlang] Track Erlang sources and headers by size and digest, so changes are detected even when their timestamps are older than the build
  * [mix compile.erlang] Track headers found through `{:i, dir}`, parse transforms, and compiler options when compiling Erlang sources
  * [mix deps.update] Unlock children of Git and path dependencies for consistency with Hex dependencies
  * [mix test] Track project and configuration files in `--stale`, even when restored with older timestamps
  * [mix test] Track external resources by size and digest in `--stale`, including when they are deleted

### 3. Hard deprecations

#### Elixir

  * [Kernel] Passing an enumerable other than a keyword list or a non-struct map as fields to `struct/2` and `struct!/2` is deprecated
  * [Macro] `Macro.struct!/2` is deprecated in favor of `Macro.struct_info!/2`
  * [Protocol] Defining `__deriving__/3` in the `Any` implementation of a protocol is deprecated in favor of defining the `__deriving__/2` macro in the protocol itself
  * [Regex] `Regex.recompile/1` and `Regex.recompile!/1` are deprecated as they have no effect
  * [Regex] `Regex.version/0` is deprecated in favor of `:re.version/0`

## v1.21

The CHANGELOG for v1.21 releases can be found [in the v1.21 branch](https://github.com/elixir-lang/elixir/blob/v1.21/CHANGELOG.md).
