# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2021 The Elixir Team
# SPDX-FileCopyrightText: 2012 Plataformatec

Code.require_file("../test_helper.exs", __DIR__)

defmodule Code.Formatter.CommentsTest do
  use ExUnit.Case, async: true

  import CodeFormatterHelpers

  @short_length [line_length: 10]

  describe "at the root" do
    test "for empty documents" do
      assert_same "# hello world"
    end

    test "are reformatted" do
      assert_format "#oops", "# oops"
      assert_format "##oops", "## oops"
      assert_same "# ## oops"
    end

    test "recognizes hashbangs" do
      assert_format "#! /usr/bin/env elixir", "#! /usr/bin/env elixir"
      assert_format "#!/usr/bin/env elixir", "#!/usr/bin/env elixir"
      assert_same "#!"
    end

    test "before and after expressions" do
      assert_same """
      # before comment
      :hello
      """

      assert_same """
      :hello
      # after comment
      """

      assert_same """
      # before comment
      :hello
      # after comment
      """

      assert_same """
      :hello

      # before world
      :world
      """

      assert_same """
      def hello do
        :hello

        # before world
        :world
      end
      """

      assert_same """
      :world

      # trailing comment after empty line
      """

      assert_same """
      def hello do
        :world

        # trailing comment after empty line
      end
      """
    end

    test "on expressions" do
      bad = """
      :hello # this is hello
      :world # this is world
      """

      good = """
      # this is hello
      :hello
      # this is world
      :world
      """

      assert_format bad, good

      bad = """
      foo   # this is foo
      ++ bar # this is bar
      ++ baz # this is baz
      """

      good = """
      # this is foo
      foo ++
        # this is bar
        bar ++
        # this is baz
        baz
      """

      assert_format bad, good, @short_length
    end

    test "on expressions after empty lines" do
      bad = """
      :hello

      :world # this is world
      """

      good = """
      :hello

      # this is world
      :world
      """

      assert_format bad, good

      bad = """
      def hello do
        x = 1


        y = 2 # this is y
        x |> foo() # this is foo
        bar(y) # this is bar

        y # this is y again
      end
      """

      good = """
      def hello do
        x = 1

        # this is y
        y = 2
        # this is foo
        x |> foo()
        # this is bar
        bar(y)

        # this is y again
        y
      end
      """

      assert_format bad, good

      bad = """
      :hello
      # before world

      :world # this is world
      """

      good = """
      :hello
      # before world

      # this is world
      :world
      """

      assert_format bad, good
    end

    test "empty comment" do
      assert_same """
      #
      :foo
      """
    end

    test "before and after expressions with newlines" do
      assert_same """
      # before comment
      # second line

      :hello

      # middle comment 1

      #

      # middle comment 2

      :world

      # after comment
      # second line
      """
    end
  end

  describe "modules attributes" do
    test "with comments around" do
      assert_same """
      defmodule Sample do
        # Comment 0
        @moduledoc false
        # Comment 1

        # Comment 2
        @attr1 1
        # Comment 3

        # Comment 4
        @doc "Doc"
        # Comment 5
        @attr2 2
        # Comment 6
        def sample, do: :sample
      end
      """
    end

    test "with comments only after" do
      assert_same """
      @moduledoc false
      # Comment 1

      @attr 1
      """
    end

    test "with end-of-line comments after empty lines" do
      bad = """
      defmodule Sample do
        @attr1 1 # Comment 1
        @attr2 2 # Comment 2

        @attr3 3 # Comment 3
      end
      """

      good = """
      defmodule Sample do
        # Comment 1
        @attr1 1
        # Comment 2
        @attr2 2

        # Comment 3
        @attr3 3
      end
      """

      assert_format bad, good
    end

    test "with too many new lines" do
      bad = """
      defmodule Sample do

        # Comment 0


        @moduledoc false


        # Comment 1


        # Comment 2


        @attr1 1


        # Comment 3


        # Comment 4


        @doc "Doc"


        # Comment 5


        @attr2 2


        # Comment 6


        def sample, do: :sample
      end
      """

      assert_format bad, """
      defmodule Sample do
        # Comment 0

        @moduledoc false

        # Comment 1

        # Comment 2

        @attr1 1

        # Comment 3

        # Comment 4

        @doc "Doc"

        # Comment 5

        @attr2 2

        # Comment 6

        def sample, do: :sample
      end
      """
    end
  end

  describe "interpolation" do
    test "with comment outside before, during and after" do
      assert_same ~S"""
      # comment
      IO.puts("Hello #{world}")
      """

      assert_same ~S"""
      IO.puts("Hello #{world}")
      # comment
      """
    end

    test "with trailing comments" do
      # This is trailing so we move the comment out
      trailing = ~S"""
      IO.puts("Hello #{world}") # comment
      """

      assert_format trailing, ~S"""
      # comment
      IO.puts("Hello #{world}")
      """

      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      IO.puts("Hello #{world # comment
      }")
      """

      assert_format ambiguous, ~S"""
      # comment
      IO.puts("Hello #{world}")
      """
    end

    test "with comment inside before and after" do
      bad = ~S"""
      IO.puts(
        "Hello #{
          # comment
          world
        }"
      )
      """

      good = ~S"""
      IO.puts(
        # comment
        "Hello #{world}"
      )
      """

      assert_format bad, good

      bad = ~S"""
      IO.puts(
        "Hello #{
          world
          # comment
        }"
      )
      """

      good = ~S"""
      IO.puts(
        "Hello #{world}"
        # comment
      )
      """

      assert_format bad, good

      bad = ~S"""
      IO.puts("Hello #{hello
      world}")
      """

      good = ~S"""
      IO.puts(
        "Hello #{hello
        world}"
      )
      """

      assert_format bad, good
    end

    test "with comment inside sigils, charlists, and atoms" do
      bad = ~S"""
      IO.puts(
        ~s"Hello #{
          # comment
          world
        }"
      )
      """

      good = ~S"""
      IO.puts(
        # comment
        ~s"Hello #{world}"
      )
      """

      assert_format bad, good

      bad = ~S"""
      IO.puts(
        ~s"Hello #{
          world
          # comment
        }"
      )
      """

      good = ~S"""
      IO.puts(
        ~s"Hello #{world}"
        # comment
      )
      """

      assert_format bad, good

      bad = ~S"""
      IO.puts(
        ~c"Hello #{
          # comment
          world
        }"
      )
      """

      good = ~S"""
      IO.puts(
        # comment
        ~c"Hello #{world}"
      )
      """

      assert_format bad, good

      bad = ~S"""
      IO.puts(
        :"Hello #{
          world
          # comment
        }"
      )
      """

      good = ~S"""
      IO.puts(
        :"Hello #{world}"
        # comment
      )
      """

      assert_format bad, good
    end

    test "with comment inside quoted calls" do
      assert_same ~S"""
      :erlang."/="(
        # comment
        left,
        right
      )
      """
    end

    test "with comment inside heredoc sigils and charlists" do
      bad = ~S'''
      IO.puts(~s"""
      Hello #{world # comment
      }
      """)
      '''

      good = ~S'''
      IO.puts(
        # comment
        ~s"""
        Hello #{world}
        """
      )
      '''

      assert_format bad, good

      bad = ~S'''
      IO.puts(~c"""
      Hello #{world # comment
      }
      """)
      '''

      good = ~S'''
      IO.puts(
        # comment
        ~c"""
        Hello #{world}
        """
      )
      '''

      assert_format bad, good
    end
  end

  describe "parens block within root" do
    test "with leading and trailing comments" do
      bad = ~S"""
      # before
      (
        # middle-before
        expr1
        # middle
        expr2
        # middle-end
      )
      # after
      """

      assert_format bad, ~S"""
      # before
      # middle-before
      expr1
      # middle
      expr2
      # middle-end
      # after
      """
    end
  end

  describe "parens blocks within call" do
    test "with comment outside before and after" do
      assert_same ~S"""
      # comment
      assert (
               hello
               world
             )
      """

      assert_same ~S"""
      assert (
               hello
               world
             )

      # comment
      """
    end

    test "with leading and trailing comments on the same line" do
      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      assert ( # comment
               hello
               world
             )
      """

      assert_format ambiguous, ~S"""
      # comment
      assert (
               hello
               world
             )
      """

      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      assert (
               hello
               world
             ) # comment
      """

      assert_format ambiguous, ~S"""
      assert (
               hello
               world
             )

      # comment
      """
    end

    test "with leading and trailing comments on separate lines" do
      assert_same ~S"""
      assert (
               # comment
               hello
               world
             )
      """

      assert_same ~S"""
      assert (
               hello
               world
               # comment
             )
      """
    end

    test "with leading and trailing comments on parens call" do
      assert_same ~S"""
      assert(
        # before
        (
          # middle-before
          expr1
          # middle
          expr2
          # middle-end
        )
        # after
      )
      """
    end

    test "with trailing comments on single expression" do
      bad = ~S"""
      foo do
        (
          hello + world
          # comment
        )
      end
      """

      assert_format bad, ~S"""
      foo do
        hello + world
        # comment
      end
      """
    end
  end

  describe "access" do
    test "before and after single arg" do
      assert_same ~S"""
      foo[
        # bar
        baz
        # bat
      ]
      """
    end

    test "before and after keywords" do
      assert_same ~S"""
      foo[
        # bar
        one: :two,
        # baz
        three: :four
        # bat
      ]
      """
    end
  end

  describe "calls" do
    test "local with parens inside before and after" do
      assert_same ~S"""
      call(
        # before
        hello,
        # middle
        world
        # after
      )
      """

      assert_same ~S"""
      call(
        # command
      )
      """
    end

    test "remote with parens inside before and after" do
      assert_same ~S"""
      Remote.call(
        # before
        hello,
        # middle
        world
        # after
      )
      """

      assert_same ~S"""
      Remote.call(
        # command
      )
      """
    end

    test "local with parens and keywords inside before and after" do
      assert_same ~S"""
      call(
        # before
        hello,
        # middle
        world,
        # key before
        key: hello,
        # key middle
        key: world
        # key after
      )
      """
    end

    test "remote with parens and keywords inside before and after" do
      assert_same ~S"""
      call(
        # before
        hello,
        # middle
        world,
        # key before
        key: hello,
        # key middle
        key: world
        # key after
      )
      """
    end

    test "with comments between arguments and trailing keywords" do
      bad = ~S"""
      call(hello, # middle
      world, key: value)
      """

      good = ~S"""
      # middle
      call(
        hello,
        world,
        key: value
      )
      """

      assert_format bad, good

      bad = ~S"""
      Remote.call(hello, # middle
      world, key: value)
      """

      good = ~S"""
      # middle
      Remote.call(
        hello,
        world,
        key: value
      )
      """

      assert_format bad, good
    end

    test "with comments after the first keyword value without parens" do
      bad = ~S"""
      @moduledoc deprecated:
                   "Use something else" # comment
      """

      good = ~S"""
      @moduledoc deprecated:
                   # comment
                   "Use something else"
      """

      assert_format bad, good

      bad = ~S"""
      defstruct name:
                  "default" # comment
      """

      good = ~S"""
      defstruct name:
                  # comment
                  "default"
      """

      assert_format bad, good
    end

    test "local with no parens inside before and after" do
      bad = ~S"""
             # before
      assert hello,
             # middle
             world
             # after
      """

      assert_format bad, ~S"""
      # before
      assert hello,
             # middle
             world

      # after
      """

      assert_same ~S"""
      def hello(view) do
        assert view
               |> element("selector")
               |> has_element?()

        # after
      end
      """
    end

    test "local with no parens and keywords inside before and after" do
      bad = ~S"""
      config hello, world,
        # key before
        key: hello,
        # key middle
        key: world
        # key after
      """

      assert_format bad, ~S"""
      config hello, world,
        # key before
        key: hello,
        # key middle
        key: world

      # key after
      """

      bad = ~S"""
             # before
      config hello,
             # middle
             world,
             # key before
             key: hello,
             # key middle
             key: world
             # key after
      """

      assert_format bad, ~S"""
      # before
      config hello,
             # middle
             world,
             # key before
             key: hello,
             # key middle
             key: world

      # key after
      """
    end
  end

  describe "anonymous functions" do
    test "with one clause and no args" do
      assert_same ~S"""
      fn ->
        # comment
        hello
        world
      end
      """

      assert_same ~S"""
      fn ->
        hello
        world
        # comment
      end
      """
    end

    test "with one clause and no args and trailing comments" do
      bad = ~S"""
      fn # comment
        ->
        hello
        world
      end
      """

      assert_format bad, ~S"""
      # comment
      fn ->
        hello
        world
      end
      """

      bad = ~S"""
      fn
        # comment
        ->
        hello
        world
      end
      """

      assert_format bad, ~S"""
      # comment
      fn ->
        hello
        world
      end
      """
    end

    test "with one clause and args" do
      assert_same ~S"""
      fn hello ->
        # before
        hello
        # middle
        world
        # after
      end
      """
    end

    test "with one clause and args and trailing comments" do
      bad = ~S"""
      fn # fn
        # before head
        hello # middle head
        # after head
        ->
          # before body
          world # middle body
          # after body
      end
      """

      assert_format bad, ~S"""
      # fn
      fn
        # before head
        # middle head
        hello ->
          # after head
          # before body
          # middle body
          world
          # after body
      end
      """
    end

    test "with multiple clauses and args" do
      bad = ~S"""
      fn # fn
        # before one
        one, # middle one
        # after one / before two
        two # middle two
        # after two
        ->
          # before hello
          hello # middle hello
          # after hello

        # before three
        three # middle three
        # after three
        ->
          # before world
          world # middle world
          # after world
      end
      """

      assert_format bad, ~S"""
      # fn
      fn
        # before one
        # middle one
        # after one / before two
        # middle two
        one, two ->
          # after two
          # before hello
          # middle hello
          hello

        # after hello

        # before three
        # middle three
        three ->
          # after three
          # before world
          # middle world
          world
          # after world
      end
      """
    end

    test "with commented out clause" do
      assert_same """
      fn
        arg1 ->
          body1

        # arg2 ->
        #   body 2

        arg3 ->
          body3
      end
      """
    end

    test "with comments between clause arguments" do
      bad = """
      Enum.reduce(list, acc, fn {a, b},
                                # comment
                                acc ->
        acc
      end)
      """

      assert_format bad, """
      Enum.reduce(list, acc, fn
        # comment
        {a, b}, acc ->
          acc
      end)
      """

      bad = """
      @type t :: (a,
                  # comment
                  b -> c)
      """

      assert_format bad, """
      @type t :: (
              # comment
              a, b -> c
            )
      """
    end

    test "in parens with trailing comments" do
      bad = """
      @type t :: (a -> b
                    # comment
                  )
      """

      assert_format bad, """
      @type t :: (
              a ->
                b
                # comment
            )
      """

      bad = """
      @type t :: (-> b
                    # comment
                  )
      """

      assert_format bad, """
      @type t :: (
              () ->
                b
                # comment
            )
      """
    end
  end

  describe "do-end blocks" do
    test "with comment outside before and after" do
      assert_same ~S"""
      # comment
      assert do
        hello
        world
      end
      """

      assert_same ~S"""
      assert do
        hello
        world
      end

      # comment
      """
    end

    test "with trailing comments" do
      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      assert do # comment
        hello
        world
      end
      """

      assert_format ambiguous, ~S"""
      # comment
      assert do
        hello
        world
      end
      """

      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      assert do
        hello
        world
      end # comment
      """

      assert_format ambiguous, ~S"""
      assert do
        hello
        world
      end

      # comment
      """
    end

    test "with trailing comments on block keywords" do
      # This is ambiguous so we move the comment inside
      ambiguous = ~S"""
      try do
        hello
      rescue # rescue
        _ -> world
      catch # catch
        _ -> world
      else # else
        _ -> world
      after # after
        world
      end
      """

      assert_format ambiguous, ~S"""
      try do
        hello
      rescue
        # rescue
        _ -> world
      catch
        # catch
        _ -> world
      else
        # else
        _ -> world
      after
        # after
        world
      end
      """

      # This is ambiguous so we move the comment inside
      ambiguous = ~S"""
      if hello do
        world
      else # else
      end
      """

      assert_format ambiguous, ~S"""
      if hello do
        world
      else
        # else
      end
      """

      # This is ambiguous so we move the comment inside
      ambiguous = ~S"""
      foo(
        hello
      ) do # do
        world
      end
      """

      assert_format ambiguous, ~S"""
      foo(hello) do
        # do
        world
      end
      """

      # This is ambiguous so we move the comment inside
      ambiguous = ~S"""
      if hello,
        do: world, # do
        else: world # else
      """

      assert_format ambiguous,
                    ~S"""
                    if hello do
                      # do
                      world
                    else
                      # else
                      world
                    end
                    """,
                    force_do_end_blocks: true
    end

    test "with comment inside before and after" do
      assert_same ~S"""
      assert do
        # comment
        hello
        world
      end
      """

      assert_same ~S"""
      assert do
        hello
        world
        # comment
      end
      """

      assert_same ~S"""
      assert do
        assert render_async(view) =~ "missing"

        # comment
      end
      """
    end

    test "with comment inside before and after and multiple keywords" do
      assert_same ~S"""
      assert do
        # before
        hello
        world
        # after
      rescue
        # before
        hello
        world
        # after
      after
        # before
        hello
        world
        # after
      catch
        # before
        hello
        world
        # after
      else
        # before
        hello
        world
        # after
      end
      """
    end

    test "when empty" do
      assert_same ~S"""
      assert do
        # comment
      end
      """

      assert_same ~S"""
      assert do
        # comment
      rescue
        # comment
      after
        # comment
      catch
        # comment
      else
        # comment
      end
      """
    end

    test "with one-line clauses" do
      bad = ~S"""
      assert do # do
        # before
        one -> two
      end
      """

      assert_format bad, ~S"""
      # do
      assert do
        # before
        one -> two
      end
      """

      bad = ~S"""
      assert do # do
        # before
        one -> two
        # after
        three -> four
      end
      """

      assert_format bad, ~S"""
      # do
      assert do
        # before
        one -> two
        # after
        three -> four
      end
      """
    end

    test "with one-line clauses and comments over the line length" do
      assert_same ~S"""
                  case x do
                    # long comment
                    a -> b
                    # long comment
                    c -> d
                  end
                  """,
                  @short_length
    end

    test "with multiple clauses and args" do
      bad = ~S"""
      assert do # do
        # before one
        one, # middle one
        # after one / before two
        two # middle two
        # after two
        ->
          # before hello
          hello # middle hello
          # after hello

        # before three
        three # middle three
        # after three
        ->
          # before world
          world # middle world
          # after world
      end
      """

      assert_format bad, ~S"""
      # do
      assert do
        # before one
        # middle one
        # after one / before two
        # middle two
        one, two ->
          # after two
          # before hello
          # middle hello
          hello

        # after hello

        # before three
        # middle three
        three ->
          # after three
          # before world
          # middle world
          world
          # after world
      end
      """
    end
  end

  describe "operators" do
    test "with comment before, during and after uniform pipelines" do
      assert_same """
      foo
      # |> bar
      # |> baz
      |> bat
      """

      bad = """
      # before
      foo    # this is foo
      |> bar # this is bar
      |> baz # this is baz
      # after
      """

      good = """
      # before
      # this is foo
      foo
      # this is bar
      |> bar
      # this is baz
      |> baz

      # after
      """

      assert_format bad, good, @short_length
    end

    test "with comment before, during and after mixed pipelines" do
      assert_same """
      foo
      # |> bar
      # |> baz
      ~> bat
      """

      bad = """
      # before
      foo    # this is foo
      ~> bar # this is bar
      <~> baz # this is baz
      # after
      """

      good = """
      # before
      # this is foo
      foo
      # this is bar
      ~> bar
      # this is baz
      <~> baz

      # after
      """

      assert_format bad, good, @short_length
    end

    test "with comment before, during and after uniform right" do
      assert_same """
      foo
      # | bar
      # | baz
      | bat
      """

      bad = """
      # before
      foo    # this is foo
      | bar # this is bar
      | baz # this is baz
      # after
      """

      good = """
      # before
      # this is foo
      foo
      # this is bar
      | bar
      # this is baz
      | baz

      # after
      """

      assert_format bad, good, @short_length
    end

    test "with comment before, during and after mixed right" do
      assert_same """
      one
      # when two
      # when three
      when four
           # | five
           | six
      """
    end

    test "with comments before mixed operators" do
      assert_same """
      foo =
        # comment on some
        some +
          # comment on other
          other +
          # comment on a * b
          a * b /
            (
              # comment on c + d
              c + d
            )
      """
    end

    test "with comments between repeated operators" do
      assert_same """
      defguard is_confusing(char)
               # BOM
               when char == 0xFEFF
               # Mathematical invisibles
               when char in 0x2061..0x2064
      """
    end

    test "with comments before multiline operators" do
      assert_same """
      def empty?(list, tail, negatives, seen) do
        tail = unfold(tail)
        # Explain how the negative lists are handled:
        # 1. Ignore negative lists that do not overlap.
        # 2. Remove the matching part from the tail.
        empty_seen?(list, seen) or empty_seen?(tail, seen) or
          Enum.reduce_while(negatives, tail, fn negative, tail ->
            difference(tail, negative)
          end)
          |> is_nil()
      end
      """
    end

    test "with comments before pipelines in anonymous functions" do
      assert_same """
      fun = fn ->
        # Why this uses native time
        System.system_time()
        |> System.convert_time_unit(:native, :microsecond)
      end
      """

      assert_same """
      Keyword.put_new_lazy(opts, :seed, fn ->
        # Native time has better precision
        System.system_time()
        |> System.convert_time_unit(:native, :microsecond)
      end)
      """
    end

    test "with comments after operators" do
      assert_same """
      foo(
        a + b
        # comment
      )
      """

      assert_same """
      [
        @foo
        # comment
      ]
      """

      assert_same """
      [
        a | b
        # comment
      ]
      """

      bad = """
      %{foo | bar: a + b
        # comment
      }
      """

      assert_format bad, """
      %{
        foo
        | bar: a + b
          # comment
      }
      """
    end

    test "with trailing comments after the right operand" do
      bad = """
      assert %{
               status: 200
             } = conn # check response
      """

      assert_format bad, """
      assert %{
               status: 200
             } =
               # check response
               conn
      """

      bad = """
      foo(
        a
      ) == bar(b) # comment
      """

      assert_format bad, """
      foo(a) ==
        # comment
        bar(b)
      """

      bad = """
      [
        a
      ] ++ b + c # comment
      """

      assert_format bad, """
      [
        a
      ] ++
        (
          # comment
          b + c
        )
      """
    end

    test "with leading comments on right-associative operators inside calls" do
      assert_same """
      foo(
        # c
        a ++ b
      )
      """

      assert_same """
      foo(
        # c
        a <> b
      )
      """
    end

    test "with end-of-line comments on pipelines in assignments" do
      bad = """
      y =
        x |> f() |> g() # c

      z
      """

      assert_format bad, """
      y =
        # c
        x |> f() |> g()

      z
      """
    end

    test "with end-of-line comments on pipelines in case clauses" do
      bad = """
      case x do
        :a ->
          y |> f() # c

        _ ->
          :ok
      end
      """

      assert_format bad, """
      case x do
        :a ->
          # c
          y |> f()

        _ ->
          :ok
      end
      """
    end

    test "with end-of-line comments on spec unions" do
      bad = """
      @spec f() ::
        {:ok, t} | :error # c

      def f, do: :ok
      """

      assert_format bad, """
      @spec f() ::
              # c
              {:ok, t} | :error

      def f, do: :ok
      """
    end

    test "with end-of-line comments on operands in parens" do
      bad = """
      total =
        (a - b) * 3 + # c
          (e - f)
      """

      assert_format bad, """
      total =
        # c
        (a - b) * 3 +
          (e - f)
      """
    end

    test "handles nodes without meta info" do
      assert_same "(a -> b) |> (c -> d)"
      assert_same "(a -> b) when c: d"
      assert_same "(a -> b) when (c -> d)"
    end
  end

  describe "containers" do
    test "with comment outside before, during and after" do
      assert_same ~S"""
      # comment
      [one, two, three]
      """

      assert_same ~S"""
      [one, two, three]
      # comment
      """
    end

    test "with trailing comments" do
      # This is trailing so we move the comment out
      trailing = ~S"""
      [one, two, three] # comment
      """

      assert_format trailing, ~S"""
      # comment
      [one, two, three]
      """

      # This is ambiguous so we move the comment out
      ambiguous = ~S"""
      [# comment
       one, two, three]
      """

      assert_format ambiguous, ~S"""
      # comment
      [
        one,
        two,
        three
      ]
      """
    end

    test "with comments after a nested container" do
      assert_same """
      [
        groups: [
          String,
          URI
        ]

        ## Automatically detected groups
        # Deprecated: []
      ]
      """

      assert_same """
      [
        groups_for_modules: [
          Basics: [
            String
          ],
          "Code & Macros": [
            Code,
            Macro
          ]

          ## Automatically detected groups
          # Deprecated: []
        ],
        next: :value
      ]
      """
    end

    test "when empty" do
      assert_same ~S"""
      [
        # comment
      ]
      """
    end

    test "with block" do
      assert_same ~S"""
      [
        (
          # before
          multi
          line
          # after
        )
      ]
      """
    end

    test "with comments inside lists before and after" do
      bad = ~S"""
      [
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        three # final

        # 4. one

        # 4. two
        # 4. three
        # four
      ]
      """

      good = ~S"""
      [
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        # final
        three

        # 4. one

        # 4. two
        # 4. three
        # four
      ]
      """

      assert_format bad, good
    end

    test "with end-of-line comments and blank lines inside lists" do
      bad = """
      [
        a, # c

        d
      ]
      """

      assert_format bad, """
      [
        # c
        a,
        d
      ]
      """
    end

    test "with end-of-line comments and blank lines inside calls" do
      bad = """
      foo(
        a, # c

        d
      )
      """

      assert_format bad, """
      foo(
        # c
        a,
        d
      )
      """
    end

    test "with comments inside tuples before and after" do
      bad = ~S"""
      {
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        three # final

        # 4. one

        # 4. two
        # 4. three
        # four
      }
      """

      good = ~S"""
      {
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        # final
        three

        # 4. one

        # 4. two
        # 4. three
        # four
      }
      """

      assert_format bad, good
    end

    test "with comments inside bitstrings before and after" do
      assert_same """
      <<
        # comment
      >>
      """

      bad = ~S"""
      <<
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        three # final

        # 4. one

        # 4. two
        # 4. three
        # four
      >>
      """

      good = ~S"""
      <<
        # 1. one

        # 1. two
        # 1. three
        one,
        after_one,
        after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        # final
        three

        # 4. one

        # 4. two
        # 4. three
        # four
      >>
      """

      assert_format bad, good
    end

    test "with comments between bitstring segments" do
      bad = """
      <<a::8, b::8,
        # c
        c::8>>
      """

      assert_format bad, """
      <<
        a::8,
        b::8,
        # c
        c::8
      >>
      """
    end

    test "with comments inside the last argument" do
      bad = ~S"""
      assert_receive {:event,
        # comment
        {:warning, 1}}
      """

      assert_format bad, ~S"""
      assert_receive {
        :event,
        # comment
        {:warning, 1}
      }
      """

      bad = ~S"""
      foo(bar, {:a, :b,
        # comment
        :c})
      """

      assert_format bad, ~S"""
      foo(bar, {
        :a,
        :b,
        # comment
        :c
      })
      """

      bad = ~S"""
      foo({:a,
        :b
        # comment
      })
      """

      assert_format bad, ~S"""
      foo({
        :a,
        :b
        # comment
      })
      """

      bad = ~S"""
      foo(key: <<1,
        # comment
        2>>)
      """

      assert_format bad, ~S"""
      foo(
        key: <<
          1,
          # comment
          2
        >>
      )
      """

      bad = ~S"""
      %{key => {:a,
        # comment
        :b}}
      """

      assert_format bad, ~S"""
      %{
        key => {
          :a,
          # comment
          :b
        }
      }
      """
    end

    test "with comments inside maps before and after" do
      bad = ~S"""
      %{
        # 1. one

        # 1. two
        # 1. three
        one: one,
        one: after_one,
        one: after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        three: three # final

        # 4. one

        # 4. two
        # 4. three
        # four
      }
      """

      good = ~S"""
      %{
        # 1. one

        # 1. two
        # 1. three
        one: one,
        one: after_one,
        one:
          after_one do
            :ok
          end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        # final
        three: three

        # 4. one

        # 4. two
        # 4. three
        # four
      }
      """

      assert_format bad, good
    end

    test "with comments inside structs before and after" do
      bad = ~S"""
      %Foo{bar |
        # 1. one

        # 1. two
        # 1. three
        one: one,
        one: after_one,
        one: after_one do
          :ok
        end,

        # 2. one

        # 2. two
        # 2. three
        # two,

        # 3. one

        # 3. two
        # 3. three
        three: three # final

        # 4. one

        # 4. two
        # 4. three
        # four
      }
      """

      good = ~S"""
      %Foo{
        bar
        | # 1. one

          # 1. two
          # 1. three
          one: one,
          one: after_one,
          one:
            after_one do
              :ok
            end,

          # 2. one

          # 2. two
          # 2. three
          # two,

          # 3. one

          # 3. two
          # 3. three
          # final
          three: three

          # 4. one

          # 4. two
          # 4. three
          # four
      }
      """

      assert_format bad, good
    end
  end

  describe "defstruct" do
    test "with first field comments" do
      bad = ~S"""
      defmodule Foo do
        # defstruct
        defstruct [ # foo
          # 1. one
          one: 1, # 2. one
          # 1. two
          # 2. two
          two: 2
        ]
      end
      """

      good = ~S"""
      defmodule Foo do
        # defstruct
        # foo
        defstruct [
          # 1. one
          # 2. one
          one: 1,
          # 1. two
          # 2. two
          two: 2
        ]
      end
      """

      assert_format bad, good
    end

    test "with first field comments and defstruct has the parens" do
      bad = ~S"""
      defmodule Foo do
        # defstruct
        defstruct([ # foo
          # 1. one
          one: 1, # 2. one
          # 1. two
          # 2. two
          two: 2
        ])
      end
      """

      good = ~S"""
      defmodule Foo do
        # defstruct
        # foo
        defstruct(
          # 1. one
          # 2. one
          one: 1,
          # 1. two
          # 2. two
          two: 2
        )
      end
      """

      assert_format bad, good
    end

    test "without first field comments" do
      bad = ~S"""
      defmodule Foo do
        # defstruct
        defstruct [
          one: 1,
          # 1. two
          two: 2 # 2. two
        ]
      end
      """

      good = ~S"""
      defmodule Foo do
        # defstruct
        defstruct one: 1,
                  # 1. two
                  # 2. two
                  two: 2
      end
      """

      assert_format bad, good
    end

    test "without field comments" do
      bad = ~S"""
      defmodule Foo do
        # defstruct
        defstruct [
          one: 1,
          two: 2
        ]
      end
      """

      good = ~S"""
      defmodule Foo do
        # defstruct
        defstruct one: 1,
                  two: 2
      end
      """

      assert_format bad, good
    end

    test "without square brackets" do
      assert_same ~S"""
      defmodule Foo do
        # defstruct
        defstruct one: 1,
                  # 1. two
                  # 2. two
                  two: 2
      end
      """
    end
  end
end
