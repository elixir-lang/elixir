<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2021 The Elixir Team
  SPDX-FileCopyrightText: 2012 Plataformatec
-->

# Security Policy

## Supported versions

Elixir applies bug fixes only to the latest minor branch. Security patches are available for the last 5 minor branches:

Elixir version | Support
:------------- | :-----------------------------
1.22           | Development
1.21           | Bug fixes and security patches
1.20           | Security patches only
1.19           | Security patches only
1.18           | Security patches only
1.17           | Security patches only

## Untrusted inputs

Elixir does not generally provide guarantees about the time or memory required to process arbitrary input. For example, `JSON.decode/1` may consume an unbounded amount of memory depending on its input. It is your responsibility to enforce appropriate limits, such as restricting the input size upfront, performing the decoding in a separate process with a maximum heap size, or enforcing execution timeouts.

While we welcome private reports of excessive resource consumption so we can assess and address their impact, we generally do not consider such issues to be security vulnerabilities.

## Announcements

New releases are tagged and published on the [GitHub releases page](https://github.com/elixir-lang/elixir/releases). You may also [consult all disclosed vulnerabilities](https://github.com/elixir-lang/elixir/security) on GitHub.

## Reporting a vulnerability

[Please disclose security vulnerabilities privately via GitHub](https://github.com/elixir-lang/elixir/security).
