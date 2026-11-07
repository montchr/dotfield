# SPDX-FileCopyrightText: (C) 2026 Chris Montgomery <chmont@protonmail.com>
#
# SPDX-License-Identifier: GPL-3.0-or-later

{ lib, ... }:
{
  aspects.development.home =
    { config, pkgs, ... }:
    {
      programs.mergiraf.enable = true;
      programs.mergiraf.enableGitIntegration = true;
      programs.mergiraf.enableJujutsuIntegration = true;

      home.packages =
        let
          dataWrangling = [
            pkgs.miller
            pkgs.tidy-viewer # `tv` => Pretty-print CSV files
            pkgs.xml2 # Tools for command line processing of XML, HTML, and CSV
            pkgs.xq-xml # XML formatter and scraper
          ];

          packagingTools = [
            pkgs.dpkg
          ];

          languageServers = [ pkgs.jq-lsp ];
        in
        dataWrangling
        ++ languageServers
        ++ [
          pkgs.asciinema
          pkgs.ast-grep
          pkgs.copier
          pkgs.jira-cli-go
          pkgs.jiratui
          # Although git hooks should obviously be managed on a
          # per-project basis, `jj-git-push` expects the `pre-commit`
          # binary to be available (normally it is not).
          pkgs.pre-commit
          pkgs.quicktype # json schema toolkit
          pkgs.skate
          pkgs.universal-ctags
          pkgs.wuzz # http inspection tui w/ curl compat
          pkgs.zx
        ];

      # NOTE: This will significantly slow down builds.  However, it enables more
      # manpage integrations across various tools (e.g. `apropos`, `man -k`).
      programs.man.generateCaches = true;
    };
}
