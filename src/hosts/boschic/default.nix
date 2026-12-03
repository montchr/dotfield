# SPDX-FileCopyrightText: (C) 2026 Chris Montgomery <chmont@protonmail.com>
#
# SPDX-License-Identifier: GPL-3.0-or-later

{
  moduleWithSystem,
  config,
  self,
  ...
}:
{
  hosts.nixos.boschic = {
    system = "x86_64-linux";
    aspects = with config.aspects; [
      hardware__amd__cpu
      hardware__nvidia__geforce-rtx-3070-ti

      workstation
      desktop-sessions__niri
      noctalia

      audio-pro
      development__kleinweb
      gaming
      music-production
      video-production
    ];
    configuration = moduleWithSystem (
      perSystem@{ config }: { pkgs, ... }: {
        time.timeZone = "America/New_York";

        # FIXME: disable. likely interferes with rEFInd.
        boot.loader.efi.canTouchEfiVariables = true;
        boot.kernelPackages = pkgs.linuxPackages_latest;
        boot.loader.timeout = 7;
        boot.initrd.supportedFilesystems = [ "btrfs" ];
        boot.supportedFilesystems = [ "btrfs" ];

        fonts.packages = [ perSystem.config.packages.berkeley-mono ];

        virtualisation.vmVariant = {
          virtualisation.graphics = false;
        };

        users.mutableUsers = false;

        programs.steam.enable = true;

        sops.defaultSopsFile = ./secrets/secrets.yaml;

        system.stateVersion = "26.05";
      }
    );
  };
}
