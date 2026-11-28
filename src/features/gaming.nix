{ withSystem, inputs, ... }: {
  aspects.gaming.nixos = { pkgs, ... }: {
    programs.steam = {
      enable = true;
      # Use a community-built Steam client.  The official Steam client
      # runs on XWayland, badly enough that menus and other UI popups
      # close immediately, leaving much of Steam's functionality
      # unusable.
      package = withSystem pkgs.stdenv.hostPlatform.system (
        { inputs', ... }: inputs'.millennium.packages.millennium-steam
      );
    };
  };
}
