{
  pkgs,
  username,
  ...
}:

{
  networking.hostName = "no-mans-mini";
  homebrew.brews = [
    "handbrake"
  ];
  home-manager.users.${username}.imports = [ ../home/personal-secrets.nix ];
  environment = {
    systemPackages = with pkgs; [
      jellyfin-desktop
    ];
  };
}
