{
  pkgs,
  username,
  ...
}:

{
  networking.hostName = "no-mans-land";

  users.users.${username}.uid = 502;
  home-manager.users.${username}.imports = [ ../home/personal-secrets.nix ];
  environment = {
    systemPackages = with pkgs; [
      jellyfin-desktop
    ];
  };
}
