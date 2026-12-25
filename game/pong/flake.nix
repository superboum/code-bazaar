{
  description = "A very basic flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
  };

  outputs = { self, nixpkgs }: let
    pkgs = import nixpkgs { 
      system = "x86_64-linux"; 
      config.allowUnfree = true; 
    };

    devShell = pkgs.mkShell {
      packages = [ pkgs.love ];
    };
  in
    {
      devShells.x86_64-linux.default = devShell;
    };
}
