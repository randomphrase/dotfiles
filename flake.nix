{
  description = "Home Manager configuration of alastair";

  inputs = {
    # Specify the source of Home Manager and Nixpkgs.
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { self, nixpkgs, home-manager, rex, ... }:
    let
      # Add to a Linux host's modules and run loginctl enable-linger once there.
      rexServer = {
        imports = [ rex.homeManagerModules.default ];
        services.rex.enable = true;

        # The fallback for outbound SSH needs Home Manager to own ~/.ssh/config.
        programs.rex.sshGuard = false;
      };
    in {
      homeConfigurations = {
	"alastair@berry" = home-manager.lib.homeManagerConfiguration ({
	  modules = [ (import ./home.nix) ];
	  pkgs = import nixpkgs {
	    system = "aarch64-linux";
	  };
	});

	"alastair@thinky" = home-manager.lib.homeManagerConfiguration ({
	  modules = [ (import ./home.nix) rexServer { _module.args.withGui = true; } ];
	  pkgs = import nixpkgs {
	    system = "x86_64-linux";
	  };
	});

	"alastair@Alastairs-MBP" = home-manager.lib.homeManagerConfiguration ({
	  modules = [ (import ./home.nix) ];
	  pkgs = import nixpkgs {
	    system = "aarch64-darwin";
	  };
	});

	# Shared host with a 50GB quota: drop quarto and clang-tools.
	"alastair@us01" = home-manager.lib.homeManagerConfiguration ({
	  modules = [ (import ./home.nix) rexServer { _module.args.slim = true; } ];
	  pkgs = import nixpkgs {
	    system = "x86_64-linux";
	  };
	});

        # "SenorAl@tt-quietbox" = home-manager.lib.homeManagerConfiguration {
        #   pkgs = import nixpkgs {
        #     system = "x86_64-linux";
        #   };
        #   modules = [
        #     ./home.nix
        #     {
        #       home.username = nixpkgs.lib.mkForce "SenorAl";
        #     }
        #   ];
        # };

        "alastair@ttbox" = home-manager.lib.homeManagerConfiguration ({
	  modules = [
            (import ./home.nix)
            rexServer
            {
              _module.args.slim = true;
              # Run garbage collection manually between timed calculations.
              nix.gc.automatic = nixpkgs.lib.mkForce false;
            }
          ];
	  pkgs = import nixpkgs {
	    system = "x86_64-linux";
	  };
	});

      };
    };
}
