{ ... }:
{
  flake.modules.nixos.sshd = { config, lib, ... }:
{
  config = lib.mkIf config.services.openssh.enable {
    services.openssh = {
      settings = {
        # Client and server: derive session keys with hybrid post-quantum key exchange only.
        KexAlgorithms = [ "mlkem768x25519-sha256" ];
        # Server to client: prove the server's identity with a hybrid post-quantum signature.
        HostKeyAlgorithms = "ssh-mldsa44-ed25519";
        # Client to server: prove the user's identity with a hybrid post-quantum or P-384 signature.
        PubkeyAcceptedAlgorithms = "ssh-mldsa44-ed25519,ecdsa-sha2-nistp384";
        PasswordAuthentication = false;
        PermitRootLogin = "no";
        # migh need to enable it for fido/fido2
        KbdInteractiveAuthentication = false;
      };
    };
  };
};
}
