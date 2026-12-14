{ ... }:
{
  flake.modules.nixos.sshd =
    { config, lib, ... }:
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

            PermitRootLogin = "no";

            # Require public-key authentication. Neither password nor keyboard-interactive
            # can substitute. A comma-separated list (e.g. "publickey,password")
            # would require both methods to succeed in that order.
            AuthenticationMethods = "publickey";

            # Explicitly enable public-key authentication (enabled by default).
            PubkeyAuthentication = true;

            # Disable the SSH password method: the client supplies the prompt
            # and sends the entered password to sshd.
            PasswordAuthentication = false;

            # Disable keyboard-interactive: sshd supplies the prompts, the client displays
            # them, and the answers go back to sshd. PAM can supply a password or OTP prompt.
            # This does not disable PAM account or session checks.
            KbdInteractiveAuthentication = false;
          };
        };
      };
    };
}
