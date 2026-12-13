{ lib, ... }:

let
  inherit (lib) concatMap isString optional;
in
{
  # Unit settings that create directories when the unit starts, after the
  # filesystems holding them are mounted. Activation scripts can't do this
  # reliably: a switch can unmount a filesystem while they run, and the
  # directories then land on the filesystem underneath the mount point.
  #
  # Each entry is a path, or { path; user; group; mode; } with any of the last
  # three set to also apply them to the directory itself (not recursively).
  ensureDirs = pkgs: dirs:
    let
      entries = map (d: if isString d then { path = d; } else d) dirs;
      bin = "${pkgs.coreutils}/bin";
      owner = d: (d.user or "") + (if d ? group then ":${d.group}" else "");
      commands = d:
        [ "${bin}/mkdir -p ${d.path}" ]
        ++ optional (d ? user || d ? group) "${bin}/chown ${owner d} ${d.path}"
        ++ optional (d ? mode) "${bin}/chmod ${d.mode} ${d.path}";
    in
    {
      unitConfig.RequiresMountsFor = map (d: d.path) entries;
      serviceConfig.ExecStartPre = concatMap commands entries;
    };
}
