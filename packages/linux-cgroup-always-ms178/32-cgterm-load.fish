# CachyOS linux-cgroup-always – function loader
# Install to: /usr/share/fish/vendor_conf.d/32-cgterm-load.fish
#
# The big functions file defines attach_shell_to_unique_cgroup *and* the
# cgterm_* commands, but vendor_functions.d autoloads strictly by file
# name: calling `cgterm_info` before `attach_shell_to_unique_cgroup`
# used to fail with "Unknown command".  Sourcing it here makes every
# command available in every interactive shell.  Load order is
# guaranteed: 20-init (autoprofile defs) -> 30-profile (seeding) -> 32-here.
if functions -q attach_shell_to_unique_cgroup
    return 0
end
source /usr/share/fish/vendor_functions.d/attach_shell_to_unique_cgroup.fish 2>/dev/null
