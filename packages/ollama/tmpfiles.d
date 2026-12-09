# Models live in /var/lib/ollama and can easily reach hundreds of gigabytes.
# Plain "Q" would give that directory its own leaf quota group, so a quota set
# on the parent subvolume would no longer cover the models.  "q" keeps them in
# the parent's quota group (and is exactly "d" on non-btrfs file systems).
q /var/lib/ollama 0755 ollama ollama -
