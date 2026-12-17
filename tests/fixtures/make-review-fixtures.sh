#!/usr/bin/env bash
# Regenerate tests/fixtures/review/: hostile and corner-case patches (2026-12-17
# review, diff-protocol#12 / #14) and what `git apply --check` and the system
# `patch --dry-run` say about each, against the base tree below. Writes
# review/<case>.diff and review/reference.tsv (case, git, patch: accept|refuse).
# Run once after changing a case; commit the output. Not run by the test suite.
#
# Base tree: f = "a\n\nb\n", a = "1\n", x = "x\n".
# Everything runs in a scratch folder under tests/fixtures, removed on exit.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
out="$here/review"
work="$(mktemp -d "$here/.review-scratch.XXXXXX")"
trap 'rm -rf "$work"' EXIT
mkdir -p "$out"

gitq() {
  git -c core.autocrlf=false -c core.safecrlf=false \
      -c user.name=fixture -c user.email=fixture@example.invalid \
      -c init.defaultBranch=main "$@"
}

base() {
  rm -rf "$work/base"
  mkdir -p "$work/base"
  printf 'a\n\nb\n' > "$work/base/f"
  printf '1\n' > "$work/base/a"
  printf 'x\n' > "$work/base/x"
  gitq -C "$work/base" init -q
  gitq -C "$work/base" add -A
  gitq -C "$work/base" commit -q -m base
}

verdict() { if "$@" > /dev/null 2>&1; then echo accept; else echo refuse; fi; }

printf 'case\tgit\tpatch\n' > "$out/reference.tsv"

case_() {
  local name="$1"
  cat > "$out/$name.diff"
  base
  local g p
  g="$(cd "$work/base" && verdict gitq apply --check "$out/$name.diff")"
  base
  p="$(cd "$work/base" && verdict patch -p1 --dry-run -s -f -i "$out/$name.diff")"
  printf '%s\t%s\t%s\n' "$name" "$g" "$p" >> "$out/reference.tsv"
}

case_ plus-dotdot <<'EOF'
--- /dev/null
+++ b/../../etc/cron.d/x
@@ -0,0 +1 @@
+evil
EOF

case_ plus-empty <<'EOF'
--- /dev/null
+++ b//etc/passwd
@@ -0,0 +1 @@
+evil
EOF

case_ minus-dotdot <<'EOF'
--- a/../x
+++ /dev/null
@@ -1 +0,0 @@
-x
EOF

case_ git-dotdot <<'EOF'
diff --git a/../x b/../x
--- a/../x
+++ b/../x
@@ -1 +1 @@
-x
+y
EOF

case_ rename-to-dotdot <<'EOF'
diff --git a/a b/b
similarity index 100%
rename from a
rename to ../../b
EOF

case_ rename-from-dotdot <<'EOF'
diff --git a/a b/b
similarity index 100%
rename from ../a
rename to b
EOF

case_ quoted-dotdot <<'EOF'
--- /dev/null
+++ "b/../x"
@@ -0,0 +1 @@
+evil
EOF

case_ dotted-names <<'EOF'
--- /dev/null
+++ b/..a/.b/c..
@@ -0,0 +1 @@
+x
EOF

case_ empty-context-line <<'EOF'
--- a/f
+++ b/f
@@ -1,3 +1,3 @@
 a

-b
+c
EOF

case_ bare-hunk-then-section <<'EOF'
@@ -1 +1 @@
-x
+y
--- a/a
+++ b/a
@@ -1 +1 @@
-1
+2
EOF

case_ rename-plain <<'EOF'
diff --git a/a b/sub/a
similarity index 100%
rename from a
rename to sub/a
EOF

echo "wrote $out"
