#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# Every condition in this tree that reads a pipeline's status must fail CLOSED.
#
# WHY THIS EXISTS.  `producer | grep -q NEEDLE` has two different bugs depending on pipefail,
# and this tree had one of each.
#
#   WITH pipefail (run.sh): grep -q exits at the first match, SIGPIPE kills the producer, and
#   pipefail makes 141 the pipeline's status -- so a SUCCESSFUL match reports failure.  It is
#   size- and position-dependent: measured on this box, a needle at the START of the output
#   answers correctly up to 122KB and wrongly from 152KB.  The cliff is NOT the 64KB pipe
#   buffer; it is a race between two processes, so a test padded to "just past 64KB" passes
#   against the broken form.  lean/check-axioms.sh had three such sites and two of them failed
#   OPEN; run.sh's two were the safe direction only because of a leading `!`.
#
#   WITHOUT pipefail (rocq/run.sh): a producer that exits non-zero is MASKED by a consumer that
#   succeeds.  Those sites were correct only because pipefail was off -- one `set -o pipefail`
#   away from inverting.  Both were changed together, because adding pipefail alone would have
#   inverted them and converting them alone would have left every future pipeline masking.
#
# HOW IT TESTS.  It does not retype the conditions: it EXTRACTS the live text out of the
# shipped scripts and evals it against injected inputs.  Retyped copies drift, and a regression
# test that matches a copy of the code cannot notice the code changing.  Reverting either site
# makes this test pick up the reverted text and fail.
#
#   ./pipefail-test.sh
set -u -o pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RUN=$HERE/run.sh
RRUN=$HERE/rocq/run.sh
PAD_BYTES=200000          # past the measured ~150KB cliff, not the 64KB buffer
fails=0
note () { printf '  %-9s %s\n' "$1" "$2"; }
bad  () { note FAIL "$1"; fails=$((fails + 1)); }

big_with () {   # $1 = needle, placed at the START, then padded past the cliff
  printf '%s\n' "$1"
  head -c "$PAD_BYTES" /dev/zero | tr '\0' 'x'
}

echo "== 1. the live condition text, extracted from the shipped scripts =="
CLASSIFY=$(grep -m1 -F 'if [ -n "$want" ] && ' "$RUN") || true
TOOLCHAIN=$(sed -n '/^if \[ \$dir_rc -eq 2 \]/,/then$/p' "$RRUN") || true
[ -n "$CLASSIFY" ]  || bad "could not find the mutant-classification condition in run.sh"
[ -n "$TOOLCHAIN" ] || bad "could not find the toolchain-refusal condition in rocq/run.sh"
[ $fails -eq 0 ] || { echo; echo "RESULT: FAIL -- the conditions could not be located, so nothing below was tested."; exit 1; }
printf '  %-9s %s\n' "run.sh" "$CLASSIFY"
printf '  %-9s %s\n' "rocq" "$(printf '%s' "$TOOLCHAIN" | tr '\n' ' ' | sed 's/  */ /g')"

echo
echo "== 2. run.sh's classification, driven with a ${PAD_BYTES}B output =="
# The needle IS present, so a correct condition leaves ok=1.  Pre-fix this answered 141, the
# leading `!` turned that into ok=0, and a mutant that WAS correctly refused got reported as
# NOT REFUSED -- a false alarm that fails the suite for the wrong reason.
want='declaration uses sorry'
LAST_OUT=$(big_with "$want"); ok=1
eval "$CLASSIFY"
[ "$ok" = 1 ] && note ok "present needle in a long output -> ok=1 (not inverted)" \
              || bad "present needle in a long output inverted to ok=0"
# Control: absent needle must still set ok=0, or the test above proves only that nothing runs.
LAST_OUT=$(head -c "$PAD_BYTES" /dev/zero | tr '\0' 'x'); ok=1
eval "$CLASSIFY"
[ "$ok" = 0 ] && note ok "absent needle -> ok=0 (the condition still detects a miss)" \
              || bad "absent needle left ok=1: the condition detects nothing"
# Control: an empty want is skipped, which is what the [ -n "$want" ] guard is for.
want=''; LAST_OUT=''; ok=1
eval "$CLASSIFY"
[ "$ok" = 1 ] && note ok "empty want -> skipped" || bad "an empty want was not skipped"

echo
echo "== 3. rocq/run.sh's toolchain refusal, driven with a ${PAD_BYTES}B output =="
# Both halves injected: the REFUSED line must be seen, and a DRIFT line must veto.  The file
# now sets pipefail, so the pre-fix pipe form would invert at this size and send a correct
# refusal down the else branch.
probe_toolchain () {   # $1 = dir_rc, $2 = the output -> prints taken-branch
  local dir_rc=$1
  local dir_out=$2
  local src="$TOOLCHAIN"$'\n'"  echo THEN; else echo ELSE; fi"
  ( set -u -o pipefail; eval "$src" ) 2>/dev/null | tail -1
}
r=$(probe_toolchain 2 "$(big_with 'REFUSED: toolchain missing')")
[ "$r" = THEN ] && note ok "exit 2 + REFUSED line, long output -> accepted" \
                || bad "a genuine toolchain refusal was not recognised (branch=$r)"
r=$(probe_toolchain 2 "$(big_with 'REFUSED: toolchain missing')"$'\nDRIFT: something changed')
[ "$r" = ELSE ] && note ok "a DRIFT line still vetoes it" || bad "the DRIFT veto was lost (branch=$r)"
r=$(probe_toolchain 1 "$(big_with 'REFUSED: toolchain missing')")
[ "$r" = ELSE ] && note ok "wrong exit code still rejected" || bad "exit 1 was accepted (branch=$r)"
r=$(probe_toolchain 2 "$(head -c 200 /dev/zero | tr '\0' 'x')")
[ "$r" = ELSE ] && note ok "no REFUSED line -> rejected" || bad "a missing REFUSED line was accepted (branch=$r)"

echo
echo "== 4. an INJECTED FAILING PRODUCER must fail its pipeline =="
# This is what pipefail buys, and what rocq/run.sh did not have.  The consumer succeeds in
# both cells; only the producer fails.
# `set +o pipefail` explicitly, not merely "don't set it": a subshell INHERITS the option from
# this script, which itself runs under pipefail, so the off cell silently ran with pipefail on
# and both cells agreed. A control that cannot differ from the case it controls is not a
# control -- it only looked like one because it passed.
inject () {
  ( set -u
    if [ "$1" = on ]; then set -o pipefail; else set +o pipefail; fi
    { echo hit; exit 3; } | grep -q hit )
  echo $?
}
a=$(inject on); b=$(inject off)
[ "$a" != 0 ] && note ok "with pipefail: a failing producer fails the pipeline (rc=$a)" \
              || bad "with pipefail a failing producer was masked (rc=$a)"
[ "$b" = 0 ]  && note ok "without pipefail: masked (rc=$b) -- which is why it was added" \
              || bad "the control is wrong: expected masking without pipefail, got rc=$b"
echo "  both scripts set pipefail: run.sh=$(grep -c 'set .*-o pipefail' "$RUN"), rocq/run.sh=$(grep -c 'set .*-o pipefail' "$RRUN")"
[ "$(grep -c 'set .*-o pipefail' "$RRUN")" -ge 1 ] || bad "rocq/run.sh no longer sets pipefail"

echo
echo "== 5. no CONDITION in this tree reads the status of such a pipeline =="
# The dynamic cases above cover the two sites that exist today.  This is what catches the
# THIRD one somebody adds next month.
#
# SCOPED TO CONDITION POSITIONS, and that scoping has a premise.  A display-only pipeline --
# `printf ... | head -5` to show a few lines before exiting -- can also lose its producer to
# SIGPIPE, but nothing reads its status, so nothing changes.  That is true only while no
# script here uses `set -e`, under which a 141 would abort the script.  So the premise is
# asserted below rather than assumed; if someone adds `set -e`, this test says so instead of
# quietly continuing to exclude the cases that would then matter.
#
# IT JOINS CONTINUATION LINES FIRST.  The previous version matched one line at a time, anchored
# on the keyword that opens the condition, and that missed run.sh's opam probe outright: the
# condition opened on a line with no pipeline on it and the pipeline sat on the continuation,
# so no anchor matched and reverting that site passed the whole suite (msg-impl's R5).  The
# vacuity control did not catch it either, because the two-line case it used had a pipeline on
# the FIRST line -- a control built on the easy side of the very dimension it was testing.
#
# AND IT READS THE SHELL, NOT LINES.  Joining on a trailing &&, ||, | or backslash still missed
# three shapes: a pipeline in a command substitution that spans lines, a condition that goes on
# inside an open quote or brace group (run.sh's `elif ... && ! {` is one), and a condition that
# does not open its line (`foo; if ...`).  So scan_shell lexes the file -- quotes, comments,
# heredocs, $(...) and ${...} nesting, paren and brace depth -- and a condition runs from its
# keyword, wherever a command starts, to the then/do at its own depth.  A substitution runs to
# its matching paren.  What the lexer cannot close (a quote, a heredoc, a case, a header with no
# then/do) is printed as an offender, so a script it cannot read fails here instead of passing
# unread.  Not recognised as heredocs: delimiters that do not start with a letter, _, a quote or
# a backslash (<<!, <<$D, <<1, << -EOF); there are none here, and digits stay out for `1 << 3`.
scan_shell () {  # $1 = cond: "line: condition" for each condition that reads an early-exiting
                 # pipeline; subst: "line: $(...)" for every command substitution, on one line.
                 # Both print "line: UNPARSED ..." for what never closes.
  LC_ALL=C awk -v mode="$1" '
    function trim(s){ sub(/^[[:space:]]+/,"",s); sub(/[[:space:]]+$/,"",s); return s }
    function text(a, b,   k, s) { s = ""; for (k = a; k <= b; k++) s = s C[k]; return s }
    function flat(s) { gsub(/[[:space:]]*\n[[:space:]]*/, " ", s); return trim(s) }
    function push(t, p) { top++; FT[top] = t; FB[top] = p; FD[top] = 0; FA[top] = 0 }
    function sub_open(i) { push("C", i); FA[top] = C[i + 2] == "("; cmd = 1; return i + 1 }
    function broken(what, p) {       # the lexer cannot close what opened at p: fail closed
      print LN[p] ": UNPARSED " what " opened here never closes"
      exit
    }
    function incase() { return nc > 0 && CF[nc] == top && CD[nc] == FD[top] }
    function quote(i, esc,   j) {    # i is on an opening single quote -> index of its closing one
      for (j = i + 1; j <= n; j++)
        if (esc && C[j] == "\\") j++; else if (C[j] == SQ) return j
      broken("quote", i)
    }
    function ticks(i,   j) {         # i is on an opening backtick -> index of its closing one
      for (j = i + 1; j <= n && C[j] != "`"; j++) if (C[j] == "\\") j++
      if (j > n) broken("backtick", i)
      return j
    }
    function heredocs(i,   d, j, k, line, strip) {  # i is on the newline ending their line
      while (nh > 0) {
        d = HD[1]; strip = HX[1]
        if (!HQ[1]) { push("H", i + 1); FH[top] = d; FX[top] = strip }
        for (j = 1; j < nh; j++) { HD[j] = HD[j + 1]; HX[j] = HX[j + 1]; HQ[j] = HQ[j + 1] }
        nh--
        if (FT[top] == "H") return i # an unquoted body expands $(...): lex it like a string
        do {                         # a quoted one is data: blank it
          if (i >= n) broken("heredoc " d, i)
          line = ""; for (j = i + 1; j <= n && C[j] != "\n"; j++) line = line C[j]
          if (strip) sub(/^\t+/, "", line)
          for (k = i + 1; k < j; k++) C[k] = " "
          i = j
        } while (line != d)
      }
      return i
    }
    function docend(i,   j, line) { # on a line start in an unquoted body: its delimiter line?
      line = ""; for (j = i; j <= n && C[j] != "\n"; j++) line = line C[j]
      if (FX[top]) sub(/^\t+/, "", line)
      return line == FH[top] ? j : 0
    }
    # then/do closes the innermost open header at this depth, and only the header is read: in
    # `if X; then printf ... | head -5; fi` the body is a display pipeline, not a condition.
    function close_header(i,   k) {
      for (k = nk; k >= 1; k--)
        if (KO[k] && KF[k] == top && KD[k] == FD[top]) {
          KO[k] = 0
          if (KT[k] == "c" && mode == "cond") check(KL[k], text(KS[k], i - 1))
          return
        }
    }
    function check(line, c) {
      c = flat(c); sub(/[;[:space:]]+$/, "", c)
      # Neutralise || and && first, or the second bar of `a || grep -q x` reads as a pipe.
      gsub(/\|\|/, " _OR_ ", c); gsub(/&&/, " _AND_ ", c)
      if (c ~ /\|[[:space:]]*(grep -[a-zA-Z]*[qm]|head|sed -n .*q)/) print line ": " c
    }
    function keyword(i,   w, j) {   # the reserved word starting at i, or ""
      w = ""; for (j = i; j <= n && C[j] ~ /[a-z]/; j++) w = w C[j]
      if (j <= n && C[j] !~ /[[:space:];&|()]/) return ""
      return w ~ /^(if|elif|while|until|for|select|then|do|else|fi|done|case|esac|in)$/ ? w : ""
    }
    { S = S $0 "\n" }
    END {
      SQ = sprintf("%c", 39)
      n = split(S, C, ""); ln = 1
      for (k = 1; k <= n; k++) { LN[k] = ln; if (C[k] == "\n") ln++ }
      top = 0; push("C", 1); cmd = 1
      for (i = 1; i <= n; i++) {
        ch = C[i]; t = FT[top]
        if (t == "H" && C[i - 1] == "\n" && (e = docend(i))) {
          # Lexed for its $(...), the body is data from here on, as a quoted one is: blank it, or
          # it sits between a | on the operator line and the reader after the delimiter.
          for (k = FB[top]; k < e; k++) if (C[k] != "\n") C[k] = " "
          top--; i = e; cmd = 1
          if (nh > 0) i = heredocs(i)
          continue
        }
        if (t != "C") {              # a double-quoted string, an unquoted heredoc body, or ${...}
          if (ch == "\\") i++
          else if (t == "D" && ch == "\"") top--
          else if (t == "P" && ch == "}") top--
          else if (t == "P" && ch == "\"") push("D", i)
          else if (t == "P" && ch == SQ && FT[top - 1] == "C") i = quote(i, 0)
          else if (ch == "`") i = ticks(i)
          else if (ch == "$" && C[i + 1] == "(") i = sub_open(i)
          else if (ch == "$" && C[i + 1] == "{") { push("P", i); i++ }
          continue
        }
        if (ch == "\n") { cmd = 1; if (nh > 0) i = heredocs(i); continue }
        if (ch == " " || ch == "\t") continue
        if (ch == "\\") { i++; if (C[i] != "\n") cmd = 0; continue }
        if (ch == "#" && (i == 1 || C[i - 1] ~ /[[:space:];&|()]/)) {
          for (; i <= n && C[i] != "\n"; i++) C[i] = " "
          i--; continue
        }
        if (ch == SQ) { i = quote(i, 0); cmd = 0; continue }
        if (ch == "$" && C[i + 1] == SQ) { i = quote(i + 1, 1); cmd = 0; continue }
        if (ch == "\"") { push("D", i); cmd = 0; continue }
        if (ch == "`") { i = ticks(i); cmd = 0; continue }
        if (ch == "$" && C[i + 1] == "(") { i = sub_open(i); continue }
        if (ch == "$" && C[i + 1] == "{") { push("P", i); i++; cmd = 0; continue }
        if (incase() && !CI[nc] && C[i - 1] ~ /[[:space:]]/ && keyword(i) == "in") {
          CI[nc] = 1; CP[nc] = 1; i++; continue               # case WORD in: a label follows
        }
        if (incase() && CP[nc]) {    # in a label, ( | and words are pattern text, up to its )
          if (ch == ")") { CP[nc] = 0; cmd = 1 }
          # esac starts a label only after whitespace, a ; or an arm terminator just read: an &
          # alone may be an escaped \& in the pattern, which leaves the & in C[].
          else if ((C[i - 1] ~ /[[:space:];]/ || i == LS[nc]) && keyword(i) == "esac") {
            nc--; cmd = 2; i += 3
          }
          continue
        }
        # A group opened where a command starts lets a reserved word follow its close (cmd 2):
        # `if (x) then`, `if { x; } then`.
        if (ch == "(" || ch == "{") { FD[top]++; GB[top, FD[top]] = cmd == 1; cmd = 1; continue }
        if (ch == ")") {
          if (incase()) { cmd = 1; continue }                 # a label it did not see open
          if (FD[top] > 0) { cmd = GB[top, FD[top]] ? 2 : 0; FD[top]--; continue }
          if (top == 1) { cmd = 1; continue }
          if (mode == "subst" && !FA[top]) print LN[FB[top]] ": " flat(text(FB[top], i))
          top--; cmd = 0; continue
        }
        if (ch == "}") {
          cmd = FD[top] > 0 && GB[top, FD[top]] ? 2 : 0
          if (FD[top] > 0) FD[top]--
          continue
        }
        if (ch == ";" && incase() && (C[i + 1] == ";" || C[i + 1] == "&")) {
          CP[nc] = 1; i++; if (C[i + 1] == "&") i++           # ;; ;& ;;& end an arm
          LS[nc] = i + 1                                      # and a label starts right here
          continue
        }
        if (ch == ";" || ch == "&" || ch == "|") { cmd = 1; continue }
        if (ch == "<" && C[i + 1] == "<") {
          if (C[i + 2] == "<") { i += 2; continue }       # a here-string
          j = i + 2; strip = 0; d = ""; q = 0
          if (C[j] == "-") { strip = 1; j++ }
          while (C[j] == " " || C[j] == "\t") j++
          if (C[j] !~ /[A-Za-z_\\"]/ && C[j] != SQ) { i++; continue }  # 1 << 2, not a heredoc
          for (; j <= n && C[j] !~ /[[:space:];&|<>()]/; j++)
            if (C[j] == "\\") { q = 1; d = d C[++j] }
            else if (C[j] == "\"" || C[j] == SQ) {             # <<"END X": the quotes hold spaces
              q = 1; for (qc = C[j++]; j <= n && C[j] != qc; j++) d = d C[j]
            } else d = d C[j]
          nh++; HD[nh] = d; HX[nh] = strip; HQ[nh] = q
          i = j - 1; continue
        }
        if (cmd == 1 && ch == "!" && C[i + 1] ~ /[[:space:]]/) continue
        w = cmd ? keyword(i) : ""
        if (cmd == 2 && w !~ /^(then|do|done|fi|else|elif|esac)$/) w = ""    # after a group closes
        if (w != "") {
          if (w ~ /^(if|elif|while|until|for|select)$/) {
            nk++; KO[nk] = 1; KF[nk] = top; KD[nk] = FD[top]; KS[nk] = i; KL[nk] = LN[i]
            KT[nk] = w ~ /^(for|select)$/ ? "loop" : "c"
            cmd = KT[nk] == "c"
          } else if (w == "then" || w == "do") { close_header(i); cmd = 1 }
          else if (w == "case") {
            nc++; CF[nc] = top; CD[nc] = FD[top]; CB[nc] = i; CI[nc] = 0; CP[nc] = 0; cmd = 0
          }
          else if (w == "esac") { if (nc > 0) nc--; cmd = 2 }
          else cmd = w == "fi" || w == "done" ? 2 : (w == "else" || w == "in")
          i += length(w) - 1; continue
        }
        cmd = 0
      }
      if (top > 1) broken(FT[top] == "D" ? "double quote" : FT[top] == "H" ? "heredoc" : \
                          FT[top] == "P" ? "${" : "$(", FB[top])
      if (nh > 0) broken("heredoc " HD[1], n)
      if (nc > 0) broken("case", CB[nc])   # an open case reads the rest as labels: never pass that
      for (k = 1; k <= nk; k++)
        if (mode == "cond" && KO[k] && KT[k] == "c")
          print KL[k] ": UNTERMINATED " flat(substr(text(KS[k], n), 1, 80))
    }
  ' "$2"
}
scan_conditions () { scan_shell cond "$1"; }
scan_substitutions () { scan_shell subst "$1"; }
offenders=0; display=0; scripts=0
while IFS= read -r f; do
  scripts=$((scripts + 1))
  while IFS= read -r hit; do
    [ -n "$hit" ] || continue
    echo "    ${f#"$HERE"/}:$hit"
    offenders=$((offenders + 1))
  done < <(scan_conditions "$f")
  d=$(grep -cE '(printf|echo|cat)[^|]*\|[[:space:]]*(head|grep -[a-zA-Z]*[qm])' "$f" || true)
  display=$((display + d))
  if grep -qE '^[[:space:]]*set [^#]*-e([^a-zA-Z]|$)' "$f"; then
    bad "${f#"$HERE"/} uses set -e, so display-only pipelines are no longer harmless here"
  fi
done < <(find "$HERE" -name '*.sh' ! -name 'pipefail-test.sh' | sort)
[ "$offenders" = 0 ] && note ok "0 condition-position pipelines across $scripts scripts" \
                     || bad "$offenders condition(s) above read the status of such a pipeline"
note info "$display display-only pipeline(s) left alone; no script sets -e, so their status is unread"

# 5b. COMMAND SUBSTITUTIONS, which are not conditions and so are not covered above.  A
# `X="$(printf ... | grep -m1 ...)"` cannot invert a decision today -- nothing reads its status
# -- but it is one `if [ $? -ne 0 ]` away from doing so, and reverting run.sh's DETAIL line was
# the one mutant the condition scan could not see.  Narrow on purpose: only a SHELL writer into
# an EARLY-EXITING reader.  rocq/setup.sh's `got=$(opam list ... | head -1)` has an external
# producer and stays unflagged, and the printf-into-sed/tail/cut substitutions in run.sh read
# to EOF, so neither can SIGPIPE.  The rule is matched against each substitution whole, as
# scan_shell joins it, so one that spans lines is read like one that does not.
SUBST_RULE='\$\(([^)]*[^|])?(printf|echo|cat)[^)|]*\|[[:space:]]*(grep -[a-zA-Z]*[qm]|head|sed -n .*q)'
subs=0
while IFS= read -r f; do
  while IFS= read -r hit; do
    [ -n "$hit" ] || continue
    echo "    ${f#"$HERE"/}:$hit"
    subs=$((subs + 1))
  done < <(scan_substitutions "$f" | grep -E -e "$SUBST_RULE" -e '^[0-9]+: UNPARSED ')
done < <(find "$HERE" -name '*.sh' ! -name 'pipefail-test.sh' | sort)
[ "$subs" = 0 ] && note ok "0 substitutions pipe a shell writer into an early-exiting reader" \
                || bad "$subs substitution(s) above do"

echo
echo "== 6. vacuity control: the check in 5 must FAIL on a reverted copy =="
# A static check that matches nothing passes forever.  Restore the old form in a scratch copy
# and require the same scan to flag it.
TMP=$(mktemp -d "${TMPDIR:-/tmp}/citv-pipefail.XXXXXXXX") || exit 2
trap 'rm -rf "$TMP"' EXIT
printf '%s\n' '#!/bin/bash' 'set -u -o pipefail' \
  'if [ -n "$want" ] && ! printf '"'"'%s\n'"'"' "$LAST_OUT" | grep -q -- "$want"; then ok=0; fi' \
  > "$TMP/reverted.sh"
n=$(scan_conditions "$TMP/reverted.sh" | grep -c . || true)
[ "$n" -ge 1 ] && note ok "the scan flags a reverted site ($n), so a clean scan means something" \
               || bad "the scan did NOT flag a reverted site: case 5 proves nothing"
# The two-line shape rocq/run.sh had: a pipeline on the first line AND on the continuation.
printf '%s\n' '#!/bin/bash' 'if [ $rc -eq 2 ] && printf "%s\n" "$o" | grep -q X &&' \
  '   ! printf "%s\n" "$o" | grep -q Y; then :; fi' > "$TMP/reverted2.sh"
n2=$(scan_conditions "$TMP/reverted2.sh" | grep -c . || true)
[ "$n2" = 1 ] && note ok "a two-line condition is flagged once, as one logical line" \
              || bad "the two-line condition gave $n2 hits, wanted 1"
# THE SHAPE THAT ESCAPED (msg-impl R5): the condition OPENS on a line with no pipeline on it,
# and the pipeline is only on the continuation. The old control used the easy variant above,
# where the first line already matched, so it passed while this one walked through.
printf '%s\n' '#!/bin/bash' 'if command -v opam >/dev/null 2>&1 &&' \
  '   opam switch list --short 2>/dev/null | grep -qxF "$X"; then :; fi' > "$TMP/reverted3.sh"
n3=$(scan_conditions "$TMP/reverted3.sh" | grep -c . || true)
[ "$n3" = 1 ] && note ok "a pipeline on the CONTINUATION line alone is flagged ($n3)" \
              || bad "R5 shape escapes the scan ($n3 flagged, wanted 1)"
# Backslash continuation, the third way to spell the same thing.
printf '%s\n' '#!/bin/bash' 'if [ -n "$a" ] \' '   && printf "%s\n" "$b" | head -1; then :; fi' \
  > "$TMP/reverted4.sh"
n4=$(scan_conditions "$TMP/reverted4.sh" | grep -c . || true)
[ "$n4" = 1 ] && note ok "a backslash continuation is flagged ($n4)" \
              || bad "a backslash-continued condition escapes the scan ($n4 flagged, wanted 1)"
# FALSE-POSITIVE controls. A scan that flags everything would pass all of the above.
printf '%s\n' '#!/bin/bash' \
  'if [ -n "$w" ] && ! grep -q -- "$w" <<<"$O"; then :; fi' \
  'if true; then printf "%s\n" "$x" | head -5; fi' \
  'D=$(printf "%s\n" "$x" | grep -m1 E | cut -c1-5)' \
  'if [ -f x ] || grep -q y z; then :; fi' > "$TMP/clean.sh"
n5=$(scan_conditions "$TMP/clean.sh" | grep -c . || true)
[ "$n5" = 0 ] && note ok "0 false positives on here-string, body-display, substitution and ||" \
              || bad "$n5 false positive(s) on shapes that are safe"
# And the substitution rule from 5b, both directions.
printf '%s\n' '#!/bin/bash' 'D="$(printf "%s\n" "$o" | grep -m1 -E "^E" | cut -c1-70)"' > "$TMP/sub-bad.sh"
printf '%s\n' '#!/bin/bash' 'g=$(opam list --short 2>/dev/null | head -1)' \
  'D="$(printf "%s\n" "$o" | sed -n "s/^x//p")"' 'h="$(grep -m1 E <<<"$o" | cut -c1-9)"' > "$TMP/sub-ok.sh"
nb=$(scan_substitutions "$TMP/sub-bad.sh" | grep -cE "$SUBST_RULE" || true)
no=$(scan_substitutions "$TMP/sub-ok.sh" | grep -cE "$SUBST_RULE" || true)
[ "$nb" = 1 ] && note ok "the substitution rule flags a reverted DETAIL line" \
              || bad "the substitution rule missed a reverted DETAIL line ($nb)"
[ "$no" = 0 ] && note ok "and not an external producer, a read-to-EOF consumer, or a here-string" \
              || bad "the substitution rule has $no false positive(s)"

echo
echo "== 7. the three shapes the line-joining scan missed: each mutant flagged AND wrong =="
# Flagging a mutant shows the scan can see the shape, not that the shape is a bug.  So each
# mutant is also RUN, on a producer that prints the needle and then fails.  With pipefail
# explicitly OFF -- a subshell would otherwise inherit this script's -- the pipe form takes the
# branch anyway, which is the masking bug; with it on, it does not.  The fixed form captures
# first and greps a here-string: clean to the scan, and right in both settings.
verdict () {   # $1 = on|off, $2 = fixture -> the branch it took
  ( if [ "$1" = on ]; then set -o pipefail; else set +o pipefail; fi
    . "$2" ) 2>/dev/null | tail -1
}
FC='^[0-9]+: (UNPARSED|UNTERMINATED) '
hits () {      # $1 = cond|subst, $2 = file -> offending conditions or rule-matching substitutions
  if [ "$1" = subst ]; then scan_substitutions "$2" | grep -cE "$SUBST_RULE"
  else scan_conditions "$2" | grep -vcE "$FC"; fi
}
# Counted apart, or a fail-closed line in a fixture meant to be readable could stand in for a hit
# the scan missed (an esac it fails to read leaves the case open: UNPARSED case, one line).
unread () {    # $1 = file -> lines either scan could not close
  { scan_conditions "$1"; scan_substitutions "$1"; } | grep -cE "$FC"
}
pair () {      # $1 = fixture stem, $2 = cond|subst, $3 = the shape
  local got
  got="$(hits "$2" "$TMP/$1-mut.sh")/$(hits "$2" "$TMP/$1-fix.sh")"
  got="$got/$(unread "$TMP/$1-mut.sh")$(unread "$TMP/$1-fix.sh")"
  got="$got/$(verdict off "$TMP/$1-mut.sh")/$(verdict on "$TMP/$1-mut.sh")"
  got="$got/$(verdict off "$TMP/$1-fix.sh")/$(verdict on "$TMP/$1-fix.sh")"
  [ "$got" = 1/0/00/TAKEN/NOT/NOT/NOT ] && note ok "$3" \
    || bad "$3: got $got; wanted 1/0/00/TAKEN/NOT/NOT/NOT (hits, unread, off/on mut, off/on fix)"
}
cat > "$TMP/s1-mut.sh" <<'EOF'
v="$({ printf '%s\n' hit; exit 3; } |
     grep -m1 hit)"
if [ $? -eq 0 ]; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s1-fix.sh" <<'EOF'
out="$({ printf '%s\n' hit; exit 3; })"
rc=$?
v="$(grep -m1 hit <<<"$out" |
     cut -c1-3)"
if [ $rc -eq 0 ]; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s2q-mut.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
if produce "first line
hit" | grep -q hit; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s2q-fix.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
if out=$(produce "first line
hit") && grep -q hit <<<"$out"; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s2b-mut.sh" <<'EOF'
if {
  printf '%s\n' hit
  exit 3
} | grep -q hit; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s2b-fix.sh" <<'EOF'
if out=$({
  printf '%s\n' hit
  exit 3
}) && grep -q hit <<<"$out"; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s3-mut.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
want=hit; if produce hit | grep -q "$want"; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/s3-fix.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
want=hit; if out=$(produce hit) && grep -q "$want" <<<"$out"; then echo TAKEN; else echo NOT; fi
EOF
# Review r1: a pipeline that goes on past an UNQUOTED heredoc body (its text used to stay between
# the | and the reader), and a condition after a case label opened with its optional (.
cat > "$TMP/hd-mut.sh" <<'EOF'
produce () { cat; return 3; }
if produce <<END |
hit
END
grep -q hit; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/hd-fix.sh" <<'EOF'
produce () { cat; return 3; }
if out=$(produce <<END
hit
END
) && grep -q hit <<<"$out"; then echo TAKEN; else echo NOT; fi
EOF
cat > "$TMP/cs-mut.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
case x in (x) if produce hit | grep -q hit
  then echo TAKEN; else echo NOT; fi ;; esac
EOF
cat > "$TMP/cs-fix.sh" <<'EOF'
produce () { printf '%s\n' "$@"; return 3; }
case x in (x) if out=$(produce hit) && grep -q hit <<<"$out"
  then echo TAKEN; else echo NOT; fi ;; esac
EOF
pair s1 subst "1: a pipeline in a command substitution that spans lines"
pair s2q cond "2: a condition that goes on inside an open quote"
pair s2b cond "2: a condition that goes on inside an open brace group"
pair s3 cond "3: a condition after foo; on the same line"
pair hd cond "1/2: a pipeline that goes on past an unquoted heredoc body"
pair cs cond "3: a condition after a case label opened with ( on the same line"
# The other spellings of each shape, and safe code the wider reach must still leave alone.
cat > "$TMP/s1-var.sh" <<'EOF'
a=$(
  printf '%s\n' "$o" | head -1
)
b="$(echo "$o" \
     | grep -q x)"
c=$(cat <<END |
$o
END
    head -1)
EOF
cat > "$TMP/cs-var.sh" <<'EOF'
case $x in
  (a) if produce x | grep -q x; then :; fi ;;
  (b|c) while produce y | head -1; do :; done ;;
esac
if (produce x | grep -q x) then :; fi
case $x in a) :;& (b) if produce x | grep -q x; then :; fi ;;& (c) :;;&esac
if produce x | head -1; then :; fi
EOF
# An escaped \& before esac in a label is pattern text, not an arm end (review r3).
cat > "$TMP/esc-amp.sh" <<'EOF'
out="$(
  case '&esac' in
    \&esac)
      :; if { printf '%s\n' hit; exit 3; } | grep -q hit; then
        printf '%s\n' TAKEN
      else
        printf '%s\n' NOT
      fi
      ;;
  esac
)"
printf '%s\n' "$out"
EOF
cat > "$TMP/s2-var.sh" <<'EOF'
if [ -n "$a" ] && produce 'one
two' | grep -q two; then :; fi
if [ -n "$a" ] && ! {
  produce one
  produce two
} | head -1; then :; fi
while (
  produce one
) | grep -q one; do :; done
EOF
cat > "$TMP/s3-var.sh" <<'EOF'
true && if produce x | grep -q x; then :; fi
if true; then if produce x | head -1; then :; fi; fi
{ while produce x | grep -q x; do :; done; }
EOF
cat > "$TMP/fp-ok.sh" <<'EOF'
# a comment that mentions if x | grep -q y; then, and an apostrophe: it's fine
msg='if a | grep -q b; then'
cat <<'DOC'
if a | grep -q b; then it's a heredoc body, not code
DOC
if [ -n "$a" ] && ! {
  if [ "$b" = x ]; then produce one; else produce two; fi
}; then :; fi
x=1; if grep -q y <<<"$x"; then printf '%s\n' "$x" | head -5; fi
case $x in
  a) if [ -f z ]; then :; fi ;;
  b|c) printf '%s\n' "$x" | head -1 ;;
esac
for f in a b; do printf '%s\n' "$f" | head -1; done
d="$(python3 -c 'import sys
print(sys.argv[1])' "$x" | cut -c1-9)"
n=$(( 1 << 3 )); e="${x:-'q'}"
if (true) then :; fi
if { true; } then :; fi
while (false) do :; done
case $x in if) :;; (while) :;; esac
cat <<'END X'
if a | grep -q b; then
END X
EOF
while read -r stem kind want what; do
  n=$(hits "$kind" "$TMP/$stem.sh"); u=$(unread "$TMP/$stem.sh")
  [ "$n/$u" = "$want/0" ] && note ok "$what ($n)" \
    || bad "$what: $n hit(s) and $u unread line(s), wanted $want and 0"
done <<'EOF'
s1-var subst 3 1, spelled $( on its own line, with a backslash continuation, past a heredoc body
s2-var cond 3 2, spelled with a single quote, a negated group and a subshell
s3-var cond 3 3, spelled after &&, nested in a one-line body and inside a group
cs-var cond 5 3, after (a), (b|c) and post-;& labels, in if (...) then, and after ;;&esac
esc-amp cond 1 3, in an arm whose label is \&esac (an escaped & is not an arm end)
fp-ok cond 0 no false positive on comments, strings, heredocs, case labels, arms and bodies
fp-ok subst 0 nor on a multi-line substitution with an external producer
EOF
# FAIL CLOSED: what the lexer cannot read is an offender, never a clean pass.
printf '%s\n' '#!/bin/bash' 'if [ -n "$a" ]; then' "  echo 'unclosed" 'fi' > "$TMP/broken1.sh"
printf '%s\n' '#!/bin/bash' 'if true' 'fi' > "$TMP/broken2.sh"
# A case it opens and never closes (here a bare `case` in an array) would read the rest as labels.
printf '%s\n' '#!/bin/bash' 'arr=(case x)' 'for f in a; do :; done' \
  'if printf x | grep -q x; then :; fi' > "$TMP/broken3.sh"
nu=$(scan_conditions "$TMP/broken1.sh" | grep -c ': UNPARSED quote' || true)
ns=$(scan_substitutions "$TMP/broken1.sh" | grep -c ': UNPARSED quote' || true)
nt=$(scan_conditions "$TMP/broken2.sh" | grep -c ': UNTERMINATED if' || true)
nk=$(scan_conditions "$TMP/broken3.sh" | grep -c ': UNPARSED case' || true)
[ "$nu/$ns/$nt/$nk" = 1/1/1/1 ] \
  && note ok "an unclosed quote (both scans), a header with no then, an open case: offenders" \
  || bad "an unreadable script passed (quote $nu/$ns, header $nt, case $nk; wanted 1/1/1/1)"

echo
if [ $fails -eq 0 ]; then
  echo "RESULT: PASS (every condition fails closed, and the scan that proves it is not vacuous)"
  exit 0
fi
echo "RESULT: FAIL -- $fails check(s) did not behave"
exit 1
