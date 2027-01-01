---
name: "audit-rewriter-prompt"
description: "Audit the pilish-speak rewriter prompt against real session replies: sample assistant replies from pi session histories, transcribe them through the current prompt, compare for fluff (memory narration, trivial operations, over/under-pruning) before and after prompt changes. Use when changing pilish-speak--prompt or investigating bad spoken output."
version: 3
created: "2027-01-01"
updated: "2027-01-01"
---
## When to Use
Use when editing the rewriter system prompt (pilish-speak--prompt in pilish-speak.el; behavior, not a custom), when the user reports the spoken reply narrating fluff, or to verify a prompt change actually changed behavior. The prompt is behavioral: edits are only done when sample transcripts before/after agree on the fix.

## Procedure
1. Sample real replies: python over ~/.pi/agent/sessions/*/*.jsonl (newest ~25 files); records with type=message, message.role=assistant; join text blocks from the content list; keep 300-1800 chars, skip anything containing ``` (fenced code makes the audit noisier); dedupe on first 80 chars; take ~10 spread evenly. Write to /tmp/ps-audit/originals.txt with '===== SAMPLE N' separators. For a SPECIFIC incident reply the user quotes, locate it instead by grepping the session jsonl for a phrase from it and dumping that record's text block(s) verbatim -- random sampling will miss long (>1800 char) replies.
2. Transcribe with the CURRENT prompt via batch (never the live Emacs): emacs -q --batch -L . -L ../elsay -l pilish-speak -l <loopfile>; in the loopfile set elsay-provider-url and elsay-rewrite-model, then call elsay-rewrite with on-chunk pushing to a list, spin with accept-process-output until on-done; write each rewrite to /tmp/ps-audit/rewrite-NN.txt. ~4s/sample warm. Write the loop to a file, not an elisp-run heredoc: multi-line loops in heredocs are paren-count traps the checker rejects for free.
3. Audit rewrite vs original per sample: fluff that survived (memory/notes narration, task ids, sync mechanics, trivial 'let me check X' steps), substance that was wrongly dropped (open verifications, findings), and command/path leakage. Surface findings with exact quotes to the user BEFORE changing the prompt when asked.
4. Apply the prompt edit; re-run only the flagged samples into v2-NN.txt/v3-NN.txt... and grep for the exact fluff strings (e.g. grep -io 'first tool|test helpers') plus guard phrases that must survive (grep -io counts).
5. If rule WORDING fails to converge after two attempts, add a worked few-shot EXAMPLE at the end of the prompt (Input: "..." / Spoken: "...") shaped like the failure; examples move qwen3_8-flash where three reworded bullets did not. Check sibling rules for conflicts: 'say short bullet lists' actively encouraged the tour the artifact rule was trying to cut -- carve out exceptions explicitly.
6. Priority tiers matter: the model keeps fluff if a later 'keep substance' rule outranks the prune rule. Place prune rules above it and state 'deleting these is never a loss of substance'.
7. Commit with before/after evidence; reload live Emacs with (load (find-library-name "pilish-speak") t t) and rm -f *.elc.
## Pitfalls
- The rewriter prompt is one Elisp string: quotes inside it are \" escapes. The edit tool (JSON params) and python both tend to produce \\" (literal backslash + string terminator), which byte-compiles WRONG or silently truncates. After any edit touching quoted example text in the prompt, verify by reading the parsed string at runtime: elisp-run (substring pilish-speak--prompt (- (length it) 320)) -- not by grepping the file.
- The 300-1800 char sampling filter excludes exactly the long tour replies most likely to misbehave; incident reports need targeted grep, not sampling.
- Recover incident transcripts from session JSONL (rg the user prompt under ~/.pi/agent/sessions/), never synthesize lookalikes: a hand-written "same shape" reply may fail to fire while the real one fires 3/3 (explanation-meta bug).
- Pure-explanation replies get converted into meta-reports ("I explain how X... I then summarize a table...") when artifact rules match the shape "explains what X is or does". Guard-clause wording alone failed 3/3; a worked example shaped like the failure fixed it 0/3.
## Verification
1. Fluff strings absent from all re-transcribed flagged samples (grep -o returns nothing).
2. At least one guard case (open verification narration, quoted material, findings) still present in output.
3. pilish-speak--prompt contains the new text in the live Emacs (string-search check).