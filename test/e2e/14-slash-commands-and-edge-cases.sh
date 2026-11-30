# Slash commands and input edge cases: /help, /features, /guardrail,
# unknown slash commands, and empty/whitespace submissions.
. "$(dirname "$0")/lib.sh"

launch_tui
expect_visible "badb microharness" 20000

# Empty and whitespace-only submissions in chat mode are no-ops.
submit_line ""
submit_line "   "
expect_visible "❯" 3000

# /help renders command help (bottom lines stay visible in 40-row terminal).
submit_line "/help"
expect_visible "/quit" 5000

# /features lists registered tools/features.
submit_line "/features"
expect_visible "read_file" 5000

# /guardrail status, valid level change, and invalid level edge case.
submit_line "/guardrail"
expect_visible "cautious" 5000
submit_line "/guardrail strict"
expect_visible "strict" 5000
submit_line "/guardrail invalid-level-e2e"
expect_visible "Usage:" 5000

# Unknown slash command reports an error without crashing the TUI.
submit_line "/zzunknowncmd"
expect_visible "Unknown command" 5000
expect_visible "❯" 3000

finish
