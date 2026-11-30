# Shell and Scheme mode edge cases: failing shell commands, Scheme
# syntax/runtime errors, and state persistence across evaluations.
. "$(dirname "$0")/lib.sh"

launch_tui
expect_visible "badb microharness" 20000

# Shell mode: failing command renders output & non-zero exit without crashing.
press '!'
expect_visible "enter:run · backspace:back to chat" 5000
submit_line "echo badb-shell-fail && false"
expect_visible "badb-shell-fail" 10000
press Backspace
expect_visible "^↑/^↓ select" 5000

# Scheme mode: runtime error (division by zero) is caught cleanly.
press '('
expect_visible "enter:eval · backspace:back to chat" 5000
submit_line "/ 1 0)"
expect_visible "Error" 10000
press Backspace
expect_visible "^↑/^↓ select" 5000

# Scheme mode: unbalanced expression is caught cleanly.
press '('
submit_line "car"
expect_visible "Error" 10000
press Backspace
expect_visible "^↑/^↓ select" 5000

# Scheme mode: definitions persist across evaluations.
press '('
submit_line "define e2e-persist-val 21)"
expect_visible "unspecified" 10000
press Backspace
expect_visible "^↑/^↓ select" 5000
press '('
submit_line "* e2e-persist-val 2)"
expect_visible "=> 42" 10000

press Backspace
expect_visible "^↑/^↓ select" 5000

finish
