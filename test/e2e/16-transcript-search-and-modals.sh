# Transcript search (Ctrl+F), secondary modals (/skills, /agents),
# and /theme valid/invalid edge cases.
. "$(dirname "$0")/lib.sh"

launch_tui
expect_visible "badb microharness" 20000

# Emit a unique marker via shell mode, then search for it with Ctrl+F.
press '!'
submit_line "echo needle-e2e-marker"
expect_visible "needle-e2e-marker" 10000
press Backspace
expect_visible "^↑/^↓ select" 5000

press ctrl+f
expect_visible "Find:" 5000
submit_line "needle-e2e-marker"
expect_visible "needle-e2e-marker" 5000
press Escape
expect_hidden "Find:" 3000

# /theme valid + invalid theme edge case.
submit_line "/theme badb-dark"
expect_visible "UI theme set to" 5000
submit_line "/theme nonexistent-e2e-theme"
expect_visible "Unknown theme" 5000

# /skills opens Knowledge Browser modal, Escape closes it.
submit_line "/skills"
expect_visible "Skills" 5000
press Escape
expect_hidden "Knowledge Browser" 3000

# /agents opens Agent Monitor modal, Escape closes it.
submit_line "/agents"
expect_visible "Agent" 5000
press Escape
expect_hidden "Agent Monitor" 3000

finish
