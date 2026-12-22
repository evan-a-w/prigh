The backend going away and coming back, and switching sessions meanwhile.
Each command runs one scenario from harness.sh in a fresh tmux session and
prints the captured panes.

  $ bash ./harness.sh reconnect
  === after the backend was killed
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ before
    faux reply
  ───────────────────────────────────────────────────────────────────── reconnected to the backend ───
  >
  $TMP/cwd  DeepSeek V4.1 Flash  think:default  mode:auto  ctx:0.0%/1.0M  $0.00
  === prompt works again
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ before
    faux reply
  
  ▌ after
    faux reply
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  >
  $TMP/cwd  DeepSeek V4.1 Flash  think:default  mode:auto  ctx:0.0%/1.0M  $0.00
  $ bash ./harness.sh reconnect_dialog
  === typing the reason
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ go
    asking
  … bash $ make deploy
  ┌─ Why not? (the model sees it) ───────────────────────────────────────────────────────────────────┐
  │ Run bash: make deploy?                                                                           │
  │ › not on a Fri                                                                                   │
  └──────────────────────────────────────────────────────────────────────────────────────────────────┘
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  >
  DeepSeek V4.1 Flash  think:default  mode:ask  ctx:0.0%/1.0M  $0.00  Enter denies · Esc goes back
  === reconnected: the dialog closed
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ go
    asking
  … bash $ make deploy
  ───────────────────────────────────────────────────────────────────── reconnected to the backend ───
  >
  $TMP/cwd  DeepSeek V4.1 Flash  think:default  mode:ask  ctx:0.0%/1.0M  $0.00
  $ bash ./harness.sh switch_pending
  === the picker, a confirmation waiting behind it
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ go
    waiting
  ✓ bash $ timeout 30 bash wait-for-picker
    now
  … bash $ rm -rf build
  Sessions  (2)  Alt+A (un)archives · Alt+D deletes archived · Ctrl+N named · Alt+T (un)pins
  /
   * ▶ (unnamed) ∣ <time> ∣ 4 msgs ∣ go   $TMP/cwd
  ▸  (unnamed) ∣ <time> ∣ 2 msgs ∣ hello  $TMP/cwd
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  >
  DeepSeek V4.1 Flash  mode:ask  to answer:1  Enter switches · Tab marks · Ctrl+D deletes · Esc closes
  === switched: no dialog from the other session
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ hello
    in the first session
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  >
  $TMP/cwd  DeepSeek V4.1 Flash  think:default  mode:ask  ctx:0.0%/1.0M  $0.00
  === back: its confirmation again
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ go
    waiting
  ✓ bash $ timeout 30 bash wait-for-picker
    now
  … bash $ rm -rf build
  ┌─ Confirm ────────────────────────────────────────────────────────────────────────────────────────┐
  │ Run bash: rm -rf build?                                                                          │
  │ y  allow once                                                                                    │
  │ a  always allow bash(rm:*) this session                                                          │
  │ n  deny                                                                                          │
  │ r  deny, saying why                                                                              │
  └──────────────────────────────────────────────────────────────────────────────────────────────────┘
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  ?
  DeepSeek V4.1 Flash  think:default  mode:ask  view:normal  ctx:0.0%/1.0M  $0.00  confirm: y/a/n/r
  === answered
    prigh in $TMP/cwd · /help · Esc aborts · Ctrl+C twice quits
  
  ▢ Using prigh-tui
  ▌ go
    waiting
  ✓ bash $ timeout 30 bash wait-for-picker
    now
  ✓ bash $ rm -rf build
    allowed bash
    all done
  ────────────────────────────────────────────────────────────────────────────────────────────────────
  >
  $TMP/cwd  DeepSeek V4.1 Flash  think:default  mode:ask  ctx:0.0%/1.0M  $0.00
