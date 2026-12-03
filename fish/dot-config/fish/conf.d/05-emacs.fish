# set -x EMACS_VTERM_PATH ~/.config/emacs/straight/build/vterm

# if [ "$INSIDE_EMACS" = vterm ] && [ -n $EMACS_VTERM_PATH ] && [ -f {$EMACS_VTERM_PATH}/etc/emacs-vterm.fish ]
#     source {$EMACS_VTERM_PATH}/etc/emacs-vterm.fish
# end

# if [ "$INSIDE_EMACS" = vterm ] || string match -q -- "*eat" "$INSIDE_EMACS"
#    set -x EDITOR emacsclient
# else if string match -q -- '*kitty' $TERM
#     set -x EDITOR {$HOME}/.local/bin/kitty.emacs
# else
#     set -x EDITOR 'emacsclient -nw'
# end

# Inside ghostel, Emacs sets EDITOR when it starts the shell.  Over
# ssh from a ghostel (INSIDE_EMACS arrives through SendEnv/AcceptEnv),
# that Emacs is on another machine and emacsclient here can't reach
# it, so ask it through the terminal instead.  Over TRAMP, INSIDE_EMACS
# becomes "ghostel,tramp:VERSION", hence the glob.
if string match -q 'ghostel*' -- "$INSIDE_EMACS"
    if set -q SSH_CONNECTION
        set -x EDITOR ghostel-editor
    end
else
    set -x EDITOR 'emacsclient -nw'
end
