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

# Over ssh, leave edit requests for an Emacs connected to this host
# over tramp-rpc; emacs-remote-editor falls back to emacsclient -nw
# when none answers.  Inside a local ghostel, Emacs sets EDITOR when it
# starts the shell.  Over TRAMP, INSIDE_EMACS is "ghostel,tramp:VERSION",
# hence the glob.
if set -q SSH_CONNECTION
    set -x EDITOR emacs-remote-editor
else if not string match -q 'ghostel*' -- "$INSIDE_EMACS"
    set -x EDITOR 'emacsclient -nw'
end
