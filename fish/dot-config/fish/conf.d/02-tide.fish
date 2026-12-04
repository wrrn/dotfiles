# Tide prompt.
#
# Tide keeps ~160 settings in universal variables, so instead of listing them
# here, this file stores the wizard answers and replays them with
# `tide configure --auto` whenever they change (or on a machine that has never
# run the wizard: Nix installs Tide without firing Fisher's install event, so
# nothing else would create the variables).
#
# To change the base look, run `tide configure`, pick options, choose
# "Exit and print the config you just generated", and paste the flags here.
set -l tide_options \
    --style=Lean \
    --prompt_colors='True color' \
    --show_time='24-hour format' \
    --lean_prompt_height='Two lines' \
    --prompt_connection=Dotted \
    --prompt_connection_andor_frame_color=Darkest \
    --prompt_spacing=Sparse \
    --icons='Few icons' \
    --transient=Yes

if status is-interactive; and test "$_tide_conf_options" != "$tide_options"
    tide configure --auto $tide_options >/dev/null
    set -U _tide_conf_options $tide_options
end

# Tweaks on top of the wizard go below, as globals so they override the
# universal variables. No `status is-interactive` guard: Tide renders the
# prompt in a non-interactive background `fish -c`, which must see them too.
#
# set -g tide_left_prompt_items pwd jj git newline character
