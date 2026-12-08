function osc52
    read -l input
    set input (string join '' $input)
    set b64 (printf "%s" "$input" | base64 | tr -d '\n')
    printf '\e]52;c;%s\a' "$b64"
end
