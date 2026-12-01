function edit -d "Edit file in Emacs"
    if test "$INSIDE_EMACS" = "ghostel"
        ghostel_cmd find-file $argv
    else
        emacsclient -q -n -a "emacs" $argv &; disown
    end
end
