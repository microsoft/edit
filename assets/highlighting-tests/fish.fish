#!/usr/bin/env fish

# Numbers
42 -7 3.14 .5 1e10 1.5e-3 0xFF 0777
true false

# Strings
echo 'it\'s a trap'
echo "hello $USER {$HOME} $argv[2..-1] $$ref[1] $(whoami)"
echo "escaped \$ and \" and \\"
echo "legacy subshell: "(whoami)

# Escape sequences and line continuation
echo \x41 \U0001F600 \e\[1m \cA \n \# \$ escaped\ space
set long_value one \
    two

# Multi-line strings
echo 'first
# still quoted'; true
echo "first\
continued $USER"; false
echo 'backslash at EOL is literal: \
still quoted'; true

# Command substitution
set modern $(date +%Y-%m-%d)
echo (echo (echo nested (math 1 + 2))) 3
echo (pwd) test
echo (printf '%s\n' a b c)[2]

# Comments
echo foo#bar a=#b
echo foo # trailing comment
echo "# not a comment" '# not a comment' \# not a comment

# Words that aren't numbers
ls python3.11 file-2.txt v1.2.3 {1,2} %1 $argv[1] -la --scale=4

# Control flow
if test -f /etc/passwd
    echo "exists"
else if not test -d /tmp
    echo "neither"
end

for i in (seq 3)
    continue
end

while true
    break
end

switch $argv[1]
    case '*.txt' '*.md'
        echo "text file"
    case '*'
        return 1
end

begin; echo one; echo two; end | string upper
time ls -la

# Redirections
echo "out" > /dev/null 2>> /tmp/err
echo "dup" 2>&1 >&2 &> /dev/null >? /tmp/maybe
cat <&3

# Pipelines and logical operators
echo hello &| string upper
echo hello 2>| string upper
ls && echo ok || echo fail
ls; and echo ok; or echo fail
sleep 10 &

# Keywords
set -gx PATH /usr/local/bin $PATH
abbr -a gco 'git checkout'
alias ll='ls -la'
source /dev/null
command ls
builtin echo
exec /bin/true
argparse 'h/help' 'n/name=' -- $argv

# Functions
function greet --description 'A described function' --argument-names who
    test -n "$who"; or set who world
    echo "Hello, $who"
end

function my-func --on-event fish_exit
    printf '%s> ' (prompt_pwd)
end