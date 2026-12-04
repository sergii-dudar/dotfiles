# Define ANSI escape codes for colors
BLACK='\033[0;30m'
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
BLUE='\033[0;34m'
MAGENTA='\033[0;35m'
CYAN='\033[0;36m'
BOLD='\033[1m'
BOLD_BLUE='\033[1;34m'
BOLD_YELLOW='\033[1;33m'
UNDERLINE='\033[4m'
RESET='\033[0m' # Reset color to default

# function ansi_color() {
#     local ansi_color_num="$1"
#     echo '\033[38;5;'"$ansi_color_num"'m'
# }
#
# function ansi_bold_color() {
#     local ansi_color_num="$1"
#     echo '\033[1;38;5;'"$ansi_color_num"'m'
# }

# OS_TYPE=$(uname)
# same values as `uname`, without starting a process
case "$OSTYPE" in
    darwin*) OS_TYPE="Darwin" ;;
    linux*) OS_TYPE="Linux" ;;
    *) OS_TYPE=$(uname) ;;
esac
function isMacOs() {
    if [[ "$OS_TYPE" == "Darwin" ]]; then
        #echo "current is MacOs..."
        return 0  # true
    else
        #echo "current is Linux..."
        return 1  # false
    fi
}

# case "$XDG_SESSION_TYPE" in
#     wayland)
#         # echo "Running on Wayland"
#         ;;
#     x11)
#         # 200 → Delay before key repeat starts (in milliseconds).
#         # 50 → Repeat rate (keys per second).
#         xset r rate 200 30
#         ;;
#     *)
#         # echo "Unknown session type"
#         ;;
# esac

# function getLogLevel() {
#     if [[ "$1" == "--help" || "$1" == "-h" ]]; then
#         cat << EOF
# getLogLevel [PORT1,PORT2...] [package]
# EOF
#         return 0
#     fi
#
#     ports=(${(@s:,:)1})
#     for port in "${ports[@]}"; do
#         curl --silent --request GET \
    #             --url "http://localhost:$port/actuator/loggers/$2"
#     done
# }
#
# function changeLogLevel() {
#     if [[ "$1" == "--help" || "$1" == "-h" ]]; then
#         cat << EOF
# changeLogLevel [PORT1,PORT2...] [package] [LOG LEVEL]
# EOF
#         return 0
#     fi
#
#     ports=(${(@s:,:)1})
#     for port in "${ports[@]}"; do
#
#         curl --request POST \
    #             --url "http://localhost:$port/actuator/loggers/$2" \
    #             --header 'Content-Type: application/json' \
    #             --data "{
#                 \"configuredLevel\": \"$3\"
#         }"
#         echo -e ">>>> $port: Level to package: ${BOLD_BLUE}\"$2\"${RESET} successfully change to ${BOLD_YELLOW}\"$3\"${RESET}"
#         echo -e ">>>> $port: Actual level of package: ${BOLD_BLUE}\"$2\"${RESET} is: ${BOLD_YELLOW}$(getLogLevel $port "$2")${RESET}"
#     done
# }
#
# function getLogLevel8091() {
#     if [[ "$1" == "--help" || "$1" == "-h" ]]; then
#         cat << EOF
# getLogLevel8091 [package]
# EOF
#         return 0
#     fi
#
#     getLogLevel 8091 "$1"
# }
#
# function changeLogLevel8091() {
#     if [[ "$1" == "--help" || "$1" == "-h" ]]; then
#         cat << EOF
# changeLogLevel8091 [package] [LOG LEVEL]
# EOF
#         return 0
#     fi
#
#     changeLogLevel 8091 "$1" "$2"
# }

#function iterm() {
#    osascript -e 'tell application "iTerm2" to create window with default profile'
#}

#function idea() {
#    if isMacOs; then
#        '/Applications/IntelliJ IDEA.app/Contents/MacOS/idea'
#    else
#        intellij-idea-ultimate "$1" > /dev/null 2>&1 &
#    fi
#}

function s_restart() {
    sudo systemctl restart "$1"
}

function s_status() {
    sudo systemctl status "$1"
}

# function topCommands() {
#     history | awk 'BEGIN {FS="[ \t]+|\\|"} {print $3}' | sort | uniq -c | sort -nr | head -$1
# }

# function copy_file() {
#     if isMacOs; then
#         # brew install findutils
#         # brew install coreutils
#         osascript -e{'on run{a}','set the clipboard to posix file a',end} "$(greadlink -f -- "$1")"
#     else
#         # on linux no such way, we just copying content to clipboard
#         xclip -selection clipboard $1
#     fi
# }

# function mkcd () {
#     mkdir -p -- "$1" && cd -p -- "$1"
# }
#
# function tmux_popup() {
#     tmux display-popup -E sh -c tmux attach -t popup_terminal || (tmux new-session -d -s popup_terminal -c "$PWD" && tmux attach -t popup_terminal)
# }

function help() {
    $1 --help | nvim -R
}

# previous version: started `fd` twice and `dirname` once per directory level (90-170 ms),
# and never ended when $PWD was outside $HOME
# function find_git_root() {
#     local home="$HOME"
#     local dir="$PWD"
#
#     while [ "$dir" != "$home" ]; do
#         #echo "$dir"
#         found_dir=$(fd -d 1 -t d -H "\.git\b" "$dir")
#         if [[ -n $found_dir ]]; then
#             return 0
#         fi
#
#         found_file=$(fd -d 1 -t f -H "(pom.xml|build.gradle)" "$dir")
#         if [[ -n $found_file ]]; then
#             return 0
#         fi
#         dir=$(dirname "$dir")
#     done
#
#     return 1
# }

# Succeeds when $PWD is inside a git repository or a Maven/Gradle project (searching up to, not including, $HOME).
function find_git_root() {
    local dir="$PWD"

    while [[ -n "$dir" && "$dir" != "/" && "$dir" != "$HOME" ]]; do
        if [[ -e "$dir/.git" || -f "$dir/pom.xml" || -f "$dir/build.gradle" || -f "$dir/build.gradle.kts" ]]; then
            return 0
        fi
        dir="${dir%/*}"
    done

    return 1
}

ranger() {
    tmp="$(mktemp)"
    command ranger --choosedir="$tmp" "$@"
    if [ -f "$tmp" ]; then
        dir="$(cat "$tmp")"
        rm -f "$tmp"
        if [ -d "$dir" ]; then
            if [ "$dir" != "$(pwd)" ]; then
                builtin cd "$dir" || return
            fi
        fi
    fi
}

function y() {
    local tmp="$(mktemp -t "yazi-cwd.XXXXXX")" cwd
    yazi "$@" --cwd-file="$tmp"
    if cwd="$(command cat -- "$tmp")" && [ -n "$cwd" ] && [ "$cwd" != "$PWD" ]; then
        builtin cd -- "$cwd" || return
    fi
    rm -f -- "$tmp"
}

# Free AI search via OpenAI-compatible API (default: Groq free tier)
# Configure: AI_API_URL, AI_API_KEY (or GROQ_API_KEY), AI_MODEL
function _ai_search() {
    if [[ -z "$1" ]]; then
        echo -e "${RED}Usage: ? <question>${RESET}"
        return 1
    fi

    local query="$*"
    local api_url="${AI_API_URL:-https://api.groq.com/openai/v1/chat/completions}"
    local api_key="${AI_API_KEY:-$GROQ_API_KEY}"
    local model="${AI_MODEL:-llama-3.3-70b-versatile}"

    if [[ -z "$api_key" ]]; then
        echo -e "${RED}Error: Set AI_API_KEY or GROQ_API_KEY env variable${RESET}"
        echo -e "${YELLOW}Get a free key at: https://console.groq.com${RESET}"
        return 1
    fi

    local payload
    payload=$(jq -n --arg model "$model" --arg content "$query" \
        '{model: $model, messages: [{role: "user", content: $content}]}')

    local response
    response=$(curl -s "$api_url" \
        -H "Authorization: Bearer $api_key" \
        -H "Content-Type: application/json" \
        -d "$payload")

    local answer
    answer=$(printf '%s' "$response" | jq -r '.choices[0].message.content // empty')

    if [[ -z "$answer" ]]; then
        local error
        error=$(printf '%s' "$response" | jq -r '.error.message // empty')
        echo -e "${RED}Error: ${error:-Unknown error}${RESET}"
        return 1
    fi

    echo "$answer"
}
alias '?'='noglob _ai_search'

# Stack Overflow search — fetches the top-voted answer for your question
function _so_search() {
    if [[ -z "$1" ]]; then
        echo -e "${RED}Usage: ?? <question>${RESET}"
        return 1
    fi

    local query
    query=$(printf '%s' "$*" | jq -sRr @uri)

    local search_result
    search_result=$(curl -s --compressed \
        "https://api.stackexchange.com/2.3/search/advanced?order=desc&sort=relevance&q=${query}&site=stackoverflow&answers=1&pagesize=1")

    local question_id
    question_id=$(printf '%s' "$search_result" | jq -r '.items[0].question_id // empty')

    if [[ -z "$question_id" ]]; then
        echo -e "${RED}No results found on Stack Overflow${RESET}"
        return 1
    fi

    local title
    title=$(printf '%s' "$search_result" | jq -r '.items[0].title // empty')

    local answer_result
    answer_result=$(curl -s --compressed \
        "https://api.stackexchange.com/2.3/questions/${question_id}/answers?order=desc&sort=votes&site=stackoverflow&filter=withbody&pagesize=1")

    local answer_body
    answer_body=$(printf '%s' "$answer_result" | jq -r '.items[0].body // empty')

    if [[ -z "$answer_body" ]]; then
        echo -e "${RED}No answers found${RESET}"
        return 1
    fi

    local score
    score=$(printf '%s' "$answer_result" | jq -r '.items[0].score // "0"')

    echo -e "${BOLD_BLUE}Q: ${title}${RESET}"
    echo -e "${YELLOW}▲ ${score} | https://stackoverflow.com/q/${question_id}${RESET}"
    echo ""

    if command -v w3m &>/dev/null; then
        printf '%s' "$answer_body" | w3m -dump -T text/html
    elif command -v lynx &>/dev/null; then
        printf '%s' "$answer_body" | lynx -stdin -dump -nolist
    else
        printf '%s' "$answer_body" \
            | sed 's/<pre><code>/\n```\n/g; s/<\/code><\/pre>/\n```\n/g; s/<code>/`/g; s/<\/code>/`/g; s/<[^>]*>//g' \
            | sed 's/&lt;/</g; s/&gt;/>/g; s/&amp;/\&/g; s/&quot;/"/g; s/&#39;/'"'"'/g'
    fi
}
alias '??'='noglob _so_search'

function colors256() {
    for i in {0..255}; do
        printf "\e[48;5;%sm %3s \e[0m" "$i" "$i"
        if (( (i + 1) % 16 == 0 )); then echo; fi
    done
    for i in {0..255}; do
        printf "\e[38;5;%sm %3s \e[0m" "$i" "$i"
        if (( (i + 1) % 16 == 0 )); then echo; fi
    done
}