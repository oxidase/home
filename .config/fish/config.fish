set fish_greeting

switch (uname)
  case Darwin
    set -x PYTHONPYCACHEPREFIX (path normalize (getconf DARWIN_USER_CACHE_DIR)/pycache)
  case Linux
    set -x PYTHONPYCACHEPREFIX /home/$USER/.cache/python_pycache
  case '*'
end

source ~/.config/fish/conf.d/done.fish
source ~/.config/fish/functions/fish_prompt.fish
source ~/.config/fish/completions/bazel.fish


function ll --description 'List contents of directory using long format'
    ls -la $argv
end

function git-remote-refs  --description 'List remote references'
    git for-each-ref --sort=committerdate --format='%(committerdate) %09 %(align:width=24,position=left)%(authorname)%(end) %09 %(refname)' refs/remotes
end

# for name in Ubuntu UbuntuMono DejaVuSansMono ;
#     unzip -o (curl -sL https://github.com/ryanoasis/nerd-fonts/releases/download/v2.1.0/$name.zip | psub) -d ~/.local/share/fonts/$name
# end;
# fc-cache -f ~/.local/share/fonts/

bind --user \cq "emacsclient -n --eval (printf '(find-file-goto \"%s\" \"%s\")' (xclip -o) (pwd))"

alias R "R --no-save"


function urlsafe_b64encode_nopad
    python3 -c "import sys,base64; print(base64.urlsafe_b64encode(bytes.fromhex(sys.argv[1])).rstrip(b'=').decode())" $argv[1]
end


function aws-cancel-jobs
    for i in $(aws batch list-jobs --job-queue $argv[1] --job-status runnable --output text --query "jobSummaryList[*].[jobId]")
        echo "Cancel Job: $i"
        aws batch cancel-job --job-id $i --reason "Cancelling job."
        echo "Job $i canceled"
    end
end


function jwt-decode
  echo $argv[1] | jq -R 'split(".") |.[0:2] | map(@base64d) | map(fromjson)'
end

function clear-env-vars
    for var in (set -x | grep -vE '^(__fish|_.*|SHLVL|TERM|PWD|HOME|USER|fish|_) ')
        set -e (echo $var | cut -d' ' -f1)
    end
end

if test "$TERM" = "dumb"
  # Set fish prompt for incoming tramp connections
  set -l SHELL /bin/sh
  function fish_prompt
    echo "\$ "
  end
  function fish_right_prompt; end
  function fish_greeting; end
  function fish_title; end
end


function set_python_executable --on-event fish_postexec
  if string match -qr '\bpoetry\b.*\benv\b.*\buse\b' $argv[1]
    set -l venv (poetry config virtualenvs.path)
    set -l python (dirname (poetry env info --executable))
    set -l filtered (for item in $fish_user_paths
      if string match -qvr "^$venv.*" $item
        echo $item
      end
    end)
    #set -g fish_user_paths $python $filtered
    echo " 🧶 🐍 ➡️ $python"
  end
end


alias zlib "python3 -c 'import sys,zlib; sys.stdout.buffer.write(zlib.decompress(sys.stdin.buffer.read()))'"

function load_env
    if test -f $argv[1]
        for line in (grep '^[A-Za-z_][A-Za-z0-9_.-]*=' $argv[1])
            set -gx (string split "=" $line)[1] (string split "=" $line)[2]
        end
    end
end

set -l hostfile (hostname -s)
if test -f ~/.config/fish/$hostfile
   source ~/.config/fish/$hostfile
end

# echo "fish_add_path --prepend $(string join ' ' $(string match -- '/nix/store/*' (string split : (nix develop . --command bash -c 'echo "$PATH"' | tail -n1))))" > ~/.config/fish/nix.fish
# fish_add_path -g $(nix build .#omp --no-link --print-out-paths)/bin
if test -f ~/.config/fish/nix.fish
   source ~/.config/fish/nix.fish
end
