
if command -v my-safe-rm 1>/dev/null 2>/dev/null
	alias rm "my-safe-rm -v"
end

# Fix for ESHELL prompt
function fish_title
end

function fish_greeting
	# Display a startup transcript without submitting commands to the shell.
	set -l header (get_prompt_header | string collect -N)
	printf '%s%s\n%s\n' "$header" 'echo $SHELL' "$SHELL"
	printf '%s%s\n%s\n' "$header" 'pwd' "$PWD"
	printf '%s%s\n%s\n' "$header" 'hostname' "$hostname"
	printf '%s%s\n%s\n' "$header" 'whoami' (command id -un)
	printf '%s%s\n%s\n' "$header" 'date' (command date)
end

if [ -z "$MY_HOSTNAME" ]
	set MY_HOSTNAME (cat /etc/hostname | string collect -N)
end

set SIMPLE_HOME (realpath -- "$HOME")

function get_prompt_header
	set_color purple

	if [ -n "$MIYKA_REPO_HOME" ]
		printf "\n%s" "$PWD" | sed "s#^$MIYKA_REPO_HOME#\$SESSION#" | sed "s#^$SIMPLE_HOME#~#"
	else
		printf "\n%s" "$PWD" | sed "s#^$SIMPLE_HOME#~#"
	end

	if [ -n "$SSH_CONNECTION" ]
		set_color red
		printf "%s" " @$MY_HOSTNAME"
	end

	set_color blue
	printf "%s" " \$$USER"

	if [ -n "$MIYKA_REPO_NAME" ]
		set_color yellow
		printf "%s" " [$MIYKA_REPO_NAME]"
	else
		if [ -n "$GUIX_ENVIRONMENT" ]
			set_color yellow
			printf "%s" " [*]"
		end
	end

	set -l display_status $status
	if [ "$display_status" = 0 ]
		set_color green
	else
		set_color red
	end

	printf '\n> '
	set_color normal
end

set PPROM
set PPROMUPDATED 1

function recalculate_prompt
	set PPROMUPDATED 1
end

function actually_recalculate_prompt
	set PPROM (get_prompt_header | string collect -N)
	set PPROMUPDATED 0
end

function fish_prompt
	if [ "$PPROMUPDATED" = 1 ]
		actually_recalculate_prompt
	end

	printf "%s" "$PPROM"
end

function mkcd
	mkdir -p "$argv"; and cd "$argv"
end

function my-timed
	time sh -c "$argv"
	my-notify "DONE"
end

function mvcd
	set len (count $argv)
	set last_index (math $len - 1)
	set dest "$argv[$len]"

	# Making directory using last argument
	mkdir -p "$dest" ; or return 1

	# Moving everything to directory just made
	for i in (seq 1 $last_index)
		mv -v -- "$argv[$i]" "$dest"
	end

	# CD into created directory
	cd "$dest"
end

function cpcd
	set len (count $argv)
	set last_index (math $len - 1)
	set dest "$argv[$len]"

	# Making directory using last argument
	mkdir -p "$dest" ; or return 1

	# Moving everything to directory just made
	for i in (seq 1 $last_index)
		cp -v -- "$argv[$i]" "$dest"
	end

	# CD into created directory
	cd "$dest"
end

function mvtemp
	cd (my-move-to-temporary $argv) && ls
end

set LPWD "$PWD"

function cd
	if [ -n "$INSIDE_EMACS" ]
		printf "\eAnSiTc %s\n" "$argv"
	end

	set PPWD "$PWD"
	recalculate_prompt

	if [ "$argv" = "" ]
		if [ "$HOME" = "" ]
			echo "BAD HOME"
			return 1
		else
			cd "$HOME"
		end
	else if [ "$argv" = "-" ]
		if [ "$LPWD" = "-" ]
			echo "BAD LPWD"
			return 1
		else
			cd "$LPWD"
		end
	else if builtin cd "$argv"
		if [ "$LPWD" = "$PPWD" ]
			true
		else
			set LPWD $PPWD
			true
		end
	end
end

# emacs dir tracking
if [ -n "$INSIDE_EMACS" ]
	printf "\eAnSiTu %s\n" "$USER"
end

# # SSH prompt
# if [ -n "$SSH_CONNECTION" ] && [ -z "$MY_INSIDE_SSH" ]
# 	export MY_INSIDE_SSH="@$MY_HOSTNAME"
# 	export SHELL=(command -v fish)
# 	screen
# end
