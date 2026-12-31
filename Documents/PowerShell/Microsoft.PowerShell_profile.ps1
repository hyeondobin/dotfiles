function agg {
    agy --dangerously-skip-permissions @args
}

function cz {
        $sub = if ($args.Count -gt 0) { $args[0] } else { $null }
        $rest = if ($args.Count -gt 1) { $args[1..($args.Count -1)] } else { @() }
        switch ($sub) {
            "st" { chezmoi status @rest }
            Default { chezmoi @args }
        }
    }
Set-Alias -Name nd -Value neovide
Set-Alias -Name lz -Value lazygit

Invoke-Expression (& { (zoxide init powershell | Out-String) })

# Ctrl+P / Ctrl+N 으로 이전/다음 명령어 히스토리 탐색
Set-PSReadLineKeyHandler -Key "Ctrl+p" -Function PreviousHistory
Set-PSReadLineKeyHandler -Key "Ctrl+n" -Function NextHistory

# Ctrl+D 로 종료
Set-PSReadLineKeyHandler -Key "Ctrl+d" -Function DeleteCharOrExit

# Ctrl+f 로 한글자 다음 움직여서 제안 수락
Set-PSReadLineKeyHandler -Key "Ctrl+f" -Function ForwardChar
