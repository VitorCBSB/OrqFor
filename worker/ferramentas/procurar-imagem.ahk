#Requires AutoHotkey v2.0
#SingleInstance Off
; Procura uma imagem na tela e informa onde a encontrou.
;
; Uso: AutoHotkey64.exe procurar-imagem.ahk <imagem> [variação 0-255] [segundos de espera]
;   variação: tolerância de cor por pixel (0 = exata; 20 a 40 ajuda com JPEG ou antialiasing)
;   segundos: continua procurando por esse tempo antes de desistir (padrão 0 = uma tentativa)
;
; Código de saída: 0 encontrada, 1 não encontrada, 2 erro.
; O resultado vai para a saída padrão (só aparece com redirecionamento, ex.: "| more")
; e para procurar-imagem.log, na pasta do script.

CoordMode "Pixel", "Screen"

if A_Args.Length < 1
    Sair(2, "Uso: AutoHotkey64.exe procurar-imagem.ahk <imagem> [variação 0-255] [segundos de espera]")

imagem := A_Args[1]
try {
    variacao := A_Args.Length >= 2 ? Integer(A_Args[2]) : 0
    espera := A_Args.Length >= 3 ? Number(A_Args[3]) : 0
} catch
    Sair(2, "Variação e segundos precisam ser números.")
if !FileExist(imagem)
    Sair(2, "Arquivo não encontrado: " imagem)

; Tela virtual (todos os monitores)
x1 := SysGet(76), y1 := SysGet(77)
x2 := x1 + SysGet(78) - 1, y2 := y1 + SysGet(79) - 1
info := Format("tela {}x{}, escala {}% (DPI {}), sessão {}, variação {}"
    , A_ScreenWidth, A_ScreenHeight, Round(A_ScreenDPI * 100 / 96), A_ScreenDPI
    , DllCall("kernel32\WTSGetActiveConsoleSessionId", "UInt") = SessaoAtual() ? "console" : SessaoAtual()
    , variacao)

inicio := A_TickCount
loop {
    try {
        if ImageSearch(&x, &y, x1, y1, x2, y2, "*" variacao " " imagem)
            Sair(0, Format("ENCONTRADA em x={} y={} | {} | {}", x, y, info, imagem))
    } catch as e
        Sair(2, "Erro no ImageSearch: " e.Message " | " info " | " imagem)
    if (A_TickCount - inicio >= espera * 1000)
        break
    Sleep 500
}
Sair(1, "NÃO encontrada | " info " | " imagem)

SessaoAtual() {
    s := 0
    DllCall("kernel32\ProcessIdToSessionId", "UInt", DllCall("kernel32\GetCurrentProcessId", "UInt"), "UInt*", &s)
    return s
}

Sair(codigo, texto) {
    linha := FormatTime(, "yyyy-MM-dd HH:mm:ss") " " texto "`r`n"
    try FileAppend(linha, "*", "UTF-8")
    try FileAppend(linha, A_ScriptDir "\procurar-imagem.log", "UTF-8")
    ExitApp codigo
}
