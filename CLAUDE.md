@AGENTS.md

Po zmianach w aplikacji wykonaj samodzielnie procedurę „Budowanie i testowanie przez los-docker”
z AGENTS.md. Na Macu w latest użyj `~/.local/bin/los-docker build && ~/.local/bin/los-docker test`.
Następnie na Macu odśwież podgląd przez `~/.local/bin/los-docker preview`
zgodnie z sekcją „Podgląd na Macu” w AGENTS.md (port 41437).
W WSL2 stosuj opisaną tam procedurę MCP. Nie restartuj głównej instancji w ramach testu.
