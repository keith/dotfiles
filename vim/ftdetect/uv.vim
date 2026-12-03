" Backport uv script detection from https://github.com/neovim/neovim/pull/38920
autocmd BufRead * if getline(1) =~# '^#!\s*/usr/bin/env\s\+-S\s\+uv\s\+run\>' | setfiletype python | endif
