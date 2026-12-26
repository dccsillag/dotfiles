" Adapted from https://elvinguti.dev/posts/vim-kitty-scrollback-navigation/

" Appearance
set termguicolors
set laststatus=0
set cmdheight=0
set noshowmode
set noshowcmd
set noruler
set nonumber
set norelativenumber
set signcolumn=no
set foldcolumn=0
set nolist
set scrolloff=0
set sidescrolloff=0
set nowrapscan
set nowrap

" Preserve terminal colors
highlight Normal ctermbg=NONE guibg=NONE
highlight NormalNC ctermbg=NONE guibg=NONE
highlight NormalFloat ctermbg=NONE guibg=NONE

" Render ANSI escape sequences
set scrollback=100000
set nofixendofline
set noendofline
call nvim_open_term(0, {})
set nomodified
set nomodifiable
set clipboard^=unnamedplus

" Allow cursor movement into empty terminal cells
set virtualedit=all

" Keybindings
xnoremap <buffer> <cr> "+y
nnoremap <buffer> q <cmd>q!<cr>
nnoremap <buffer> i <cmd>q!<cr>
nnoremap <buffer> I <cmd>q!<cr>
nnoremap <buffer> A <cmd>q!<cr>
nnoremap <buffer> <esc> <cmd>q!<cr>

" Restore Kitty's viewport
lua << EOF
local scrolled, x, y, rows, cols =
    (vim.env.KITTY_PIPE_DATA or ""):match(
        "(%d+):(%d+),(%d+):(%d+),(%d+)"
    )

vim.defer_fn(function()
    if scrolled then
        local top = math.max(
            1, vim.fn.line("$") - tonumber(rows)
               - tonumber(scrolled) + 1
        )

        local cursor = math.min(
            vim.fn.line("$"), top + tonumber(y) - 1
        )

        vim.api.nvim_win_set_cursor(0, {cursor, 0})
        vim.cmd("normal! " .. x .. "|")

        local view = vim.fn.winsaveview()
        view.topline = top
        view.leftcol = 0
        vim.fn.winrestview(view)
    else
        vim.cmd("normal! Gzb")
    end

    vim.cmd("redraw!")
    vim.api.nvim_ui_send("\027P@kitty-overlay-ready|\027\\")
end, 30)
EOF

" Exit after yanking
"autocmd TextYankPost <buffer> lua vim.schedule(function() vim.cmd("quit!") end)
