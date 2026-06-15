vim.g.mapleader = ' '
vim.g.maplocalleader = ' '

-- Copy to system paste buffer
vim.keymap.set("v", "<leader>y", '"*y', { desc = "Copy to system paste buffer" })

-- Window movements
vim.keymap.set("n", "<leader>wh", "<C-w>h", { desc = "Focus window to the left" })
vim.keymap.set("n", "<leader>wj", "<C-w>j", { desc = "Focus window below" })
vim.keymap.set("n", "<leader>wk", "<C-w>k", { desc = "Focus window above" })
vim.keymap.set("n", "<leader>wl", "<C-w>l", { desc = "Focus window to the right" })
vim.keymap.set("n", "<leader>wH", "<C-w>H", { desc = "Move window to the left" })
vim.keymap.set("n", "<leader>wJ", "<C-w>J", { desc = "Move window up" })
vim.keymap.set("n", "<leader>wK", "<C-w>K", { desc = "Move window down" })
vim.keymap.set("n", "<leader>wL", "<C-w>L", { desc = "Move window to the right" })

-- Buffer movements
vim.keymap.set("n", "<leader>bn", ":bn<cr>", { desc = "Next buffer" })
vim.keymap.set("n", "<leader>bp", ":bp<cr>", { desc = "Previous buffer" })
vim.keymap.set("n", "<leader>bd", ":bd<cr>", { desc = "Delete buffer" })

-- Buffer movements
vim.keymap.set("n", "<leader>tn", ":tabnext<cr>", { desc = "Next tab" })
vim.keymap.set("n", "<leader>tp", ":tabprevious<cr>", { desc = "Previous tab" })
vim.keymap.set("n", "<leader>td", ":tabclose<cr>", { desc = "Delete tab" })

-- Config management
vim.keymap.set("n", "<leader>cf", ":vs ~/.config/nvim/init.lua<cr>", { desc = "Split edit config" })
vim.keymap.set("n", "<leader>cr", ":source ~/.config/nvim/init.lua<cr>", { desc = "Re-source config" })

-- Editing convenience
vim.keymap.set("n", "<leader>e", ":edit <C-R>=expand('%:p:h') . '/' <CR>", { desc = "Edit sibling file" })
vim.keymap.set("n", "<leader>v", ":view <C-R>=expand('%:p:h') . '/' <CR>", { desc = "View sibling file" })
vim.keymap.set("n", "<leader>sp", ":sp <C-R>=expand('%:p:h') . '/' <CR>",
  { desc = "Edit sibling file in horizontal split" })
vim.keymap.set("n", "<leader>vs", ":vs <C-R>=expand('%:p:h') . '/' <CR>",
  { desc = "Edit sibling file in vertical split" })

vim.keymap.set("n", "<leader>o", ':set nopaste<cr>', { desc = "Remove search highlighting" })
vim.keymap.set("i", "kj", '<esc>', { desc = "Quick exit" })

-- In init.lua or a relevant configuration file
--vim.keymap.set('i', '<Tab>', 'pumvisible() ? "<C-n>" : "<C-x><C-o>"', { expr = true, silent = true })
vim.keymap.set('i', '<Tab>', function()
  if vim.bo.buftype == 'prompt' or vim.bo.filetype == 'fzf' or vim.bo.filetype == "TelescopePrompt" then
    return vim.api.nvim_replace_termcodes('<Tab>', true, true, true)
  end

  -- 1. Check if the completion popup menu (pum) is already visible
  if vim.fn.pumvisible() == 1 then
    return vim.api.nvim_replace_termcodes('<C-n>', true, true, true)
  end

  -- 2. If not visible, check cursor position to trigger completion at end of line
  local col = vim.fn.col('.')
  local last_col = vim.fn.col('$')

  if col >= last_col then
    return vim.api.nvim_replace_termcodes('<C-x><C-o>', true, true, true)
  else
    -- Standard tab behavior
    return vim.api.nvim_replace_termcodes('<Tab>', true, true, true)
  end
end, { expr = true, desc = "Cycle menu if open, else trigger completion at EOL" })

vim.keymap.set('i', '<S-Tab>', 'pumvisible() ? "<C-p>" : "<S-Tab>"', { expr = true, silent = true })

vim.api.nvim_exec([[
""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
" Rename Current File
""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
function! RenameFile()
    let old_name = expand('%')
    let new_name = input('New file name: ', expand('%'), 'file')
    if new_name != '' && new_name != old_name
        exec ':saveas ' . new_name
        exec ':silent !rm ' . old_name
        redraw!
    endif
endfunction
map <leader>rN :call RenameFile()<cr>
]], false)
