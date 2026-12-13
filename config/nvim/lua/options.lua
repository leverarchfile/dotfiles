-- line numbers
vim.wo.number = true
vim.o.relativenumber = true

-- highlight on search
vim.o.hlsearch = true

-- for clipboard to work with host OS clipboard
vim.opt.clipboard = 'unnamedplus'

-- case insensitive searching unless /C or capital in search
vim.o.ignorecase = true
vim.o.smartcase = true

-- mouse
vim.cmd("set mouse=nicr")
-- vim.o.mouse = '' [[disable mouse mode]]

-- fixes issues with colourschemes/opacity
vim.o.termguicolors = true

-- enable break indent
vim.o.breakindent = true

-- tabbing (using spaces for indenting)
vim.o.expandtab = true
vim.o.tabstop = 2
vim.o.shiftwidth = 2
vim.o.softtabstop = 2

-- decrease update time
vim.o.updatetime = 250

-- editor UI
vim.wo.signcolumn = 'yes'
vim.o.cursorline = true
vim.o.numberwidth = 2

-- undo history
vim.o.undofile = true

-- leader key
-- must be before plugins (otherwise wrong leader will be used for plugins)
vim.g.mapleader = ' '
vim.g.maplocalleader = ' '

-- disable netrw (recommended nvim-tree settings)
vim.g.loaded_netrw = 1
vim.g.loaded_netrwPlugin = 1

-- use underdotted style for diagnostic underlines instead of undercurl
vim.api.nvim_create_autocmd("ColorScheme", {
  callback = function()
    local function fix_underline(group)
      local hl = vim.api.nvim_get_hl(0, { name = group })
      hl.undercurl = nil
      hl.underdotted = true
      vim.api.nvim_set_hl(0, group, hl)
    end
    fix_underline("DiagnosticUnderlineError")
    fix_underline("DiagnosticUnderlineWarn")
    fix_underline("DiagnosticUnderlineInfo")
    fix_underline("DiagnosticUnderlineHint")
  end,
})

-- inline code: keep the theme's colour, drop the background
vim.api.nvim_create_autocmd("ColorScheme", {
  callback = function()
    local hl = vim.api.nvim_get_hl(0, { name = "@markup.raw.markdown_inline", link = false })
    hl.bg = nil
    vim.api.nvim_set_hl(0, "@markup.raw.markdown_inline", hl)
  end,
})

-- block cursor in Neovim theme's colour
vim.opt.guicursor = "a:block-Cursor,i-ci-ve:ver25-Cursor"

-- terminal margin matches Neovim theme (when Neovim is open)
vim.api.nvim_create_autocmd({ "UIEnter", "ColorScheme", "VimResume" }, {
  callback = function()
    local bg = vim.api.nvim_get_hl(0, { name = "Normal", link = false }).bg
    if bg then vim.api.nvim_ui_send(("\027]11;#%06x\027\\"):format(bg)) end
  end,
})
vim.api.nvim_create_autocmd({ "VimLeavePre", "VimSuspend" }, {
  callback = function() vim.api.nvim_ui_send("\027]111\027\\") end,
})
