-- options
local opt = vim.o
opt.encoding = "utf-8"
vim.scriptencoding = "utf-8"
opt.ambiwidth = "single"
opt.tabstop = 4
opt.softtabstop = 4
opt.shiftwidth = 4
opt.expandtab = true
opt.autoindent = true
opt.smartindent = true
opt.visualbell = false
opt.number = true
opt.showmatch = false
opt.matchtime = 1
opt.ignorecase = true
opt.smartcase = true
opt.shiftround = true
opt.virtualedit = "block"
opt.colorcolumn = "100"
opt.spell = true
opt.spelllang = "en,cjk"
opt.pumheight = 20
opt.scrolloff = 3
opt.clipboard = "unnamedplus"
opt.wildmode = "longest:full,full"
opt.cursorline = true
opt.termguicolors = true
opt.splitright = true

-- mapleader
-- Make sure that `mapleader` and `maplocalleader` is setup before loadin lazy.nvim.
vim.g.mapleader = " "
vim.g.maplocalleader = ","

-- Sync clipboard between OS and Neovim.
-- OSC 52 reaches the terminal client, whether nvim runs locally, in a remote
-- Rex block, or over SSH. Where pbcopy exists, also copy there so that `p`
-- (pbpaste) returns the local clipboard on the client, and the last yank on a
-- remote macOS host. Elsewhere `p` pastes the unnamed register.
do
  local osc52 = require("vim.ui.clipboard.osc52")
  local has_pb = vim.fn.executable("pbcopy") == 1 and vim.fn.executable("pbpaste") == 1

  local function copy(reg)
    local send = osc52.copy(reg)
    return function(lines, regtype)
      send(lines, regtype)
      if has_pb then
        vim.system({ "pbcopy" }, { stdin = table.concat(lines, "\n") })
      end
    end
  end

  local function paste()
    if has_pb then
      local out = vim.system({ "pbpaste" }):wait().stdout or ""
      return vim.split(out, "\n", { plain = true })
    end
    return { vim.fn.split(vim.fn.getreg(""), "\n"), vim.fn.getregtype("") }
  end

  vim.g.clipboard = {
    name = "OSC 52 + pbcopy",
    copy = { ["+"] = copy("+"), ["*"] = copy("*") },
    paste = { ["+"] = paste, ["*"] = paste },
  }
end

-- cycle cursor position cyclically
local zz_cycle_state = 0
local zz_last_time = vim.uv.hrtime() / 1e6

local function cycle_zz()
  local current_time = vim.uv.hrtime() / 1e6 -- current time
  local time_diff = current_time - zz_last_time

  -- reset state after 1000ms
  if time_diff > 1000 then
    zz_cycle_state = 0
  end

  -- move cursor position
  if zz_cycle_state == 0 then
    vim.cmd("normal! zz")
  elseif zz_cycle_state == 1 then
    vim.cmd("normal! zt")
  elseif zz_cycle_state == 2 then
    vim.cmd("normal! zb")
  end

  -- proceed state
  zz_cycle_state = (zz_cycle_state + 1) % 3

  -- update last time
  zz_last_time = current_time
end

-- user defined commands
vim.api.nvim_create_user_command("WClean", "%s/\\s\\+$//g", {})

-- keybindings
local setkey = vim.keymap.set
-- commands
setkey("ca", "wc", "WClean")
-- emacs-like cursor motion in insert mode
setkey("i", "<C-a>", "<Home>")
setkey("i", "<C-e>", "<End>")
setkey("i", "<C-b>", "<Left>")
setkey("i", "<C-f>", "<Right>")
setkey("i", "<C-d>", "<Del>")
setkey("i", "<C-y>", "<Esc>pa")
-- others
setkey({ "n", "v" }, "gh", "^")
setkey({ "n", "v" }, "gl", "$")
-- setkey("i", "jk", "<Esc>") -- this mapping is configured via better_escape.nvim
setkey("n", "<Esc><Esc>", "<Cmd>nohlsearch<CR>", { silent = true })
setkey({ "n", "v" }, "j", "gj")
setkey({ "n", "v" }, "k", "gk")
setkey("v", "y", "y`]")
setkey({ "n", "x" }, ";", ":")
setkey({ "n", "x" }, ":", ";")
setkey("n", "+", "<C-a>")
setkey("n", "-", "<C-x>")
-- keybinds for pane
setkey("n", "<leader>sj", "<C-w>j", { desc = "Go to the down window" })
setkey("n", "<leader>sk", "<C-w>k", { desc = "Go to the up window" })
setkey("n", "<leader>sl", "<C-w>l", { desc = "Go to the right window" })
setkey("n", "<leader>sh", "<C-w>h", { desc = "Go to the left window" })
setkey("n", "<leader>sJ", "<C-w>J", { desc = "Move window to far bottom" })
setkey("n", "<leader>sK", "<C-w>K", { desc = "Move window to far top" })
setkey("n", "<leader>sL", "<C-w>L", { desc = "Move window to far right" })
setkey("n", "<leader>sH", "<C-w>H", { desc = "Move window to far left" })
setkey("n", "<leader>sr", "<C-w>r", { desc = "Rotate windows upwards" })
setkey("n", "<leader>sn", "gt")
setkey("n", "<leader>sp", "gT")
setkey("n", "<leader>s+", "<C-w>+", { desc = "Increase height" })
setkey("n", "<leader>s-", "<C-w>-", { desc = "Decrease height" })
setkey("n", "<leader>s>", "<C-w>>", { desc = "Increase width" })
setkey("n", "<leader>s<", "<C-w><", { desc = "Decrease width" })
setkey("n", "<leader>s=", "<C-w>=", { desc = "Equally high and wide" })
setkey("n", "<leader>sw", "<C-w>w", { desc = "Switch windows" })
setkey("n", "<leader>so", "<C-w>_<C-w>|", { desc = "Maximize window" })
setkey("n", "<leader>s-", "<Cmd>split<CR>", { desc = "Split window horizontally" })
setkey("n", "<leader>s|", "<Cmd>vsplit<CR>", { desc = "Split window vertically" })
-- keybinds for terminal
setkey("t", "<C-q>", [[<C-\><C-n>]], { desc = "Terminal normal mode" })
-- keybinds for commands
-- The following settings are made with reference to the comment at the below URL:
-- https://github.com/neovim/neovim/issues/9953#issuecomment-1732700161
vim.api.nvim_set_keymap("c", "<Up>", 'wildmenumode() ? "<Left>" : "<Up>"', { expr = true, noremap = true })
vim.api.nvim_set_keymap("c", "<Down>", 'wildmenumode() ? "<Right>" : "<Down>"', { expr = true, noremap = true })
vim.api.nvim_set_keymap("c", "<Left>", 'wildmenumode() ? "<Up>" : "<Left>"', { expr = true, noremap = true })
vim.api.nvim_set_keymap("c", "<Right>", 'wildmenumode() ? "<Down>" : "<Right>"', { expr = true, noremap = true })
-- recenter-top-bottom
setkey("n", "zz", cycle_zz, { noremap = false, silent = true })

-- load plugins
-- current plugin manager: lazy.nvim
require("config.lazy")
