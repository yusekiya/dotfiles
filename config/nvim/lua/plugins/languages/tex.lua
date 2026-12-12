return {
  {
    "lervag/vimtex",
    lazy = false,
    commit = "42873e106035627818982e739faf124a660d84d8",
    init = function()
      if vim.fn.executable("rextexview") == 1 then
        vim.g.vimtex_view_method = 'general'
        vim.g.vimtex_view_general_viewer = 'rextexview'
        vim.g.vimtex_view_general_options = 'forward --line @line --tex @tex @pdf'
      elseif vim.fn.executable("zathura") == 1 and vim.fn.has("mac") == 0 then
        -- Disable zathura by default on mac because it required additional config to work
        vim.g.vimtex_view_method = "zathura"
      elseif vim.fn.executable("skimpdf") == 1 then
        vim.g.vimtex_view_method = "skim"
      end
      vim.g.vimtex_quickfix_enabled = 1
      vim.g.vimtex_quickfix_mode = 0
      vim.g.vimtex_toc_config = { split_pos = "vert rightbelow" }
      vim.g.vimtex_preview_cell_height = 32

      vim.api.nvim_create_autocmd("User", {
        pattern = "VimtexEventInitPost",
        group = vim.api.nvim_create_augroup("vimtex_preview_autostart", { clear = true }),
        callback = function()
          vim.fn["vimtex#preview#enable"]()
        end,
      })

      vim.api.nvim_create_autocmd("User", {
        pattern = "VimtexEventTocCreated",
        group = vim.api.nvim_create_augroup("vimtex_toc_keymaps", { clear = true }),
        callback = function()
          local opts = { buf = 0, nowait = true, silent = true }
          pcall(vim.keymap.del, "n", "<Space>", { buf = 0 })
          vim.keymap.set("n", "<CR>", "<Cmd>call b:toc.activate_current(0)<CR>", opts)
          vim.keymap.set("n", "o", "<Cmd>call b:toc.activate_current(1)<CR>", opts)
        end,
      })
    end,
  },
  -- {
  --   "let-def/texpresso.vim",
  --   ft = "tex",
  --   config = function()
  --     require("texpresso").attach()
  --   end,
  -- },
}
