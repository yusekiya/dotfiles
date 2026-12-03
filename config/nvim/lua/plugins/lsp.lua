return {
  {
    "neovim/nvim-lspconfig",
    event = { "FileType", "BufNewFile" },
    dependencies = {
      "folke/snacks.nvim",
    },
    config = function()
      -- local lspconfig = require("lspconfig")
      local keymap = vim.keymap

      vim.diagnostic.config({
        float = { border = require("config.border") },
        jump = {
          on_jump = function(_, bufnr)
            vim.diagnostic.open_float({ bufnr = bufnr, scope = "cursor", focus = false })
          end,
        },
      })
      vim.api.nvim_create_autocmd("LspAttach", {
        group = vim.api.nvim_create_augroup("UserLspConfig", {}),
        callback = function(ev)
          -- Buffer local mappings
          -- See `:help vim.lsp.*` for documentation on any of the below functions
          local opts = { buf = ev.buf, silent = true }
          local opts_nowait = { nowait = true, buf = ev.buf, silent = true }

          -- keymaps
          -- show definition, references
          opts_nowait.desc = "Show LSP references"
          keymap.set("n", "gr", function()
            Snacks.picker.lsp_references()
          end, opts_nowait)

          -- go to declaration
          opts.desc = "Go to declaration"
          keymap.set("n", "gD", vim.lsp.buf.declaration, opts)

          -- show lsp definitions
          opts.desc = "Show LSP definitions"
          keymap.set("n", "gd", function()
            Snacks.picker.lsp_definitions()
          end, opts)

          -- show lsp implementations
          opts.desc = "Show LSP implementations"
          keymap.set("n", "gi", function()
            Snacks.picker.lsp_implementations()
          end, opts)

          -- show lsp type definitions
          opts.desc = "Show LSP type definitions"
          keymap.set("n", "gt", function()
            Snacks.picker.lsp_type_definitions()
          end, opts)

          -- smart rename
          opts.desc = "Smart rename"
          keymap.set("n", "<leader>rn", vim.lsp.buf.rename, opts)

          -- symbols
          opts.desc = "Find LSP Symbols"
          keymap.set("n", "<leader>fs", function()
            Snacks.picker.lsp_symbols()
          end, opts)

          -- workspace symbols
          opts.desc = "Find LSP Workspace Symbols"
          keymap.set("n", "<leader>fS", function()
            Snacks.picker.lsp_workspace_symbols()
          end, opts)

          -- show  diagnostics for file
          opts.desc = "Show buffer diagnostics"
          keymap.set("n", "<leader>D", function()
            Snacks.picker.diagnostics_buffer()
          end, opts)

          -- show diagnostics for line
          opts.desc = "Show line diagnostics"
          keymap.set("n", "<leader>d", function()
            local src_buf = vim.api.nvim_get_current_buf()
            local float_buf, float_win = vim.diagnostic.open_float()
            if not float_win then
              return
            end
            local function close()
              if vim.api.nvim_win_is_valid(float_win) then
                vim.api.nvim_win_close(float_win, true)
              end
            end
            local esc_opts = { nowait = true, silent = true, desc = "Close diagnostics float" }
            keymap.set("n", "<Esc>", close, vim.tbl_extend("force", esc_opts, { buf = src_buf }))
            keymap.set("n", "<Esc>", close, vim.tbl_extend("force", esc_opts, { buf = float_buf }))
            vim.api.nvim_create_autocmd("WinClosed", {
              pattern = tostring(float_win),
              once = true,
              callback = function()
                pcall(keymap.del, "n", "<Esc>", { buf = src_buf })
              end,
            })
          end, opts)

          -- show documentation for what is under cursor
          opts.desc = "Show documentation for what is under cursor"
          -- Look up vim.lsp.buf.hover at call time: noice replaces it on VeryLazy,
          -- which can run after this LspAttach callback.
          keymap.set("n", "K", function()
            vim.lsp.buf.hover({ border = require("config.border") })
          end, opts)

          -- mapping to restart lsp if necessary
          opts.desc = "Restart LSP"
          keymap.set("n", "<leader>rs", ":LspRestart<CR>", opts)

          -- toggle inlay hints
          opts.desc = "Toggle inlay hints"
          keymap.set("n", "<leader>ii", function()
            vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled())
          end, opts)
        end,
      })

      -- Change the Diagnostic symbols in the sign column (gutter)
      vim.diagnostic.config({
        signs = {
          text = {
            [vim.diagnostic.severity.ERROR] = " ",
            [vim.diagnostic.severity.WARN] = " ",
            [vim.diagnostic.severity.HINT] = "󰠠 ",
            [vim.diagnostic.severity.INFO] = " ",
          },
        },
      })

      local servers = { "harper_ls", "texlab", "lua_ls", "ruff", "ty", "pyright" }
      -- nixd is only installed on the nix-managed machines
      if vim.fn.executable("nixd") == 1 then
        table.insert(servers, "nixd")
      end
      vim.lsp.enable(servers)
    end,
  },
  {
    "rachartier/tiny-code-action.nvim",
    dependencies = {
      "nvim-lua/plenary.nvim",
      "folke/snacks.nvim",
    },
    event = "LspAttach",
    opts = {
      backend = "vim",
      picker = "snacks",
    },
    keys = {
      {
        "<leader>ca",
        function()
          require("tiny-code-action").code_action()
        end,
        mode = { "n", "v" },
        desc = "Code Actions",
      },
    },
  },
}
