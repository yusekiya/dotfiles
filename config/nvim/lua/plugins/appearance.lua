return {
  -- the colorscheme should be available when starting Neovim
  {
    "gbprod/nord.nvim",
    lazy = false,
    priority = 1000,
    config = function()
      require("nord").setup({
        diff = { mode = "fg" },
        search = { theme = "vscode" },
        borders = true,
        transparent = true,
        errors = { mode = "none" },
        styles = {
          comments = { fg = "#8891A2" },
          keywords = {},
          functions = {},
          variables = {},
          errors = {},
          bufferline = {
            current = { bold = false },
            modified = { bold = false, italic = true },
          },
        },
        on_highlights = function(highlights, colors)
          highlights["LineNr"] = { fg = "#6A7282", bg = colors.none, bold = false }
          highlights["CursorLine"] = { bg = "#373737" }
          highlights["ColorColumn"] = { bg = "#353B49" }
          -- Aurora green blended 27% into nord0
          highlights["Visual"] = { bg = "#4E5955" }
          highlights["VisualNOS"] = { bg = "#4E5955" }
          -- Border bar of the small popups (config.border) and of the other floats.
          -- Aurora purple: frost blues are taken by keywords, and red/yellow/green mean
          -- diagnostic severities.
          -- snacks pickers link their borders to FloatBorder; keep them in the theme's gray.
          highlights["SnacksPickerBorder"] = vim.deepcopy(highlights["FloatBorder"])
          highlights["FloatBorder"].fg = colors.aurora.purple
          -- nord.nvim gives the blink borders a fg only, which leaves the blank border cells of
          -- config.border transparent, so set the bg of their windows too.
          highlights["BlinkCmpMenuBorder"] = { fg = colors.aurora.purple, bg = highlights["Pmenu"].bg }
          highlights["BlinkCmpDocBorder"] = { fg = colors.aurora.purple, bg = highlights["NormalFloat"].bg }
          highlights["MCursor"] = { fg = colors.aurora.purple, bg = "#2E3440", reverse = true }
          highlights["LspInlayHint"] = { fg = "#8A7C75", italic = true }
          highlights["DiagnosticUnnecessary"] = { fg = "#8891A2", italic = true, undercurl = true, sp = "#8891A2" }
          highlights["NeoTreeDotfile"] = { fg = "#8891A2" }
          highlights["NeoTreeIndentMarker"] = { fg = "#8891A2" }
          highlights["NeoTreeMessage"] = { fg = "#8891A2" }
          highlights["SnacksIndent"] = { fg = "#697180" }
          highlights["SnacksIndentScope"] = { fg = "#B48EAD" }
          highlights["SnacksDashboardIcon"] = { fg = "#8fbcbb" }
          highlights["SnacksDashboardDesc"] = { fg = "#d8dee9", bold = true }
          highlights["SnacksDashboardKey"] = { fg = "#8fbcbb" }
          highlights["NoiceVirtualText"] = {
            fg = colors.aurora.orange,
            bg = require("nord.utils").darken(colors.aurora.orange, 0.1),
          }
        end,
      })
      vim.cmd.colorscheme("nord")
    end,
  },
  -- status bar
  {
    "nvim-lualine/lualine.nvim",
    dependencies = { "nvim-tree/nvim-web-devicons" },
    opts = {
      options = {
        theme = "nord",
      },
    },
  },
}
