return {
  "neovim-treesitter/nvim-treesitter",
  dependencies = {
    "nvim-lua/plenary.nvim",
    "neovim-treesitter/treesitter-parser-registry"
  },
  name = "neovim-treesitter",
  lazy = false,
  build = ":TSUpdate",
  config = function()
    local ts = require("nvim-treesitter")

    local ensure = {
      "c", "lua", "ruby", "css", "html", "gitcommit", "dockerfile",
      "diff", "csv", "json", "markdown", "nix", "php", "python",
      "sql", "typescript", "toml", "tmux", "tsx", "javascript",
      "vim", "yaml",
    }

    ts.install(ensure)

    --vim.api.nvim_create_autocmd("FileType", {
    --  pattern = ensure,
    --  callback = function()
    --    pcall(vim.treesitter.start)
    --  end,
    --})
    vim.api.nvim_create_autocmd("FileType", {
      callback = function()
        local ok, _ = pcall(vim.treesitter.start)
        if not ok then
          -- No parser for this filetype, silently skip
        end
      end,
    })
  end,
}
