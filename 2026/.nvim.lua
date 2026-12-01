vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("Aoc2026ConjureElixir", { clear = true }),
  pattern = "elixir",
  callback = function(event)
    -- Neovim loads exrc before plugins, so this runs before Conjure starts IEx.
    vim.b[event.buf]["conjure#client#elixir#stdio#command"] = "just repl-elixir"
    vim.keymap.set("n", "<localleader>ta", function()
      vim.cmd.ConjureEval('Mix.Task.rerun("test")')
    end, { buffer = event.buf, desc = "Run all Mix tests" })
    vim.keymap.set("n", "<localleader>ra", function()
      vim.cmd.ConjureEval("recompile(); Code.unrequire_files(Code.required_files())")
    end, { buffer = event.buf, desc = "Recompile changed Mix sources" })
  end,
})
