-- Autocmds are automatically loaded on the VeryLazy event
-- Default autocmds that are always set: https://github.com/LazyVim/LazyVim/blob/main/lua/lazyvim/config/autocmds.lua

local function set_git_diff_wrap(win)
  if not win or not vim.api.nvim_win_is_valid(win) then
    return
  end

  vim.api.nvim_set_option_value("wrap", true, { win = win })
  vim.api.nvim_set_option_value("linebreak", true, { win = win })
  vim.api.nvim_set_option_value("breakindent", true, { win = win })
end

local function enable_git_diff_wrap(args)
  local buf = args and args.buf or vim.api.nvim_get_current_buf()

  for _, win in ipairs(vim.fn.win_findbuf(buf)) do
    set_git_diff_wrap(win)
  end
end

local function enable_git_diff_wrap_deferred(args)
  enable_git_diff_wrap(args)

  -- Neogit sets window-local `nowrap` after FileType/BufWinEnter.
  -- Defer once so our preference wins after Neogit finishes opening/rendering.
  vim.schedule(function()
    enable_git_diff_wrap(args)
  end)
end

local function enable_wrap_for_git_filetype(args)
  local filetype = vim.bo[args.buf].filetype

  if filetype == "diff" or filetype:match("^Neogit") then
    enable_git_diff_wrap_deferred(args)
  end
end

-- Wrap long lines in Neogit/Magit-style git views so diffs fit within the terminal.
vim.api.nvim_create_autocmd({ "FileType", "BufWinEnter", "WinEnter" }, {
  callback = enable_wrap_for_git_filetype,
})

-- Neogit lazy-loads hunks in the status buffer and Diffview uses the underlying filetype for diff buffers.
vim.api.nvim_create_autocmd("User", {
  pattern = {
    "NeogitDiffLoaded",
    "NeogitStatusRefreshed",
    "DiffviewDiffBufRead",
    "DiffviewDiffBufWinEnter",
  },
  callback = enable_git_diff_wrap_deferred,
})
