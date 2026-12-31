vim.diagnostic.config({
	virtual_lines = {
		current_line = true,
	},
})
vim.lsp.config("clangd", {
    cmd = {
        "clangd",
        "--background-index",
        "--header-insertion=never",
        "--query-driver=**/*gcc*,**/*g++*",
    }
})
vim.lsp.enable("clangd")
