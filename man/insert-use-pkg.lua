-- Include the text in man/use-package instead of the markdown link.
function CodeBlock(block)
    if block.text:match(
        "^%s*%[man/use%-package%]%(man/use%-package%)%s*$"
    ) then
        local file = assert(io.open("man/use-package", "r"))
        block.text = file:read("*a")
        file:close()

        return block
    end
end
