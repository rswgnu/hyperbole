-- Replace [TOC] with table of contents
function Pandoc(doc)
    local toc = pandoc.structure.table_of_contents(
        doc, {toc_depth = 3})

    return doc:walk {
        Para = function(para)
            if pandoc.utils.stringify(para) == "[TOC]" then
                return toc
            end
        end
    }
end
