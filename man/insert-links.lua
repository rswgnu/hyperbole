-- Insert links possibly adjusted for the web page

local targets = {
    ["HY-NEWS.org"] = "HY-NEWS.html",
}

function Link(link)
    link.target = targets[link.target] or link.target
    return link
end
