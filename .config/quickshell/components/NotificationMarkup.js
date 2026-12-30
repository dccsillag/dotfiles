// Translate the common Pango inline tags into Qt's text subset. Never pass a
// sender's HTML, URLs or CSS through to Qt (both text renderers can load images).
function spanStyle(attributes) {
    const styles = []
    const attr = /\s([\w-]+)\s*=\s*(?:"([^"]*)"|'([^']*)')/g
    let match
    while ((match = attr.exec(attributes))) {
        const key = match[1].toLowerCase()
        const value = (match[2] ?? match[3]).toLowerCase()
        if (['foreground', 'fgcolor', 'color', 'background', 'bgcolor'].includes(key)) {
            if (!/^(?:#[0-9a-f]{3}|#[0-9a-f]{6}|[a-z]+)$/.test(value)) continue
            const name = key === 'background' || key === 'bgcolor' ? 'background-color' : 'color'
            styles.push(name + ':' + value)
        } else if (key === 'weight' && (/bold|heavy/.test(value) || Number(value) >= 600)) {
            styles.push('font-weight:bold')
        } else if (key === 'style' && ['italic', 'oblique'].includes(value)) {
            styles.push('font-style:italic')
        } else if (key === 'underline' && !['none', 'false'].includes(value)) {
            styles.push('text-decoration:underline')
        } else if (key === 'strikethrough' && value === 'true') {
            styles.push('text-decoration:line-through')
        } else if (key === 'size' && /^(?:(?:x{1,2}-)?(?:small|medium|large)|smaller|larger)$/.test(value)) {
            styles.push('font-size:' + value)
        } else if (key === 'size' && /^\d+(?:\.\d+)?(?:pt)?$/.test(value)) {
            // Bare Pango sizes are in 1024ths of a point. Keep them card-sized.
            const points = value.endsWith('pt') ? parseFloat(value) : Number(value) / 1024
            styles.push('font-size:' + Math.max(8, Math.min(18, points)) + 'pt')
        } else if (['font_family', 'family', 'face'].includes(key) && /^[a-z][a-z0-9 -]*$/.test(value)) {
            styles.push('font-family:' + value)
        }
    }
    return styles.join(';')
}

function format(input) {
    // Keep ordinary text on the plain-text path, including its whitespace.
    if (!/[<&]/.test(input)) return { text: input, rich: false, plain: true }
    let rich = false
    const tokens = /<(\/?)([a-zA-Z]+)(\s[^<>]*|\/?)>|[<>]|\r?\n|&(?!(?:amp|lt|gt|quot|apos|#\d+|#x[\da-fA-F]+);)/g
    const text = input.replace(tokens, (token, end, tag, attrs) => {
        if (token === '&') return '&amp;'
        if (token === '<') return '&lt;'
        if (token === '>') return '&gt;'
        if (!tag) return '<br>'
        if (tag === 'br') return '<br>'
        if (tag === 'img' || tag === 'a' || tag === 'markup') return ''
        if (['b', 'i', 'u', 's'].includes(tag)) return '<' + end + tag + '>'
        if (tag === 'span') {
            rich = true
            return end ? '</span>' : '<span style="' + spanStyle(attrs) + '">'
        }
        if (['tt', 'big', 'small', 'sup', 'sub'].includes(tag)) {
            rich = true
            return '<' + end + tag + '>'
        }
        return '&lt;' + token.slice(1, -1) + '&gt;'
    })
    return { text, rich, plain: false }
}
