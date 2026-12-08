/// @ts-check

function fetchBlob(getUrl, name) {
    const url = getUrl(name);
    return fetch(url)
        .then(function (res) {
            if (!res.ok) {
                throw new Error(res.status + " " + res.statusText);
            }
            return res.arrayBuffer();
        })
        .then(function (b) {
            const bytes = new Uint8Array(b);
            if (bytes[0] !== 0x4d || bytes[1] !== 0x5a) {
                throw new Error("the response is not an assembly");
            }
            return [name, bytes];
        })
        .catch(function (err) {
            throw new Error("Cannot load " + name + ".dll from " + url + ": " + err.message);
        });
}

export function getAssemblyReader(getUrl, assemblies) {
    return Promise.all(assemblies.map(name => fetchBlob(getUrl, name)))
        .then(function (kvs) {
            var metadata = new Map();
            for (var kv of kvs) {
                metadata.set(kv[0] + ".dll", kv[1]);
            }
            return (name) => metadata.get(name);
        });
}

function fetchInlineExprChunk(url) {
    return fetch(url)
        .then(function (res) {
            if (!res.ok) {
                throw new Error(res.status + " " + res.statusText);
            }
            return res.text();
        })
        .then(function (text) {
            let exprs;
            try {
                exprs = JSON.parse(text);
            } catch (err) {
                throw new Error("the response is not a file of inline expressions: " + err.message);
            }
            if (!Array.isArray(exprs)) {
                throw new Error("the response is not a file of inline expressions: it is not an array");
            }
            return text;
        })
        .catch(function (err) {
            throw new Error("Cannot load the inline expressions from " + url + ": " + err.message);
        });
}

export function fetchInlineExprChunks(urls) {
    return Promise.all(urls.map(fetchInlineExprChunk));
}

// JSON.stringify doesn't escape line/paragraph separators, which are not valid in JS.
// https://github.com/expressjs/express/issues/1132
export function escapeJsStringLiteral(str) {
  return JSON.stringify(str).slice(1, -1).replace(/\u2028/g, '\\u2028').replace(/\u2029/g, '\\u2029');
}
