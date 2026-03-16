// server.js — Node.js bridge: spawns Haskell engine, exposes HTTP API
const http    = require('http');
const { spawn } = require('child_process');
const path    = require('path');
const fs      = require('fs');
const url     = require('url');

// ── Spawn Haskell process ──────────────────────────────────────
const enginePath = path.join(__dirname, '../haskell/sudoku_engine');
let haskell = null;
let pendingResolvers = [];
let buffer = '';

function spawnHaskell() {
  haskell = spawn(enginePath, [], { stdio: ['pipe', 'pipe', 'pipe'] });

  haskell.stdout.on('data', (chunk) => {
    buffer += chunk.toString();
    const lines = buffer.split('\n');
    buffer = lines.pop(); // keep incomplete line

    for (const line of lines) {
      const trimmed = line.trim();
      if (!trimmed) continue;
      const resolver = pendingResolvers.shift();
      if (resolver) resolver(trimmed);
    }
  });

  haskell.stderr.on('data', (d) => {
    // Haskell stderr — ignore EOF noise
  });

  haskell.on('close', (code) => {
    console.log(`[Haskell] engine exited (${code}), restarting…`);
    pendingResolvers.forEach(r => r('{"error":"Engine restarted"}'));
    pendingResolvers = [];
    buffer = '';
    setTimeout(spawnHaskell, 500);
  });

  console.log('[Haskell] engine started');
}

function askHaskell(cmd) {
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => {
      const idx = pendingResolvers.indexOf(resolve);
      if (idx !== -1) pendingResolvers.splice(idx, 1);
      reject(new Error('Haskell engine timeout'));
    }, 10000);

    pendingResolvers.push((result) => {
      clearTimeout(timer);
      resolve(result);
    });

    haskell.stdin.write(cmd + '\n');
  });
}

// ── HTTP Server ────────────────────────────────────────────────
const PORT = 3000;

async function handleRequest(req, res) {
  const parsed = url.parse(req.url, true);
  const pathname = parsed.pathname;

  // CORS headers
  res.setHeader('Access-Control-Allow-Origin', '*');
  res.setHeader('Access-Control-Allow-Methods', 'GET, POST, OPTIONS');
  res.setHeader('Access-Control-Allow-Headers', 'Content-Type');

  if (req.method === 'OPTIONS') {
    res.writeHead(204); res.end(); return;
  }

  // Static file serving
  if (req.method === 'GET' && (pathname === '/' || pathname === '/index.html')) {
    const html = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8');
    res.setHeader('Content-Type', 'text/html; charset=utf-8');
    res.writeHead(200); res.end(html); return;
  }

  // API routes — all POST with JSON body
  if (req.method === 'POST') {
    let body = '';
    req.on('data', d => body += d);
    await new Promise(r => req.on('end', r));

    let data = {};
    try { data = JSON.parse(body); } catch {}

    res.setHeader('Content-Type', 'application/json');

    try {
      let result;

      if (pathname === '/api/generate') {
        const seed = data.seed || Math.floor(Math.random() * 999999);
        const diff = data.difficulty || 'medium';
        result = await askHaskell(`generate ${seed} ${diff}`);

      } else if (pathname === '/api/solve') {
        const gridStr = flattenGrid(data.grid);
        result = await askHaskell(`solve ${gridStr}`);

      } else if (pathname === '/api/hint') {
        const gridStr = flattenGrid(data.grid);
        result = await askHaskell(`hint ${gridStr}`);

      } else if (pathname === '/api/validate') {
        const gridStr = flattenGrid(data.grid);
        result = await askHaskell(`validate ${gridStr}`);

      } else if (pathname === '/api/candidates') {
        const gridStr = flattenGrid(data.grid);
        result = await askHaskell(`candidates ${gridStr}`);

      } else {
        res.writeHead(404); res.end('{"error":"Not found"}'); return;
      }

      res.writeHead(200); res.end(result);
    } catch (err) {
      res.writeHead(500);
      res.end(JSON.stringify({ error: err.message }));
    }
    return;
  }

  res.writeHead(404); res.end('Not found');
}

function flattenGrid(grid) {
  if (!grid) return '0'.repeat(81);
  return grid.flat().join('');
}

spawnHaskell();
const server = http.createServer(handleRequest);
server.listen(PORT, () => {
  console.log(`[Server] listening on http://localhost:${PORT}`);
});
