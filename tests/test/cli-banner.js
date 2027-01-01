const path = require('path')
const fs = require('fs/promises')
const exec = require('util').promisify(require('child_process').exec)
const { expect } = require('chai')
const { util } = require('../lib')

describe('cli-banner', function () {
  this.timeout(60000)
  let dbPath
  let envs

  // Run the binary in a pseudo-terminal through python's pty module
  // (portable across the linux CI runners and macOS dev machines) and
  // return the merged raw output, escape bytes included.
  async function execPty (args, extraEnv = {}) {
    const script = util.terminusdbScript()
    const py = [
      'import pty, sys',
      'pty.spawn(' + JSON.stringify([script, ...args]) + ')',
    ].join(';')
    const r = await exec(`python3 -c '${py}'`, { env: { ...envs, ...extraEnv } })
    return r.stdout + r.stderr
  }

  before(async function () {
    const testDir = path.join(__dirname, '..')
    dbPath = util.testDbPath(testDir)
    envs = { ...process.env, TERMINUSDB_SERVER_DB_PATH: dbPath }
  })

  after(async function () {
    await fs.rm(dbPath, { recursive: true, force: true })
  })

  it('prints no banner when output is piped', async function () {
    const r = await exec(`${util.terminusdbScript()} store init --key root --force`, { env: envs })
    expect(r.stdout + r.stderr).to.not.include('████')
    expect(r.stdout + r.stderr).to.not.include('\x1b')
    expect(r.stdout).to.match(/^Successfully initialised database/)
  })

  it('shows the banner in a terminal', async function () {
    const out = await execPty(['store', 'init', '--key', 'root', '--force'])
    expect(out).to.include('████')
    expect(out).to.include('TerminusDB')
    expect(out).to.include('terminusdb.com/docs')
    expect(out).to.include('\x1b')
  })

  it('prints the art without escape codes when NO_COLOR is set', async function () {
    const out = await execPty(['store', 'init', '--key', 'root', '--force'], { NO_COLOR: '1' })
    expect(out).to.include('████')
    expect(out).to.include('terminusdb.com/docs')
    expect(out).to.not.include('\x1b')
  })

  it('stays quiet when TERMINUSDB_NO_BANNER is set', async function () {
    const out = await execPty(['store', 'init', '--key', 'root', '--force'], { TERMINUSDB_NO_BANNER: '1' })
    expect(out).to.not.include('▗▖')
  })

  it('shows no banner when init fails in a terminal', async function () {
    await exec(`${util.terminusdbScript()} store init --key root --force`, { env: envs })
    const out = await execPty(['store', 'init', '--key', 'root'])
    expect(out).to.not.include('▗▖')
    expect(out).to.include('already')
  })

  // Spawn serve and watch its output for a marker line with a deadline —
  // no fixed sleeps: fast machines do not wait, slow ones (the static
  // binary pays the foreign-library extraction on every invocation) do
  // not flake. Returns the merged output captured up to the kill.
  async function bootServe (port, marker, extraEnv = {}, deadlineMs = 45000) {
    const { spawn } = require('child_process')
    const proc = spawn(util.terminusdbScript(), ['serve', '--port', String(port)], {
      env: { ...envs, ...extraEnv },
    })
    let out = ''
    let resolveSeen
    const seen = new Promise((resolve) => { resolveSeen = resolve })
    // Event-driven: the kill fires in the same tick the marker's chunk
    // lands — no poll interval compounding across a test suite. A boot
    // that crashes instead resolves too, so failure detection is equally
    // instant rather than a deadline wait.
    const check = (d) => {
      out += d
      if (out.includes(marker)) resolveSeen()
    }
    proc.stdout.on('data', check)
    proc.stderr.on('data', check)
    proc.on('exit', resolveSeen)
    await Promise.race([
      seen,
      new Promise((resolve) => setTimeout(resolve, deadlineMs)),
    ])
    proc.kill('SIGTERM')
    // Escalate if graceful shutdown outlasts two seconds — a hung boot
    // should not cost the rest of the deadline.
    await Promise.race([
      new Promise((resolve) => proc.on('exit', resolve)),
      new Promise((resolve) => setTimeout(() => { proc.kill('SIGKILL'); resolve() }, 2000)),
    ])
    return out
  }

  it('boots serve without auto-optimize noise', async function () {
    await exec(`${util.terminusdbScript()} store init --key root --force`, { env: envs })
    const out = await bootServe(6481, 'Listening on', { TERMINUSDB_LOG_LEVEL: 'INFO' })
    expect(out).to.include('Listening on')
    expect(out).to.not.include('auto-optimize plugin loaded')
  })

  it('warns on boot when the optimizer is disabled', async function () {
    const out = await bootServe(6482, 'Listening on', { TERMINUSDB_ENABLE_OPTIMIZER: '0', TERMINUSDB_LOG_LEVEL: 'INFO' })
    expect(out).to.include('auto-optimize inactive')
  })

  it('treats init as a shortcut for store init', async function () {
    const r = await exec(`${util.terminusdbScript()} init --key root --force`, { env: envs })
    expect(r.stdout).to.match(/^Successfully initialised database/)
  })

  it('prints the version for -v without a banner when piped', async function () {
    const r = await exec(`${util.terminusdbScript()} -v`, { env: envs })
    expect(r.stdout).to.match(/^TerminusDB v/)
    expect(r.stdout + r.stderr).to.not.include('████')
  })

  it('folds version and store into the banner in a terminal', async function () {
    const out = await execPty(['-v'])
    const plain = out.replace(new RegExp(String.fromCharCode(27) + '\\[[0-9;]*m', 'g'), '')
    expect(plain).to.include('terminusdb-store v')
    expect(plain).to.include('https://terminusdb.com/docs')
    expect(plain).to.not.include('version control for your data')
    // version information appears once, inside the banner, not duplicated below
    expect(plain.split('terminusdb-store v').length - 1).to.equal(1)
  })
})
