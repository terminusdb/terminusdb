const fs = require('fs/promises')
const path = require('path')
const exec = require('util').promisify(require('child_process').exec)
const { expect } = require('chai')
const { util } = require('../lib')

describe('cli-options', function () {
  let dbSpec
  let dbPath
  let envs

  async function execEnv (command) {
    return exec(command, { env: envs })
  }

  before(async function () {
    this.timeout(200000)
    const testDir = path.join(__dirname, '..')
    dbPath = util.testDbPath(testDir)
    envs = { ...process.env, TERMINUSDB_SERVER_DB_PATH: dbPath }
    {
      const r = await execEnv(`${util.terminusdbScript()} store init --force`)
      expect(r.stdout).to.match(/^Successfully initialised database/)
    }
    dbSpec = `admin/${util.randomString()}`
    {
      const r = await execEnv(`${util.terminusdbScript()} db create ${dbSpec}`)
      expect(r.stdout).to.match(new RegExp(`^Database created: ${dbSpec}`))
    }
  })

  after(async function () {
    const r = await execEnv(`${util.terminusdbScript()} db delete ${dbSpec}`)
    expect(r.stdout).to.match(new RegExp(`^Database deleted: ${dbSpec}`))
    await fs.rm(dbPath, { recursive: true, force: true })
  })

  describe('command line options report correct errors', function () {
    // This may depend on prolog version!
    it('nice error for bad switch', async function () {
      const r = await execEnv(`${util.terminusdbScript()} db create admin/bar -g foo`)
      const errorPattern = /(ERROR: The command line option "g" does not exist for the command "db create")|(ERROR: Unknown command line option).*/
      expect(r.stderr).to.match(new RegExp(errorPattern))
    })

    it('nice error for bad type', async function () {
      const r = await execEnv(`${util.terminusdbScript()} db create admin/bar --public=foo`)
      const errorPattern = /ERROR: flag 'public': expected atom parsable as boolean, found 'foo'.*/
      expect(r.stdout).to.match(new RegExp(errorPattern))
    })

    it('nice error for bad shortflag option', async function () {
      const r = await execEnv(`${util.terminusdbScript()} db list admin/bar -b=true`)
      const errorPattern = /ERROR: The command line does not accept -<shortflag>=<value> syntax in the command "db list".*/
      expect(r.stderr).to.match(new RegExp(errorPattern))
    })
  })

  describe('storage location', function () {
    let storeEnvs

    before(function () {
      // TERMINUSDB_SERVER_DB_PATH wins over the store root variables, so
      // it must be absent for these to mean anything — and the docker
      // test image exports TERMINUSDB_STORE itself, which would collide
      // with the alias under test.
      storeEnvs = { ...process.env }
      delete storeEnvs.TERMINUSDB_SERVER_DB_PATH
      delete storeEnvs.TERMINUSDB_STORE
      delete storeEnvs.TERMINUSDB_STORAGE
    })

    it('store init --store initializes at the given root', async function () {
      const root = path.join(__dirname, '..', `store-opt-${util.randomString()}`)
      try {
        const r = await exec(`${util.terminusdbScript()} store init --store ${root}`, { env: storeEnvs })
        expect(r.stdout).to.match(/^Successfully initialised database/)
        const stat = await fs.stat(path.join(root, 'db'))
        expect(stat.isDirectory()).to.be.true
      } finally {
        await fs.rm(root, { recursive: true, force: true })
      }
    })

    it('TERMINUSDB_STORAGE is an alias for TERMINUSDB_STORE', async function () {
      const root = path.join(__dirname, '..', `store-alias-${util.randomString()}`)
      try {
        const r = await exec(`${util.terminusdbScript()} store init`, { env: { ...storeEnvs, TERMINUSDB_STORAGE: root } })
        expect(r.stdout).to.match(/^Successfully initialised database/)
        const stat = await fs.stat(path.join(root, 'db'))
        expect(stat.isDirectory()).to.be.true
      } finally {
        await fs.rm(root, { recursive: true, force: true })
      }
    })

    it('setting both store variables is an error', async function () {
      const root = path.join(__dirname, '..', `store-conflict-${util.randomString()}`)
      try {
        await exec(`${util.terminusdbScript()} store init`, { env: { ...storeEnvs, TERMINUSDB_STORE: root, TERMINUSDB_STORAGE: root } })
        expect.fail('init should have failed')
      } catch (e) {
        expect(e.stderr + e.stdout).to.match(/aliases for the same storage root/)
      } finally {
        await fs.rm(root, { recursive: true, force: true })
      }
    })
  })
})
