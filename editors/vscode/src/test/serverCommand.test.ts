import * as assert from 'assert'

import { binarySpawnCommand, resolveWindowsCommand } from '../serverCommand'

suite('Server command', () => {
  const files = new Set([
    "C:\\tools\\plasmon.bat",
    "C:\\Program Files\\plasmon\\plasmon.exe",
    "C:\\Program Files\\plasmon\\plasmon.cmd",
    "C:\\a%b\\plasmon.bat"
  ])
  const isFile = (p: string) => files.has(p)
  const env = { Path: "C:\\Windows;C:\\tools", PATHEXT: ".COM;.EXE;.BAT;.CMD" }
  const args = ["server", "--sourcepath", "--sourcepath-mode=logical", "--auto=false"]

  test('no shell outside of Windows', () => {
    assert.deepStrictEqual(
      binarySpawnCommand("/some dir/plasmon", args, "linux", env, () => true),
      { command: "/some dir/plasmon", args, shell: false }
    )
  })

  test('looks for commands in PATH, with PATHEXT extensions', () => {
    assert.strictEqual(resolveWindowsCommand("plasmon", env, isFile), "C:\\tools\\plasmon.bat")
    assert.strictEqual(resolveWindowsCommand("plasmon.bat", env, isFile), "C:\\tools\\plasmon.bat")
    assert.strictEqual(
      resolveWindowsCommand("C:\\Program Files\\plasmon\\plasmon", env, isFile),
      "C:\\Program Files\\plasmon\\plasmon.exe"
    )
    assert.strictEqual(resolveWindowsCommand("other", env, isFile), undefined)
  })

  test('no shell for executables on Windows', () => {
    assert.deepStrictEqual(
      binarySpawnCommand("C:\\Program Files\\plasmon\\plasmon.exe", args, "win32", env, isFile),
      { command: "C:\\Program Files\\plasmon\\plasmon.exe", args, shell: false }
    )
  })

  test('quoted batch files on Windows', () => {
    assert.deepStrictEqual(
      binarySpawnCommand("plasmon", args, "win32", env, isFile),
      { command: "\"C:\\tools\\plasmon.bat\"", args, shell: true }
    )
    assert.deepStrictEqual(
      binarySpawnCommand("C:\\Program Files\\plasmon\\plasmon.cmd", args, "win32", env, isFile),
      { command: "\"C:\\Program Files\\plasmon\\plasmon.cmd\"", args, shell: true }
    )
  })

  test('nothing cmd.exe would interpret', () => {
    assert.throws(() =>
      binarySpawnCommand("plasmon", ["--sourcepath-mode=logical&calc"], "win32", env, isFile)
    )
    assert.throws(() => binarySpawnCommand("plasmon", ["a b"], "win32", env, isFile))
    assert.throws(() => binarySpawnCommand("C:\\a%b\\plasmon.bat", args, "win32", env, isFile))
  })
})
