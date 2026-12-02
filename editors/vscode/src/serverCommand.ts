// How to spawn the Plasmon server binary, without the 'vscode' module so that it can be tested
// on its own.

import * as path from 'path'

export interface SpawnCommand {
  command: string
  args: string[]
  shell: boolean
}

/** The sourcepath modes the server accepts */
export const sourcepathModes = ["logical", "classic"]

function envValue(env: NodeJS.ProcessEnv, name: string): string | undefined {
  // Environment variable names are case-insensitive on Windows (`Path`, `PATH`, …)
  const key = Object.keys(env).find((k) => k.toUpperCase() === name)
  return key === undefined ? undefined : env[key]
}

/**
 * The file `command` runs on Windows, looked up the way the shell does: as is if it has an
 * extension, then with those of PATHEXT, in the directories of PATH if it has no directory.
 * Unlike the shell, the current directory isn't looked into (it's the workspace).
 */
export function resolveWindowsCommand(
  command: string,
  env: NodeJS.ProcessEnv,
  isFile: (p: string) => boolean
): string | undefined {
  const extensions = (envValue(env, "PATHEXT") ?? ".COM;.EXE;.BAT;.CMD")
    .split(";")
    .filter((ext) => ext.length > 0)
    .map((ext) => ext.toLowerCase())
  const candidates = (base: string) =>
    (path.win32.extname(base) ? [base] : []).concat(extensions.map((ext) => base + ext))
  const hasDir = command.includes("\\") || command.includes("/")
  const dirs = hasDir
    ? [""]
    : (envValue(env, "PATH") ?? "").split(";").filter((dir) => dir.length > 0)
  for (const dir of dirs)
    for (const candidate of candidates(dir ? path.win32.join(dir, command) : command))
      if (isFile(candidate))
        return candidate
  return undefined
}

/**
 * How to spawn `binary` with `args`
 *
 * No shell, but for batch files on Windows, that Node only runs through `cmd.exe`. The command
 * line `cmd.exe` gets is then made of the quoted binary and of arguments that the shell leaves
 * alone, or this throws.
 */
export function binarySpawnCommand(
  binary: string,
  args: string[],
  platform: NodeJS.Platform,
  env: NodeJS.ProcessEnv,
  isFile: (p: string) => boolean
): SpawnCommand {
  if (platform !== "win32")
    return { command: binary, args, shell: false }
  const resolved = resolveWindowsCommand(binary, env, isFile) ?? binary
  const ext = path.win32.extname(resolved).toLowerCase()
  if (ext !== ".bat" && ext !== ".cmd")
    return { command: resolved, args, shell: false }
  // Within quotes, cmd.exe still expands %…%, and nothing escapes quotes
  if (/["%\r\n]/.test(resolved))
    throw new Error(`Cannot run ${resolved}: its path has characters cmd.exe would interpret`)
  const unsafe = args.find((arg) => !/^[\w.:=/\\-]+$/.test(arg))
  if (unsafe !== undefined)
    throw new Error(`Cannot run ${resolved} with argument '${unsafe}': cmd.exe would interpret it`)
  return { command: `"${resolved}"`, args, shell: true }
}
