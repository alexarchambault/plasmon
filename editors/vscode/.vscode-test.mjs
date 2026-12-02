import { defineConfig } from '@vscode/test-cli';
import * as fs from 'fs';
import * as os from 'os';
import * as path from 'path';

// VSCode puts a socket in its user data directory, whose path can't be longer than ~107
// characters: the default one, under .vscode-test/ in the checkout, is too long in deep checkouts
const userDataDir = fs.mkdtempSync(path.join(os.tmpdir(), 'plasmon-vscode-test-'));
process.on('exit', () => fs.rmSync(userDataDir, { recursive: true, force: true }));

export default defineConfig({
  files: 'out/test/**/*.test.js',
  launchArgs: ['--user-data-dir', userDataDir, '--disable-extensions'],
});
