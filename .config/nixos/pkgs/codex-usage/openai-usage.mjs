// Standalone Codex subscription probe: node scripts/openai-usage.mjs
import { ModelRuntime, readStoredCredential } from '@earendil-works/pi-coding-agent';

const provider = 'openai-codex';
// Internal ChatGPT endpoint used by pi-openai-usage; not a public API contract.
const endpoint = 'https://chatgpt.com/backend-api/wham/usage';
const quotaWindows = [[18_000, 'five_hour'], [604_800, 'seven_day']];

function accountIdFromToken(token) {
  try {
    const payload = JSON.parse(Buffer.from(token.split('.')[1], 'base64url').toString('utf8'));
    const id = payload['https://api.openai.com/auth']?.chatgpt_account_id;
    return typeof id === 'string' && id ? id : undefined;
  } catch {
    return undefined;
  }
}

function formatDuration(seconds) {
  if (seconds < 60) return `${seconds}s`;
  const days = Math.floor(seconds / 86_400);
  const hours = Math.floor(seconds / 3_600) % 24;
  const minutes = Math.floor(seconds / 60) % 60;
  return [days && `${days}d`, hours && `${hours}h`, minutes && `${minutes}m`].filter(Boolean).join(' ');
}

async function main() {
  if (readStoredCredential(provider)?.type !== 'oauth') {
    throw new Error('No Pi Codex OAuth login found. Sign in to OpenAI Codex via Pi’s /login and try again.');
  }

  let token;
  try {
    const runtime = await ModelRuntime.create({ modelsPath: null, refreshOnCreate: false });
    token = (await runtime.getAuth(provider, { signal: AbortSignal.timeout(10_000) }))?.auth.apiKey;
  } catch {
    throw new Error('Pi could not resolve or refresh the Codex login. Try signing in again.');
  }
  const accountId = token && accountIdFromToken(token);
  if (!accountId) throw new Error('Pi did not return a Codex OAuth token with a ChatGPT account ID.');

  let response;
  try {
    response = await fetch(endpoint, {
      headers: { accept: 'application/json', authorization: `Bearer ${token}`, 'chatgpt-account-id': accountId },
      redirect: 'error',
      signal: AbortSignal.timeout(10_000),
    });
  } catch {
    throw new Error('Could not reach the ChatGPT usage endpoint (network error or timeout).');
  }
  if (!response.ok) throw new Error(`ChatGPT usage endpoint returned HTTP ${response.status}.`);

  const data = await response.json().catch(() => {
    throw new Error('ChatGPT usage endpoint did not return valid JSON.');
  });
  const limits = data?.rate_limit;
  // A weekly-only plan can report its weekly limit as the primary window.
  const windows = [limits?.primary_window, limits?.secondary_window];
  const now = Date.now();
  const result = { five_hour: null, seven_day: null, reset_in: null };
  let lowestRemaining = Infinity;
  let selectedResetInSeconds = null;
  for (const [seconds, key] of quotaWindows) {
    const window = windows.find(w => w?.limit_window_seconds === seconds);
    if (!window || !Number.isFinite(window.used_percent)) continue;
    const remaining = Math.max(0, Math.min(100, 100 - window.used_percent));
    const reset = Number.isFinite(window.reset_at) ? new Date(window.reset_at * 1000)
      : Number.isFinite(window.reset_after_seconds) ? new Date(now + window.reset_after_seconds * 1000)
      : undefined;
    const resetTime = reset?.getTime();
    const hasReset = Number.isFinite(resetTime);
    result[key] = {
      remaining_percent: remaining,
      reset_at: hasReset ? reset.toISOString() : null,
    };

    // Report the tightest quota's reset; use the sooner known reset on a tie.
    const resetInSeconds = hasReset ? Math.max(0, Math.ceil((resetTime - now) / 1000)) : null;
    if (remaining < lowestRemaining || (remaining === lowestRemaining && resetInSeconds !== null &&
      (selectedResetInSeconds === null || resetInSeconds < selectedResetInSeconds))) {
      lowestRemaining = remaining;
      selectedResetInSeconds = resetInSeconds;
    }
  }
  if (!result.five_hour && !result.seven_day) throw new Error('ChatGPT returned no recognized Codex quota windows.');
  if (selectedResetInSeconds !== null) result.reset_in = formatDuration(selectedResetInSeconds);
  console.log(JSON.stringify(result));
}

main().catch(error => {
  console.error(`OpenAI usage: ${error.message}`);
  process.exitCode = 1;
});
