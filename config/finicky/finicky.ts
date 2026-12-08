// https://github.com/johnste/finicky/wiki/Configuration

let { localizedName, name } = finicky.getSystemInfo();

const isWorkComputer = localizedName.startsWith('COMP_');

// Slack hostnames mapped to team IDs, from Slack's storage/root-state.json.
// These live in the gitignored slack-teams.local.js next to this file. The
// template-literal require lets the bundle build when that file is missing.
let slackTeams = {};
try {
  const name = 'slack-teams';
  slackTeams = require(`./${name}.local.js`).default;
} catch {}

const slackArchivePath = /^\/archives\/([A-Z0-9]+)(?:\/p(\d{7,}))?\/?$/;

export default {
  // All my work computers have had long generated names starting with COMP_, so
  // I use that to decide if I'm using Google Chrome or Firefox by default.
  defaultBrowser: isWorkComputer ? 'Google Chrome' : 'Firefox',
  options: {
    logRequests: true,
  },
  handlers: [
    {
      // This works in concert with the zoom rewrite section below to open Zoom
      // links in the Zoom app.
      match: /zoom\.us\/join/,
      browser: "us.zoom.xos"
    },
    {
      // Deep links produced by the Slack rewrite below.
      match: (url) => url.protocol === "slack:",
      browser: "Slack"
    },
    {
      // Force Spotify links to actually open in the Spotify app
      match: finicky.matchHostnames("open.spotify.com"),
      browser: "Spotify"
    },
    {
      // Force Discord links to open in the Discord app
      match: "https://discord.com/*",
      url: { protocol: "discord" },
      browser: "Discord",
    },
    {
      // Open YouTube and Steam URLs in Firefox so I can have my work profile in Google,
      // and personal stuff in firefox.
      match: finicky.matchHostnames([
        'store.steampowered.com',
        'www.youtube.com',
        'm.youtube.com',
        'youtube.com',
        'youtu.be'
      ]),
      browser: 'Firefox'
    },
    {
      // Open package tracking links in Firefox.
      match: finicky.matchHostnames([
        'parcel.app',
      ]),
      browser: 'Firefox'
    },
    {
      // Ensure personal projects open in Firefox.
      match: [
        'github.com/belak/*',
        'github.com/seabird-chat/*'
      ],
      browser: 'Firefox'
    },
    {
      // Open any link from Slack which doesn't match the above rules in Google Chrome. This allows us to have specific URLs opened in specific browsers and fall back to checking based on
      match: (url, { opener }) => opener?.bundleId === "com.tinyspeck.slackmacgap",
      browser: "Google Chrome"
    },
    {
      // Open any link from Discord in Firefox
      match: (url, { opener }) => opener?.bundleId === "com.hnc.Discord",
      browser: "Firefox"
    },
    {
      // Open any link from Obsidian in Firefox
      match: (url, { opener }) => opener?.bundleId === "md.obsidian",
      browser: "Firefox"
    },
  ],

  rewrite: [
    {
      // Rewrite Slack archive links to slack:// deep links so they open in the
      // app. Permalink timestamps drop the dot, so p1234567890123456 becomes
      // 1234567890.123456.
      match: (url) =>
        Object.hasOwn(slackTeams, url.host) && slackArchivePath.test(url.pathname),
      url: (url) => {
        const [, channel, digits] = url.pathname.match(slackArchivePath);
        const team = slackTeams[url.host];
        let deepLink = `slack://channel?team=${team}&id=${channel}`;
        if (digits) {
          deepLink += `&message=${digits.slice(0, -6)}.${digits.slice(-6)}`;
        }
        return deepLink;
      }
    },
    {
      // Rewrite Zoom "join" links to be protocol links so they work properly
      // with the Zoom app.
      match: (url) => url.host.includes("zoom.us") && /\/j\/\d+/.test(url.pathname),
      url: (url) => {
        const conf = url.pathname.match(/\/j\/(\d+)/)[1];
        const pwd = url.searchParams.get("pwd");
        const pass = pwd ? `&pwd=${encodeURIComponent(pwd)}` : "";
        return `zoommtg://${url.host}/join?confno=${conf}${pass}`;
      }
    }
  ]
}
