# shareworker

The server that plans are sent to when someone shares them. It checks that what it's sent is a plan, stores it in Cloudflare's R2 storage under a link made of item names, and removes it again when its owner asks. It runs as a [Cloudflare Worker](https://developers.cloudflare.com/workers/). It isn't deployed, and the app doesn't use it yet.

Opening a shared plan doesn't go through the Worker. The files in storage are served as they are, through Cloudflare's cache.

## What it accepts

| Request | Needs | Does |
|---|---|---|
| `POST /api/plans`, with a `.plan.gz` file as the body | An `X-Turnstile-Token` header, from [Turnstile](https://developers.cloudflare.com/turnstile/) | Stores the plan, and returns its `id`, its `url`, and an `ownerToken` |
| `DELETE /api/plans/<id>` | An `Authorization: Bearer <ownerToken>` header | Removes the plan, and Cloudflare's copies of it |

The owner's token is only ever given out once. The Worker stores a hash of it, so a lost token can't be recovered.

A plan can be up to 512 KB, and 2 MB once it's decompressed. `SharedPlan` says what is and isn't checked.

## Running it

It needs its own packages, which are kept apart from the site's:

```bash
npm install --prefix shareworker
```

Then, with `sbt ~shareworker/fastLinkJS` running to compile it, start it on port 8787:

```bash
npm run shareworker
```

Shared plans are kept in `shareworker/.wrangler`, and nothing is sent to Cloudflare except the Turnstile check, which uses a test key that accepts any token. To share a plan:

```bash
curl -X POST -H "X-Turnstile-Token: test" --data-binary @my.plan.gz http://localhost:8787/api/plans
```

`sbt shareworker/test` runs its tests, which need neither the packages nor a running Worker.
