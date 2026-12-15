# Security Policy

## Supported Versions

| Version          | Supported                               |
| ---------------- | --------------------------------------- |
| `2.5.x` (`main`) | :white_check_mark:                      |
| `< 2.5`          | :x: see below for distribution packages |

Releases older than `2.5.x` get no new release: the fix is to update. For older versions still shipped by maintained distributions (Debian, Ubuntu, NixOS, ...), we send a patch to the distribution's bug tracker when the advisory is published, if the fix is small enough for a stable update and needs no dependency upgrade. Otherwise, the advisory explains how to avoid the affected feature. Whether and when a patch ships is up to the distribution.

If you find a vulnerability in an unsupported version, please tell us. We will assess the risk and guide you accordingly.

## What We Consider a Vulnerability

Security is a contract between what Liquidsoap guarantees and what a script is responsible for. The [security model](https://www.liquidsoap.info/doc-dev/security.html) describes both sides for users, and the [security specification](src/spec/security.md) states the full model, how issues are rated and the list of security contracts.

## Reporting Security Issues

Please do not open a public issue. Use the ["Report a vulnerability"](https://github.com/savonet/liquidsoap/security/advisories/new) form of the GitHub Security Advisory tab instead: only the maintainers can see your report.

## Responsible Disclosure

We kindly ask you not to disclose any vulnerability publicly until we have addressed it. We aim to respond promptly to your report and give you an estimated timeline for a fix.

## How We Publish a Fix

Once a fix is ready:

1. We agree on a disclosure date with the reporter.
2. On that date, we publish the fixed release, the advisory on [www.liquidsoap.info/security](https://www.liquidsoap.info/security/) and on GitHub, and announce it on our usual channels.
3. We send patches to the affected distributions, and update the packages we maintain or contribute to: opam, NixOS, Homebrew.

Reporters are credited in the advisory, under the name they choose.

## Security Advisories

Fixed vulnerabilities are published at [www.liquidsoap.info/security](https://www.liquidsoap.info/security/), with the affected versions, how to check whether you are affected and where to get the fix.
