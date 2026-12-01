# Changelog

## 0.1.0.0 - 2026-12-01

### Major features
- Typed Haskell client for the Nodecode inference API (`https://api.nodecode.ai/v1`).
- Chat completions (`POST /v1/chat/completions`) and incremental Server-Sent Events streaming (`streamChatCompletion`) with first-class `reasoning` and `reasoning_content` extraction.
- Models catalog (`GET /v1/models`, `GET /v1/models/{id}`) with live pricing, long-context thresholds, and onboarding links (works without an API key).
- Account usage (`GET /v1/usage`) with plan allowance and prepaid micro-unit balance conversion (`balanceAmount`).
- Image generation (`POST /v1/images/generations`) with base64 decoding (`decodeImageBytes`).
- Structured `NodecodeError` and `ApiError` types including `RefillInfo` for HTTP 402 responses and helpers (`isInsufficientBalance`, `isRateLimited`, `isUnauthorized`).
