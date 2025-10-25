Self-service Farmer KYC registry (farmer-kyc-v3)

Overview
Adds an independent, self-service farmer profile registry allowing principals to register, update, and deactivate their profile without cross-contract calls. Useful for micro-insurance onboarding and consent tracking.

Technical Implementation
- New contract: contracts/farmer-kyc-v3.clar
- Data: map farmer-profiles { meta-hash: (buff 32), active: bool, created-at: uint, updated-at: uint }
- Public fns: register-self, update-meta, deactivate-self
- Read-only fns: is-registered, get-profile
- Error constants: u100 (already registered), u101 (not registered)
- Clarity v3-friendly patterns and typed error constants

Testing & Validation
•  ? clarinet check passes locally
•  ? npm tests (if present) pass
•  ? GitHub Actions CI added (provided snippet + valid Clarinet CI)
•  ? LF line endings normalized
