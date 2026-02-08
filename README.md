CloudDAO is a simple Clarity smart contract that tokenizes distributed compute for AI tasks. Clients escrow “Compute Credits” to post jobs. Registered providers stake tokens, claim jobs, submit results, and get paid on client acceptance. Disputes can be resolved by the contract owner.

Goals
- Minimal, clean implementation focused on core flows
- No cross-contract calls or trait usage
- One Clarity contract with internal fungible token logic (Compute Credits)

Core concepts
- Compute Credits (CC): Internal fungible token used for staking and payments
- Provider: Principal who registers and stakes CC to perform jobs
- Job: Record with metadata hash, reward, deadline, and lifecycle state
- Escrow: Reward locked when a job is created; released to the provider on acceptance or refunded on cancellation/resolution

Main flows
1) Mint CC (owner) → Users receive CC
2) Register provider (stake CC)
3) Submit job (escrow CC reward)
4) Claim job (provider)
5) Submit result (provider)
6) Accept result (client → payout) OR Dispute (client)
7) Resolve dispute (owner → payout or refund, optional provider slashing)

Build & check
- Install clarinet (https://docs.hiro.so/clarinet)
- Run: `clarinet check`

Project structure
- `contracts/compute-pool.clar` – Main contract
- `Clarinet.toml`, `package.json` – Project config
- `docs/` – GitHub PR and commit templates

Security notes
- This is an educational reference, not audited
- No external calls; balances and escrow handled locally
- Admin (contract-owner) can resolve disputes and mint/burn

