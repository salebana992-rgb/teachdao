TeachDAO is a simple, single-contract Clarity DAO that lets members propose and vote to reward excellent teachers. It stores decisions and reward tallies on-chain for transparency. For simplicity, rewards are tracked in uSTX as an internal ledger (no external transfers or trait usage).

Key properties:
- Single contract, no cross-contract calls or traits
- Proposal and voting system with member-weighted votes
- Admin (the contract deployer) manages members, teachers, and DAO parameters
- Executed proposals increment a teacher’s cumulative reward ledger

## Components

- Teacher registry: add/deactivate teachers; tracks total rewards granted by executed proposals
- Membership: principals with assigned voting power; managed by the admin
- Governance: proposals to grant rewards to teachers, member voting, quorum and period controls

## Basic Flow
1. Admin adds members with voting power using `join-dao`.
2. Admin registers teachers with `add-teacher`.
3. Any member can create a reward proposal with `make-proposal`.
4. Members vote `vote` within the voting window.
5. Anyone can call `execute-proposal` after the voting period ends; if it meets quorum, the teacher’s `total-rewards` is increased.

This design yields a transparent, on-chain record of teacher recognition while keeping the implementation clean and minimal.

## Commands

- Create new contract (already done):
  - `clarinet contract new teach-dao`
- Lint/typecheck (syntax/type checks):
  - `clarinet check`

## Development Notes

- No cross-contract calls or trait usage
- Uses only builtin Clarity features
- Rewards are recorded in an internal ledger field `total-rewards` (uSTX)

## Testing locally

Run type/syntax checks:

```bash
clarinet check
```

If it fails, open `contracts/teach-dao.clar`, fix, and re-run the check.
