SeedVault is a Clarity smart contract that preserves genetic diversity by allowing growers and collectors to register seed accessions, manage inventory, and open simple on-chain offers for exchange. It does not move tokens or STX; instead, it records provenance, inventory, and offer metadata on-chain to coordinate off-chain settlement.

## Goals
- Preserve seed/accession metadata and provenance on-chain.
- Support owner-managed inventory updates (deposit/withdraw).
- Create, cancel, and mark offers as filled without cross-contract calls.
- Keep the design simple: one contract, no traits, no cross-contract calls.

## Core Concepts
- Seed: A registered accession with owner, species, variety name, origin, harvest year, storage method, germination %, quantity and unit.
- Offer: A listing by the seed owner to exchange a given number of units at a stated price in uSTX (informational only; no STX transfers).
- Admin Pause: An emergency switch to pause state-changing functions.

## Data Model (simplified)
- seeds: id => { owner, name, species, origin, harvest-year, storage, germination, quantity, unit, active, created-at, updated-at, traits }
- offers: id => { seed-id, seller, units, price-ustx, status, created-at, updated-at }
- next-seed-id, next-offer-id: monotonically increasing counters

## Typical Flows
1. Register a seed accession:
   - register-seed(name, species, origin, harvest-year, storage, germination, quantity, unit, traits)
2. Update metadata or inventory:
   - update-seed(...), set-seed-active(id, bool), add-quantity(id, units), consume-quantity(id, units)
3. Manage offers:
   - open-offer(seed-id, units, price-ustx)
   - cancel-offer(offer-id)
   - mark-offer-filled(offer-id)

## Non-Goals / Constraints
- No token transfers or cross-contract calls; offer prices are information-only.
- No enumeration of map keys on-chain; read by known id.

## Dev
- One contract: `contracts/seed-vault.clar`.
- Use `clarinet check` to verify the contract.
- No traits used; no external contract calls.

## License
MIT