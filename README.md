# Plotlease

Tokenized land lease contracts for micro-leases in informal settlements on Stacks blockchain.

## Overview

Plotlease enables landowners to register plots and create tokenized lease agreements with transparent payment processing, dispute resolution, and transferable lease rights through fungible tokens.

## Features

- **Plot Registration**: Register land plots with coordinates, size, and lease rates
- **Lease Creation**: Create time-based lease agreements with automatic payment processing
- **Tokenization**: Convert lease rights into transferable fungible tokens
- **Dispute Resolution**: Built-in dispute mechanism for lease conflicts
- **Payment Automation**: Automatic payment distribution with platform fees

## Contract Functions

### Plot Management

```clarity
(register-plot coordinates size-sqm lease-rate-per-block)
```
Register a new plot for leasing.

```clarity
(update-plot-rate plot-id new-rate)
```
Update lease rate for available plots.

### Lease Operations

```clarity
(create-lease plot-id duration-blocks)
```
Create a new lease agreement with upfront payment.

```clarity
(end-lease lease-id)
```
Terminate lease and distribute payments.

### Tokenization

```clarity
(tokenize-lease lease-id)
```
Convert lease rights into transferable tokens.

```clarity
(transfer-lease-token token-id recipient)
```
Transfer tokenized lease rights to another user.

### Dispute Resolution

```clarity
(create-dispute lease-id reason)
```
File a dispute against an active lease.

```clarity
(resolve-dispute dispute-id resolution)
```
Resolve dispute (admin only).

## Read-Only Functions

- `get-plot`: Retrieve plot information
- `get-lease`: Retrieve lease details
- `get-lease-token`: Get token information
- `get-user-plots`: List user's plots
- `get-user-leases`: List user's leases
- `is-lease-active`: Check lease status
- `get-platform-stats`: Platform statistics

## Usage Example

1. **Register Plot**:
   ```clarity
   (contract-call? .plotlease register-plot {x: u100, y: u200} u1000 u50)
   ```

2. **Create Lease**:
   ```clarity
   (contract-call? .plotlease create-lease u0 u1440)
   ```

3. **Tokenize Lease**:
   ```clarity
   (contract-call? .plotlease tokenize-lease u0)
   ```

4. **Transfer Token**:
   ```clarity
   (contract-call? .plotlease transfer-lease-token u0 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
   ```

## Error Codes

- `u100`: Unauthorized access
- `u101`: Resource not found
- `u102`: Invalid amount
- `u103`: Lease expired
- `u104`: Lease already active
- `u105`: Insufficient payment
- `u106`: Resource already exists
- `u107`: Invalid coordinates
- `u108`: Dispute already exists

## Platform Fees

Default platform fee: 2.5% of lease payments, automatically deducted when leases end.

## Deployment

Deploy using Clarinet:

```bash
clarinet deployments generate --devnet
clarinet deployments apply
```

