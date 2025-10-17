# Blockchain Crowdfunding Equity Platform

A decentralized equity crowdfunding platform built on the Stacks blockchain using Clarity smart contracts. This platform allows startups to raise capital by issuing security tokens to investors, with automated compliance, transparent cap table management, and programmable dividend distributions.

## Overview

This platform provides:
- Compliant security token issuance representing startup equity
- Automated dividend distribution based on token ownership
- Investor accreditation verification and KYC/AML compliance
- Transfer restrictions based on securities laws
- Management of vesting schedules and lock-up periods
- Transparent financial reporting to all stakeholders
- Voting rights for corporate governance decisions

## Smart Contracts

The platform consists of two primary smart contracts:

1. **Security Token Issuance Contract** (`security-token-issuance.clar`):
   - Mints compliant security tokens representing startup equity
   - Implements investor accreditation verification
   - Enforces transfer restrictions based on securities laws
   - Manages vesting schedules and lock-up periods

2. **Dividend Distribution Automator Contract** (`dividend-distribution-automator.clar`):
   - Calculates and distributes profits to tokenholders automatically
   - Handles tax withholding requirements for different jurisdictions
   - Provides transparent financial reporting
   - Manages voting rights for corporate governance decisions

## Development

This project is built using [Clarinet](https://github.com/hirosystems/clarinet), a Clarity development tool. To get started:

```bash
# Install dependencies
npm install

# Run tests
npm test

# Check contract syntax
clarinet check
```

## License

This project is licensed under the MIT License.