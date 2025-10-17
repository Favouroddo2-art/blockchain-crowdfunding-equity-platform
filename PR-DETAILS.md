# Security Token Platform

This pull request implements a blockchain-based equity crowdfunding platform using Clarity smart contracts. The platform enables startups to raise capital by issuing security tokens that represent equity to investors, with built-in regulatory compliance features.

## Features

- **Security Token Issuance**: Compliant security tokens representing startup equity with built-in regulatory restrictions
  - KYC/AML verification
  - Investor accreditation verification
  - Transfer restrictions based on securities laws
  - Vesting schedules and lock-up periods

- **Automated Dividend Distribution**: Distributes profits to tokenholders based on ownership
  - Automated calculations based on ownership percentages
  - Tax withholding for different jurisdictions
  - Transparent financial reporting

- **Governance System**: Enables tokenholders to participate in corporate decision making
  - Proposal creation and voting
  - Configurable voting thresholds
  - Execution of passed proposals

## Technical Implementation

The implementation consists of two main contracts:

1. `security-token-issuance.clar`: Handles token creation, investor verification, and compliance
2. `dividend-distribution-automator.clar`: Manages dividend distribution and governance

Both contracts follow Clarity best practices and include comprehensive error handling.

## Testing

All code has been verified with `clarinet check` to ensure syntactic correctness and type safety.