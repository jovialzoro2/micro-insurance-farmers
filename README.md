# Micro-Insurance for Farmers Smart Contract

A Clarity smart contract system providing micro-insurance coverage for farmers on the Stacks blockchain.

## Overview

This project implements a decentralized micro-insurance platform specifically designed for small-scale farmers. The system enables farmers to purchase affordable insurance policies that protect against crop losses due to weather events, pests, or other covered risks.

## Features

- **Policy Creation**: Farmers can create insurance policies with customizable coverage amounts and premiums
- **Premium Payments**: Simple premium payment system with flexible payment schedules  
- **Claims Processing**: Automated claims processing with verification mechanisms
- **Risk Assessment**: Dynamic risk parameter management for different crop types and regions
- **Payout Management**: Secure and timely payout distribution to validated claims

## Smart Contracts

### micro-insurance.clar
The main insurance contract handling policy creation, premium payments, claims processing, and payouts.

### risk-parameters.clar  
Supporting contract for managing risk assessment parameters, coverage rates, and premium calculations.

## Getting Started

1. Install Clarinet: https://docs.hiro.so/clarinet
2. Clone this repository
3. Run `clarinet check` to validate contracts
4. Run `clarinet test` to execute test suites
5. Deploy to testnet with `clarinet deploy`

## Testing

Run the test suite:
```bash
npm test
```

Check contract syntax:
```bash
clarinet check
```

## Architecture

The system uses a two-contract architecture:
- Main insurance contract for core functionality
- Risk parameters contract for configuration management
- No cross-contract calls for simplicity and security

## License

This project is open source and available under the MIT License.
