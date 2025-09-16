# DeFi Lending Protocol

A decentralized lending protocol that allows users to lend and borrow cryptocurrencies with algorithmic interest rates. This protocol features over-collateralized loans, liquidation mechanisms, governance token rewards, and integration with price oracles for accurate asset valuation.

## Overview

The DeFi Lending Protocol enables users to:
- Supply assets to earn interest
- Borrow assets against collateral
- Participate in algorithmic interest rate determination
- Benefit from liquidation mechanisms for protocol safety
- Earn governance rewards through participation

## Smart Contracts

### 1. Loan Manager Contract
The loan manager handles all loan-related operations:
- **Loan Creation**: Creates loans with proper collateral requirements
- **Health Factor Monitoring**: Continuously monitors loan health
- **Interest Rate Calculations**: Implements algorithmic interest rates based on supply and demand
- **Loan Repayments**: Processes repayments and collateral releases
- **Liquidation Triggers**: Initiates liquidations when health factors fall below safe thresholds

### 2. Liquidity Pool Contract
The liquidity pool manages the protocol's liquidity:
- **Asset Pool Management**: Manages lending pools for different assets
- **Dynamic Interest Rates**: Adjusts rates based on utilization
- **Reward Distribution**: Handles depositor rewards and borrower fees
- **Pool Reserves**: Maintains optimal reserve ratios
- **Governance Tokens**: Distributes governance tokens based on participation

## Features

- **Over-collateralized Loans**: All loans require collateral exceeding the borrowed amount
- **Algorithmic Interest Rates**: Interest rates adjust automatically based on market conditions
- **Liquidation Protection**: Automated liquidation system protects lenders
- **Governance Rewards**: Users earn tokens for protocol participation
- **Oracle Integration**: Real-time price feeds ensure accurate asset valuation

## Architecture

The protocol consists of two main contracts working together:
1. `loan-manager.clar` - Handles loan lifecycle management
2. `liquidity-pool.clar` - Manages liquidity and rewards

## Getting Started

### Prerequisites
- Clarinet development environment
- Basic understanding of Clarity smart contracts
- Stacks blockchain knowledge

### Installation

1. Clone this repository
2. Install dependencies: `npm install`
3. Check contracts: `clarinet check`
4. Run tests: `clarinet test`

## Security Features

- Collateral requirements prevent undercollateralized positions
- Health factor monitoring ensures loan safety
- Liquidation mechanisms protect protocol solvency
- Interest rate algorithms prevent manipulation

## Governance

The protocol includes governance mechanisms through token distribution:
- Lenders earn tokens proportional to supplied assets
- Borrowers receive tokens based on borrowing activity
- Token holders can participate in protocol governance decisions

## Risk Management

- **Collateral Ratios**: Minimum 150% collateralization required
- **Liquidation Thresholds**: Automatic liquidation at 130% collateral ratio
- **Interest Rate Caps**: Maximum rates prevent excessive borrowing costs
- **Reserve Requirements**: Pools maintain minimum reserves for withdrawals

## Development

### Testing
Run the test suite with:
```bash
clarinet test
```

### Deployment
Deploy to testnet:
```bash
clarinet deploy --testnet
```

## Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests for new functionality
5. Submit a pull request

## License

This project is licensed under the MIT License - see the LICENSE file for details.

## Disclaimer

This is experimental DeFi software. Use at your own risk. Always audit smart contracts before mainnet deployment.
