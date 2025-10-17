# Decentralized Domain Name System

A censorship-resistant alternative to traditional DNS where domain ownership is recorded on blockchain. This system enables users to truly own their domain names without renewal fees or risk of seizure.

## Features

- **True Ownership**: Domain names are owned by users through blockchain technology
- **No Renewal Fees**: Once registered, domains are owned permanently
- **Censorship Resistance**: Domains cannot be seized or censored by central authorities
- **Decentralized TLDs**: Support for .crypto, .blockchain, and other decentralized top-level domains
- **Web3 Foundation**: Provides the foundation for Web3 identity systems

## Smart Contracts

The system consists of two main contracts:

1. **Domain Registry Ledger**: Manages domain name ownership records, transfers, and auctions
   - Records domain ownership on the blockchain
   - Implements auction systems for premium domain names
   - Prevents domain squatting through economic incentives
   - Allows unlimited subdomains without additional cost

2. **DNS Resolution Protocol**: Handles the resolution of domain names to resources
   - Translates domain names to IP addresses or IPFS content identifiers
   - Provides fast resolution through caching layers
   - Implements security features to prevent spoofing
   - Maintains compatibility with traditional DNS for bridging

## Getting Started

This project is built using Clarinet, a development environment for Clarity smart contracts.

To run this project locally:

1. Install Clarinet following the [official documentation](https://docs.hiro.so/clarinet)
2. Clone this repository
3. Run `clarinet check` to verify contract syntax
4. Run `npm install` and `npm test` to execute tests

## Project Structure

- `/contracts`: Contains the Clarity smart contracts
- `/tests`: Contains tests for the contracts
- `/settings`: Configuration files for different networks