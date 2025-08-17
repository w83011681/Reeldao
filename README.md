# 🎬 ReelDAO - Film Co-production DAO

A decentralized autonomous organization built on Stacks blockchain that enables indie filmmakers to propose projects, raise funding, and get community support through democratic voting.

## 🌟 Features

- **🎭 DAO Membership**: Join the community by paying a membership fee
- **📝 Film Proposals**: Submit indie film project proposals with funding goals
- **🗳️ Democratic Voting**: Vote on proposals with voting power based on contributions
- **💰 Crowdfunding**: Fund approved film projects directly
- **🏦 Treasury Management**: Secure fund management and withdrawal system
- **📊 Transparent Governance**: All votes and funding are recorded on-chain

## 🚀 Getting Started

### Prerequisites
- Clarinet CLI installed
- Stacks wallet for testing

### Installation

```bash
git clone <your-repo>
cd reeldao
clarinet check
```

## 📖 Usage Guide

### 1. Join the DAO 🤝
```clarity
(contract-call? .Reeldao join-dao u1000000)
```
- Minimum membership fee: 1 STX (1,000,000 microSTX)
- Higher contributions = more voting power

### 2. Create a Film Proposal 🎬
```clarity
(contract-call? .Reeldao create-proposal 
  "My Indie Film" 
  "A compelling story about..." 
  u50000000)
```
- Requires 0.5 STX proposal deposit
- Voting period: 144 blocks (~24 hours)

### 3. Vote on Proposals 🗳️
```clarity
(contract-call? .Reeldao vote-on-proposal u1 true)
```
- `true` for yes, `false` for no
- Voting power based on your DAO contributions

### 4. Fund Approved Projects 💸
```clarity
(contract-call? .Reeldao fund-proposal u1 u10000000)
```
- Only approved proposals can receive funding
- Funds held securely until goal is met

### 5. Withdraw Funds (Proposers Only) 💰
```clarity
(contract-call? .Reeldao withdraw-funds u1)
```
- Only available to proposal creators
- Only after funding goal is reached

## 🔍 Read-Only Functions

### Check Proposal Details
```clarity
(contract-call? .Reeldao get-proposal u1)
```

### View DAO Statistics
```clarity
(contract-call? .Reeldao get-dao-stats)
```

### Check Membership Status
```clarity
(contract-call? .Reeldao is-dao-member 'SP1234...)
```

### Get Voting Power
```clarity
(contract-call? .Reeldao get-voting-power 'SP1234...)
```

## 🏗️ Contract Architecture

### Key Constants
- **Voting Period**: 144 blocks
- **Min Membership Fee**: 1 STX
- **Proposal Deposit**: 0.5 STX

### Data Structure
- **Members**: Track DAO membership and contributions
- **Proposals**: Store film project details and voting results
- **Votes**: Record individual votes with weights
- **Funding**: Track individual contributions to projects

## 🛡️ Security Features

- ✅ Member-only proposal creation
- ✅ Anti-double voting protection
- ✅ Time-locked voting periods
- ✅ Secure fund withdrawal (proposer-only)
- ✅ Minimum contribution requirements

## 🎯 Example Workflow

1. **Alice joins** the DAO with 2 STX → Gets voting power of 20
2. **Bob creates** a film proposal "Indie Horror" requesting 50 STX
3. **Community votes** during 144-block period
4. **Proposal approved** if yes votes > no votes
5. **Members fund** the approved project
6. **Bob withdraws** funds once goal is reached
7. **Film production** begins! 🎬

## 🤝 Contributing

Feel free to submit issues and enhancement requests!

## 📄 License

MIT License - Build amazing films! 🎭

