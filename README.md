# 🏆 Leaderboard Smart Contract

A decentralized leaderboard system built on the Stacks blockchain using Clarity smart contracts. Track player scores, maintain rankings, and create competitive gaming experiences! 🎮

## ✨ Features

- 🎯 **Player Registration**: Register players with custom names
- 📊 **Score Tracking**: Submit and update player scores  
- 🏅 **Dynamic Rankings**: Automatic rank calculation based on scores
- 🔝 **Top Players**: Retrieve top N players from leaderboard
- 👥 **Player Management**: Batch registration and profile updates
- 🔒 **Access Control**: Owner-only administrative functions
- ⚡ **Contract Toggle**: Enable/disable contract functionality

## 🚀 Quick Start

### Prerequisites
- Clarinet installed
- Stacks wallet for testing

### Installation
```bash
git clone <your-repo>
cd leaderboard-contract
clarinet check
```

## 🎮 Usage

### Register a Player
```clarity
(contract-call? .leaderboard-contract register-player "PlayerName")
```

### Submit a Score
```clarity
(contract-call? .leaderboard-contract submit-score u1000)
```

### Get Player Information
```clarity
(contract-call? .leaderboard-contract get-player-info 'ST1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE)
```

### View Leaderboard
```clarity
(contract-call? .leaderboard-contract get-top-players u10)
```

### Get Player Rank
```clarity
(contract-call? .leaderboard-contract get-player-rank 'ST1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE)
```

## 📋 Functions

### Public Functions

| Function | Parameters | Description |
|----------|------------|-------------|
| `register-player` | `name: string-ascii 50` | 👤 Register new player |
| `submit-score` | `score: uint` | 🎯 Submit your score |
| `update-score` | `player: principal, score: uint` | 📈 Update player score (owner/self) |
| `get-player-info` | `player: principal` | ℹ️ Get player details |
| `update-player-name` | `new-name: string-ascii 50` | ✏️ Update your display name |

### Read-Only Functions

| Function | Parameters | Description |
|----------|------------|-------------|
| `get-top-players` | `limit: uint` | 🏆 Get top N players |
| `get-leaderboard` | `limit: uint` | 📊 Get ranked players list |
| `get-player-rank` | `player: principal` | 🥇 Get player's current rank |
| `get-total-players` | - | 👥 Total registered players |
| `is-player-registered` | `player: principal` | ✅ Check registration status |
| `get-contract-status` | - | 🔄 Check if contract is active |

### Owner Functions

| Function | Parameters | Description |
|----------|------------|-------------|
| `reset-leaderboard` | - | 🔄 Reset all data |
| `toggle-contract` | `active: bool` | ⚡ Enable/disable contract |
| `batch-register-players` | `players: list` | 👥 Register multiple players |

## 🏗️ Data Structure

### Player Data
- **Name**: Display name (max 50 characters)
- **Score**: Current best score  
- **Rank**: Calculated position on leaderboard
- **Principal**: Stacks address identifier

### Maps Used
- `player-scores`: Maps principals to scores
- `player-names`: Maps principals to display names  
- `player-rank`: Maps principals to current rank
- `score-to-players`: Groups players by score value

## 🛡️ Error Codes

| Code | Description |
|------|-------------|
| `u100` | Owner only function |
| `u101` | Invalid score (must be >= current) |
| `u102` | Player not found |
| `u103` | Invalid limit parameter |
| `u104` | Player already exists |
| `u105` | Invalid name (empty string) |
| `u200` | Contract is disabled |

## 🧪 Testing

Run the test suite:
```bash
clarinet test
```

Example test scenarios:
- Player registration and duplicate prevention
- Score submission and validation
- Leaderboard ranking accuracy
- Access control enforcement

## 🔧 Development

### Contract Architecture
The contract uses multiple maps for efficient data storage and retrieval:
- Separate tracking of scores, names, and ranks
- Score-based grouping for quick lookups
- Ranking calculation on-demand

### Key Design Decisions
- Scores can only increase (prevents cheating)
- Owner can manage contract state
- Efficient ranking system using score comparison
- Bounded list sizes for gas optimization

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Write tests for new functionality  
4. Submit a pull request

## 📄 License

This project is open source and available under the MIT License.

## 🎯 Roadmap

- [ ] Tournament support
- [ ] Time-based leaderboards  
- [ ] Achievement system
- [ ] Multi-game support
- [ ] Reward distribution

---

Built with ❤️ on Stacks blockchain 🚀
