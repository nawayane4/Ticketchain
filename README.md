# 🎫 Ticketchain - Decentralized Event Ticketing

> 🚀 **Avoid counterfeits with blockchain-powered NFT tickets**

Ticketchain is a decentralized event ticketing platform built on the Stacks blockchain using Clarity smart contracts. Say goodbye to ticket fraud and hello to transparent, secure event ticketing! 

## ✨ Features

- 🎪 **Create Events**: Organizers can create events with custom pricing and capacity
- 🎟️ **Buy Tickets**: Purchase authentic blockchain tickets that can't be counterfeited  
- 🔄 **Transfer Tickets**: Safely transfer tickets to other users
- ✅ **Verify Authenticity**: Instantly verify ticket legitimacy on-chain
- 🎯 **Use Tickets**: Mark tickets as used to prevent double-entry
- ❌ **Cancel Events**: Organizers can cancel events when needed

## 🛠️ Installation & Setup

### Prerequisites
- [Clarinet](https://github.com/hirosystems/clarinet) installed
- [Stacks CLI](https://docs.stacks.co/docs/write-smart-contracts/clarinet) configured

### Quick Start

```bash
clarinet new ticketchain-project
cd ticketchain-project
```

Copy the contract code into `contracts/Ticketchain.clar`

```bash
clarinet check
clarinet test
```

## 📖 Usage Guide

### 🎪 Creating an Event

```clarity
(contract-call? .Ticketchain create-event 
  "Rock Concert 2024" 
  "Amazing rock concert with top artists"
  "Madison Square Garden"
  u1000000  ;; future block height
  u50000000 ;; price in microSTX (50 STX)
  u500      ;; capacity
)
```

### 🎟️ Buying a Ticket

```clarity
(contract-call? .Ticketchain buy-ticket u1) ;; event-id
```

### 🔄 Transferring a Ticket

```clarity
(contract-call? .Ticketchain transfer-ticket u1 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

### ✅ Using a Ticket

```clarity
(contract-call? .Ticketchain use-ticket u1) ;; ticket-id
```

### 🔍 Verifying a Ticket

```clarity
(contract-call? .Ticketchain verify-ticket u1) ;; ticket-id
```

## 📊 Read-Only Functions

- `get-event` - Get event details
- `get-ticket` - Get ticket information  
- `get-user-tickets` - List user's tickets
- `get-event-tickets` - List event's tickets
- `verify-ticket` - Verify ticket authenticity
- `get-available-tickets` - Check remaining capacity

## 🔒 Security Features

- ✅ Owner verification for ticket transfers
- ✅ Double-spending prevention  
- ✅ Event capacity limits
- ✅ Payment validation
- ✅ Organizer authorization checks

## 🧪 Testing

```bash
clarinet test
```

## 🚀 Deployment

```bash
clarinet deploy --testnet
```

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes  
4. Push to the branch
5. Create a Pull Request

## 📄 License

MIT License - feel free to use this for your own ticketing platform!

---


