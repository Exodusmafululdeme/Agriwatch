# 🌾 Agriwatch - Pest & Disease Alert DAO

A decentralized platform for farmers to report and track agricultural pest and disease outbreaks through crowdsourced verification.

## 🚀 Overview

Agriwatch enables farmers and agricultural professionals to:
- 📊 Report pest and disease outbreaks with location data
- ✅ Verify reports from other community members  
- 🏆 Earn rewards for accurate reporting and verification
- 🗺️ Track regional outbreak patterns
- 💰 Stake tokens to ensure report quality

## 🔧 Core Features

### 📝 Report Submission
- Submit detailed pest/disease reports with GPS coordinates
- Stake STX tokens to ensure report quality
- Include severity levels (1-5) and descriptions
- Automatic regional alert updates

### ✅ Community Verification
- Verify or dispute reports from other users
- Earn rewards for accurate verifications
- Build reputation through consistent participation
- Prevent self-verification to maintain integrity

### 🏆 Reputation System
- Earn reputation points for verified reports
- Track success rate and total contributions
- Higher reputation = increased community trust
- Reputation-based reward multipliers

### 🗺️ Regional Tracking
- Monitor outbreak density by geographic zones
- Track active reports per region
- Historical outbreak pattern analysis
- Early warning system for emerging threats

## 📋 Usage Instructions

### For Farmers & Reporters

#### Submit a Report
```clarity
(contract-call? .Agriwatch submit-report 
  "Aphids" 
  u4 
  45123456 
  -93876543 
  "Heavy aphid infestation on corn crops" 
  u2000000)
```

#### Check Your Reputation
```clarity
(contract-call? .Agriwatch get-user-reputation tx-sender)
```

### For Verifiers

#### Verify a Report
```clarity
(contract-call? .Agriwatch verify-report u1)
```

#### Dispute a Report
```clarity
(contract-call? .Agriwatch dispute-report u1)
```

### For Everyone

#### View Report Details
```clarity
(contract-call? .Agriwatch get-report u1)
```

#### Check Regional Alerts
```clarity
(contract-call? .Agriwatch get-regional-alert 45 -93)
```

## 💰 Economic Model

- **Minimum Stake**: 1 STX per report
- **Verification Threshold**: 3 community verifications
- **Reporter Reward**: 0.5 STX for verified reports
- **Verifier Reward**: 0.25 STX per verification
- **Report Validity**: 144 blocks (~24 hours)

## 🛡️ Security Features

- Stake-based reporting prevents spam
- Community verification ensures accuracy
- Anti-self-verification measures
- Time-limited report validity
- Reputation-based trust scoring

## 🌍 Geographic System

Coordinates use integer format (multiply by 1,000,000):
- Latitude: -90,000,000 to 90,000,000
- Longitude: -180,000,000 to 180,000,000
- Regional zones: 1-degree grid system

## 📊 Contract Statistics

Track platform growth and usage:
- Total reports submitted
- Active regional alerts
- DAO treasury balance
- Community participation metrics

## 🚀 Getting Started

1. **Deploy Contract**: Use Clarinet to deploy to testnet
2. **Fund DAO**: Contribute STX to reward pool
3. **Submit Reports**: Start reporting pest/disease outbreaks
4. **Verify Reports**: Help validate community submissions
5. **Build Reputation**: Earn rewards and recognition