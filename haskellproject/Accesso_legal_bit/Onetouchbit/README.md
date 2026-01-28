# One Touch Claims

A HIPAA-compliant claims processing web application built with:
- **Backend**: Haskell (Servant + Persistent)
- **Frontend**: SvelteKit + TypeScript

## Project Structure

```
Onetouchbit/
├── backend/                    # Haskell API server
│   ├── app/                    # Application entry point
│   ├── src/
│   │   ├── Api/               # API routes and handlers
│   │   ├── Auth/              # Authentication & sessions
│   │   ├── Audit/             # HIPAA audit logging
│   │   ├── Crypto/            # PHI encryption
│   │   └── Database/          # Persistent models & schema
│   ├── config/                # Configuration files
│   └── test/                  # Test suite
│
├── frontend/                   # SvelteKit application
│   └── src/
│       ├── lib/
│       │   ├── api/           # API client
│       │   ├── stores/        # Svelte stores
│       │   ├── types/         # TypeScript types
│       │   └── components/    # Reusable components
│       └── routes/            # SvelteKit routes
│
└── docs/                       # Specification documents
```

## Prerequisites

### Backend
- GHC 9.4+ (via GHCup or Stack)
- Stack build tool
- SQLite (development) / PostgreSQL (production)

### Frontend
- Node.js 18+
- npm or pnpm

## Getting Started

### Backend Setup

```bash
cd backend

# Install dependencies and build
stack setup
stack build

# Run the server
stack exec onetouch-claims-exe
```

The API server will start on `http://localhost:8080`.

### Frontend Setup

```bash
cd frontend

# Install dependencies
npm install

# Start development server
npm run dev
```

The frontend will start on `http://localhost:5173` with API proxy to backend.

## Development

### Running Both Services

Terminal 1 (Backend):
```bash
cd backend && stack run
```

Terminal 2 (Frontend):
```bash
cd frontend && npm run dev
```

### Running Tests

Backend:
```bash
cd backend && stack test
```

Frontend:
```bash
cd frontend && npm run check
```

## Configuration

### Backend Configuration

Edit `backend/config/settings.yaml` to configure:
- Server host/port
- Database connection
- Session timeouts (HIPAA-compliant defaults)
- Rate limiting
- File upload limits
- Security parameters

### Environment Variables

For production, set:
- `DATABASE_URL` - PostgreSQL connection string
- `KMS_KEY_ID` - Encryption key ID from KMS
- `SESSION_SECRET` - Secret for session signing

## Security Features

This application implements HIPAA Technical Safeguards:

### Authentication & Access Control
- Password hashing with Argon2id
- MFA support for staff/admin
- Role-based access control (RBAC)
- Session management with idle/absolute timeouts

### Data Protection
- PHI encryption at rest (AES-256-GCM)
- TLS 1.3 for transit encryption
- CSRF protection on all state-changing requests
- Strict CSP headers

### Audit Logging
- All PHI access logged
- Hash-chained audit entries for tamper detection
- 6-year retention per HIPAA requirements

### Input Validation
- Server-side validation of all inputs
- File upload validation (type, size, malware scanning)
- Rate limiting on sensitive endpoints

## API Endpoints

### Authentication
- `POST /api/v1/auth/login` - User login
- `POST /api/v1/auth/logout` - User logout
- `POST /api/v1/auth/mfa/verify` - MFA verification
- `GET /api/v1/auth/session` - Get session info
- `POST /api/v1/auth/session/keepalive` - Extend session

### Claims
- `GET /api/v1/claims` - List user's claims
- `POST /api/v1/claims` - Create new claim
- `GET /api/v1/claims/:id` - Get claim details
- `PUT /api/v1/claims/:id` - Update claim
- `POST /api/v1/claims/:id/submit` - Submit claim
- `DELETE /api/v1/claims/:id` - Delete draft claim

### Evidence
- `GET /api/v1/evidence/:claimId` - List claim evidence
- `POST /api/v1/evidence/:claimId/upload` - Upload evidence
- `GET /api/v1/evidence/:id` - Download evidence
- `DELETE /api/v1/evidence/:id` - Delete evidence

### Admin (Staff/Admin only)
- `GET /api/v1/admin/claims/pending` - Pending claims queue
- `POST /api/v1/admin/claims/:id/review` - Review claim
- `GET /api/v1/admin/audit` - Query audit logs

## HIPAA Compliance Notes

Before production deployment, ensure:

1. **Infrastructure**
   - [ ] Cloud provider with BAA (AWS, Azure, GCP)
   - [ ] HIPAA-eligible services selected
   - [ ] KMS configured for encryption keys

2. **Legal**
   - [ ] Privacy Policy drafted
   - [ ] Terms of Service with HIPAA authorization
   - [ ] BAAs with all vendors
   - [ ] Privacy/Security Officers assigned

3. **Operations**
   - [ ] Risk assessment completed
   - [ ] Incident response plan documented
   - [ ] Staff HIPAA training completed
   - [ ] Penetration testing scheduled

## License

Proprietary - All Rights Reserved
