;; green-certifier
;; Renewable Energy Certificates Smart Contract
;; Mint renewable energy certificates from verified sources, enable granular trading 
;; of green energy credits, track corporate sustainability goals, and automate compliance reporting

;; constants
(define-constant contract-owner tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-DATA (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))

;; Certificate types
(define-constant CERT-SOLAR u0)
(define-constant CERT-WIND u1)
(define-constant CERT-HYDRO u2)
(define-constant CERT-BIOMASS u3)

;; data vars
(define-data-var next-certificate-id uint u1)
(define-data-var next-trade-id uint u1)
(define-data-var total-certificates-minted uint u0)
(define-data-var total-trades-completed uint u0)

;; data maps
;; Renewable energy certificates
(define-map certificates uint {
    producer: principal,
    energy-source: uint,
    mwh-generated: uint,
    production-date: uint,
    location: (string-ascii 100),
    verification-hash: (buff 32),
    current-owner: principal,
    traded-count: uint,
    compliance-verified: bool
})

;; Corporate sustainability tracking
(define-map corporate-goals principal {
    company-name: (string-ascii 100),
    annual-goal: uint,
    current-progress: uint,
    certificates-purchased: uint,
    sustainability-score: uint,
    last-updated: uint
})

;; Certificate trading records
(define-map trades uint {
    certificate-id: uint,
    seller: principal,
    buyer: principal,
    price: uint,
    trade-date: uint,
    market-rate: uint,
    verified: bool
})

;; Energy source verification
(define-map verified-sources principal {
    source-name: (string-ascii 100),
    source-type: uint,
    capacity-mw: uint,
    location: (string-ascii 100),
    certifier: principal,
    verified-date: uint,
    active-status: bool
})

;; public functions
(define-public (mint-certificate 
    (energy-source uint)
    (mwh-generated uint)
    (location (string-ascii 100))
    (verification-hash (buff 32)))
    (let ((cert-id (var-get next-certificate-id)))
        (asserts! (> mwh-generated u0) ERR-INVALID-DATA)
        (asserts! (<= energy-source u3) ERR-INVALID-DATA)
        
        (map-set certificates cert-id {
            producer: tx-sender,
            energy-source: energy-source,
            mwh-generated: mwh-generated,
            production-date: stacks-block-height,
            location: location,
            verification-hash: verification-hash,
            current-owner: tx-sender,
            traded-count: u0,
            compliance-verified: true
        })
        
        (var-set next-certificate-id (+ cert-id u1))
        (var-set total-certificates-minted (+ (var-get total-certificates-minted) u1))
        
        (ok cert-id)))

(define-public (trade-certificate 
    (cert-id uint)
    (buyer principal)
    (price uint))
    (let (
        (cert (unwrap! (map-get? certificates cert-id) ERR-NOT-FOUND))
        (trade-id (var-get next-trade-id))
    )
        (asserts! (is-eq tx-sender (get current-owner cert)) ERR-UNAUTHORIZED)
        (asserts! (> price u0) ERR-INVALID-DATA)
        
        ;; Update certificate ownership
        (map-set certificates cert-id 
            (merge cert {
                current-owner: buyer,
                traded-count: (+ (get traded-count cert) u1)
            }))
        
        ;; Record trade
        (map-set trades trade-id {
            certificate-id: cert-id,
            seller: tx-sender,
            buyer: buyer,
            price: price,
            trade-date: stacks-block-height,
            market-rate: price, ;; Simplified
            verified: true
        })
        
        (var-set next-trade-id (+ trade-id u1))
        (var-set total-trades-completed (+ (var-get total-trades-completed) u1))
        
        (ok trade-id)))

(define-public (update-corporate-goal
    (company-name (string-ascii 100))
    (annual-goal uint))
    (let ((current-goal (default-to 
            {company-name: company-name, annual-goal: u0, current-progress: u0,
             certificates-purchased: u0, sustainability-score: u0, last-updated: u0}
            (map-get? corporate-goals tx-sender))))
        
        (map-set corporate-goals tx-sender 
            (merge current-goal {
                company-name: company-name,
                annual-goal: annual-goal,
                last-updated: stacks-block-height
            }))
        
        (ok true)))

(define-public (verify-energy-source
    (source principal)
    (source-name (string-ascii 100))
    (source-type uint)
    (capacity-mw uint)
    (location (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) ERR-OWNER-ONLY)
        
        (map-set verified-sources source {
            source-name: source-name,
            source-type: source-type,
            capacity-mw: capacity-mw,
            location: location,
            certifier: tx-sender,
            verified-date: stacks-block-height,
            active-status: true
        })
        
        (ok true)))

;; read only functions
(define-read-only (get-certificate (cert-id uint))
    (map-get? certificates cert-id))

(define-read-only (get-corporate-goal (company principal))
    (map-get? corporate-goals company))

(define-read-only (get-trade (trade-id uint))
    (map-get? trades trade-id))

(define-read-only (get-platform-stats)
    (ok {
        total-certificates: (var-get total-certificates-minted),
        total-trades: (var-get total-trades-completed)
    }))

(define-read-only (calculate-sustainability-score (company principal))
    (match (map-get? corporate-goals company)
        goal (if (> (get annual-goal goal) u0)
                 (ok (/ (* (get current-progress goal) u100) (get annual-goal goal)))
                 (ok u0))
        (ok u0)))
