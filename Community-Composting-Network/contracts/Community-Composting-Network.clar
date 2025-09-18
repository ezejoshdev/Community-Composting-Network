;; Community Composting Network Smart Contract
;; Coordinates organic waste processing with reward tokens

;; Define the fungible token for rewards
(define-fungible-token compost-token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-not-authorized (err u105))
(define-constant err-invalid-status (err u106))

;; Data Variables
(define-data-var next-site-id uint u1)
(define-data-var next-waste-id uint u1)
(define-data-var token-per-kg uint u10) ;; 10 tokens per kg of waste
(define-data-var total-tokens-minted uint u0)

;; Data Maps
(define-map composting-sites uint {
  operator: principal,
  location: (string-ascii 100),
  capacity-kg: uint,
  current-load-kg: uint,
  is-active: bool,
  certification-level: uint,
  created-at: uint
})

(define-map waste-submissions uint {
  submitter: principal,
  site-id: uint,
  weight-kg: uint,
  waste-type: (string-ascii 50),
  submission-time: uint,
  processing-status: (string-ascii 20),
  tokens-earned: uint,
  verified: bool
})

(define-map user-stats principal {
  total-submissions: uint,
  total-weight-kg: uint,
  total-tokens-earned: uint,
  reputation-score: uint
})

(define-map site-operators principal bool)

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner))

(define-private (is-site-operator (operator principal))
  (default-to false (map-get? site-operators operator)))

;; Helper functions
(define-private (get-block-height-value)
  block-height)

(define-private (calculate-tokens (weight uint))
  (* weight (var-get token-per-kg)))

(define-private (update-user-stats (user principal) (weight uint) (tokens uint))
  (let ((current-stats (default-to 
                        {total-submissions: u0, total-weight-kg: u0, total-tokens-earned: u0, reputation-score: u0}
                        (map-get? user-stats user))))
    (map-set user-stats user {
      total-submissions: (+ (get total-submissions current-stats) u1),
      total-weight-kg: (+ (get total-weight-kg current-stats) weight),
      total-tokens-earned: (+ (get total-tokens-earned current-stats) tokens),
      reputation-score: (+ (get reputation-score current-stats) (/ weight u10))
    })))

;; Admin functions
(define-public (add-site-operator (operator principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (ok (map-set site-operators operator true))))

(define-public (remove-site-operator (operator principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (ok (map-delete site-operators operator))))

(define-public (set-token-rate (new-rate uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> new-rate u0) err-invalid-amount)
    (ok (var-set token-per-kg new-rate))))

;; Site management functions
(define-public (register-composting-site (location (string-ascii 100)) (capacity uint) (cert-level uint))
  (let ((site-id (var-get next-site-id)))
    (begin
      (asserts! (is-site-operator tx-sender) err-not-authorized)
      (asserts! (> capacity u0) err-invalid-amount)
      (map-set composting-sites site-id {
        operator: tx-sender,
        location: location,
        capacity-kg: capacity,
        current-load-kg: u0,
        is-active: true,
        certification-level: cert-level,
        created-at: (get-block-height-value)
      })
      (var-set next-site-id (+ site-id u1))
      (ok site-id))))

(define-public (update-site-status (site-id uint) (is-active bool))
  (let ((site (unwrap! (map-get? composting-sites site-id) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get operator site)) err-not-authorized)
      (map-set composting-sites site-id (merge site {is-active: is-active}))
      (ok true))))

(define-public (update-site-capacity (site-id uint) (new-capacity uint))
  (let ((site (unwrap! (map-get? composting-sites site-id) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get operator site)) err-not-authorized)
      (asserts! (>= new-capacity (get current-load-kg site)) err-invalid-amount)
      (map-set composting-sites site-id (merge site {capacity-kg: new-capacity}))
      (ok true))))

;; Waste submission functions
(define-public (submit-waste (site-id uint) (weight uint) (waste-type (string-ascii 50)))
  (let ((site (unwrap! (map-get? composting-sites site-id) err-not-found))
        (waste-id (var-get next-waste-id))
        (tokens-to-earn (calculate-tokens weight)))
    (begin
      (asserts! (get is-active site) err-invalid-status)
      (asserts! (> weight u0) err-invalid-amount)
      (asserts! (<= (+ (get current-load-kg site) weight) (get capacity-kg site)) err-insufficient-balance)
      
      
      ;; Create waste submission record
      (map-set waste-submissions waste-id {
        submitter: tx-sender,
        site-id: site-id,
        weight-kg: weight,
        waste-type: waste-type,
        submission-time: (get-block-height-value),
        processing-status: "submitted",
        tokens-earned: tokens-to-earn,
        verified: false
      })
      
      ;; Update site load
      (map-set composting-sites site-id (merge site {
        current-load-kg: (+ (get current-load-kg site) weight)
      }))
      
      (var-set next-waste-id (+ waste-id u1))
      (ok waste-id))))

(define-public (verify-waste-submission (waste-id uint))
  (let ((submission (unwrap! (map-get? waste-submissions waste-id) err-not-found))
        (site (unwrap! (map-get? composting-sites (get site-id submission)) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get operator site)) err-not-authorized)
      (asserts! (not (get verified submission)) err-already-exists)
      
      ;; Mint tokens to submitter
      (try! (ft-mint? compost-token (get tokens-earned submission) (get submitter submission)))
      
      ;; Update submission status
      (map-set waste-submissions waste-id (merge submission {
        verified: true,
        processing-status: "verified"
      }))
      
      ;; Update user stats
      (update-user-stats (get submitter submission) (get weight-kg submission) (get tokens-earned submission))
      
      ;; Update total minted tokens
      (var-set total-tokens-minted (+ (var-get total-tokens-minted) (get tokens-earned submission)))
      
      (ok true))))

(define-public (update-processing-status (waste-id uint) (status (string-ascii 20)))
  (let ((submission (unwrap! (map-get? waste-submissions waste-id) err-not-found))
        (site (unwrap! (map-get? composting-sites (get site-id submission)) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get operator site)) err-not-authorized)
      (map-set waste-submissions waste-id (merge submission {processing-status: status}))
      (ok true))))

(define-public (complete-processing (waste-id uint))
  (let ((submission (unwrap! (map-get? waste-submissions waste-id) err-not-found))
        (site (unwrap! (map-get? composting-sites (get site-id submission)) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get operator site)) err-not-authorized)
      (asserts! (get verified submission) err-not-authorized)
      
      ;; Update processing status
      (map-set waste-submissions waste-id (merge submission {processing-status: "completed"}))
      
      ;; Reduce site load
      (map-set composting-sites (get site-id submission) (merge site {
        current-load-kg: (- (get current-load-kg site) (get weight-kg submission))
      }))
      
      (ok true))))


;; Token functions
(define-public (transfer-tokens (amount uint) (recipient principal))
  (ft-transfer? compost-token amount tx-sender recipient))

(define-public (burn-tokens (amount uint))
  (ft-burn? compost-token amount tx-sender))

;; Read-only functions
(define-read-only (get-token-balance (user principal))
  (ft-get-balance compost-token user))

(define-read-only (get-token-supply)
  (ft-get-supply compost-token))

(define-read-only (get-site-info (site-id uint))
  (map-get? composting-sites site-id))

(define-read-only (get-waste-submission (waste-id uint))
  (map-get? waste-submissions waste-id))

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats user))

(define-read-only (get-token-rate)
  (var-get token-per-kg))

(define-read-only (get-total-minted-tokens)
  (var-get total-tokens-minted))

(define-read-only (is-operator (user principal))
  (is-site-operator user))

(define-read-only (get-available-capacity (site-id uint))
  (match (map-get? composting-sites site-id)
    site (some (- (get capacity-kg site) (get current-load-kg site)))
    none))


;; Initialize contract
(begin
  (map-set site-operators contract-owner true)
)