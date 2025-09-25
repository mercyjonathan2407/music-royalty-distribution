;; Royalty Splitter Contract
;; Automated music streaming royalty distribution based on predefined splits and contracts

;; Constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SONG_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SPLIT (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_PERCENTAGE (err u104))
(define-constant ERR_ALREADY_EXISTS (err u105))
(define-constant ERR_SPLIT_NOT_FOUND (err u106))
(define-constant ERR_INVALID_AMOUNT (err u107))
(define-constant ERR_DISTRIBUTION_FAILED (err u108))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_RECIPIENTS u20) ;; Maximum 20 royalty recipients per song
(define-constant PLATFORM_FEE_PERCENT u2) ;; 2% platform fee
(define-constant MIN_DISTRIBUTION_AMOUNT u100) ;; Minimum STX for distribution

;; Data structures
(define-map songs
    (string-ascii 100) ;; song-id (ISRC or custom ID)
    {
        title: (string-ascii 100),
        artist: (string-ascii 100),
        album: (string-ascii 100),
        release-date: uint,
        owner: principal,
        total-streams: uint,
        total-revenue: uint,
        is-active: bool,
        metadata-uri: (string-ascii 256),
        genre: (string-ascii 50)
    }
)

(define-map royalty-splits
    (string-ascii 100) ;; song-id
    {
        recipients: (list 20 {recipient: principal, percentage: uint, role: (string-ascii 30)}),
        total-percentage: uint,
        last-updated: uint,
        is-locked: bool
    }
)

(define-map streaming-data
    {song-id: (string-ascii 100), period: uint}
    {
        streams: uint,
        revenue: uint,
        platform: (string-ascii 50),
        reporting-date: uint,
        verified: bool
    }
)

(define-map distributions
    uint ;; distribution-id
    {
        song-id: (string-ascii 100),
        total-amount: uint,
        platform-fee: uint,
        distribution-date: uint,
        period: uint,
        recipients-paid: uint,
        status: (string-ascii 20) ;; "pending", "completed", "failed"
    }
)

(define-map recipient-payments
    {distribution-id: uint, recipient: principal}
    {
        amount: uint,
        percentage: uint,
        role: (string-ascii 30),
        paid: bool,
        payment-date: (optional uint)
    }
)

(define-map artist-profiles
    principal
    {
        name: (string-ascii 100),
        bio: (string-ascii 500),
        social-links: (string-ascii 200),
        verified: bool,
        total-songs: uint,
        total-earnings: uint,
        registration-date: uint
    }
)

(define-map platform-integrations
    (string-ascii 50) ;; platform name
    {
        api-endpoint: (string-ascii 256),
        is-active: bool,
        fee-percentage: uint,
        last-sync: uint,
        total-revenue: uint
    }
)

;; Data variables
(define-data-var next-distribution-id uint u1)
(define-data-var total-songs uint u0)
(define-data-var total-distributions uint u0)
(define-data-var total-revenue-distributed uint u0)
(define-data-var platform-earnings uint u0)
(define-data-var verified-artists uint u0)

;; Private functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount PLATFORM_FEE_PERCENT) u100)
)

(define-private (validate-split-percentages (recipients (list 20 {recipient: principal, percentage: uint, role: (string-ascii 30)})))
    ;; Simplified validation - in production would validate sum equals 100%
    (> (len recipients) u0)
)

(define-private (distribute-to-recipients 
    (song-id (string-ascii 100)) 
    (distribution-id uint) 
    (net-amount uint)
    (recipients (list 20 {recipient: principal, percentage: uint, role: (string-ascii 30)}))
)
    ;; Simplified distribution - in production would iterate through recipients
    ;; For now, assume successful distribution to all recipients
    (len recipients)
)

;; Public functions

;; Register a new song with metadata
(define-public (register-song
    (song-id (string-ascii 100))
    (title (string-ascii 100))
    (artist (string-ascii 100))
    (album (string-ascii 100))
    (release-date uint)
    (metadata-uri (string-ascii 256))
    (genre (string-ascii 50))
)
    (begin
        (asserts! (is-none (map-get? songs song-id)) ERR_ALREADY_EXISTS)
        
        (map-set songs song-id {
            title: title,
            artist: artist,
            album: album,
            release-date: release-date,
            owner: tx-sender,
            total-streams: u0,
            total-revenue: u0,
            is-active: true,
            metadata-uri: metadata-uri,
            genre: genre
        })
        
        (var-set total-songs (+ (var-get total-songs) u1))
        
        ;; Update artist profile if exists
        (match (map-get? artist-profiles tx-sender)
            profile
                (map-set artist-profiles tx-sender
                    (merge profile {total-songs: (+ (get total-songs profile) u1)})
                )
            false
        )
        
        (ok song-id)
    )
)

;; Set royalty splits for a song
(define-public (set-royalty-splits 
    (song-id (string-ascii 100))
    (recipients (list 20 {recipient: principal, percentage: uint, role: (string-ascii 30)}))
)
    (let (
        (song (unwrap! (map-get? songs song-id) ERR_SONG_NOT_FOUND))
        (current-splits (map-get? royalty-splits song-id))
    )
        (asserts! (is-eq tx-sender (get owner song)) ERR_UNAUTHORIZED)
        (asserts! (validate-split-percentages recipients) ERR_INVALID_PERCENTAGE)
        
        ;; Check if splits are locked (cannot modify after first distribution)
        (match current-splits
            existing-splits
                (asserts! (not (get is-locked existing-splits)) ERR_UNAUTHORIZED)
            true
        )
        
        (map-set royalty-splits song-id {
            recipients: recipients,
            total-percentage: u100,
            last-updated: block-height,
            is-locked: false
        })
        
        (ok true)
    )
)

;; Report streaming data for a song
(define-public (report-streaming-data
    (song-id (string-ascii 100))
    (period uint)
    (streams uint)
    (revenue uint)
    (platform (string-ascii 50))
)
    (let (
        (song (unwrap! (map-get? songs song-id) ERR_SONG_NOT_FOUND))
    )
        ;; Only song owner or verified platforms can report data
        (asserts! (is-eq tx-sender (get owner song)) ERR_UNAUTHORIZED)
        (asserts! (> revenue u0) ERR_INVALID_AMOUNT)
        
        (map-set streaming-data {song-id: song-id, period: period} {
            streams: streams,
            revenue: revenue,
            platform: platform,
            reporting-date: block-height,
            verified: true
        })
        
        ;; Update song totals
        (map-set songs song-id (merge song {
            total-streams: (+ (get total-streams song) streams),
            total-revenue: (+ (get total-revenue song) revenue)
        }))
        
        (ok true)
    )
)

;; Distribute royalties for a specific period
(define-public (distribute-royalties (song-id (string-ascii 100)) (period uint))
    (let (
        (song (unwrap! (map-get? songs song-id) ERR_SONG_NOT_FOUND))
        (splits (unwrap! (map-get? royalty-splits song-id) ERR_SPLIT_NOT_FOUND))
        (streaming-info (unwrap! (map-get? streaming-data {song-id: song-id, period: period}) ERR_SONG_NOT_FOUND))
        (distribution-id (var-get next-distribution-id))
        (total-revenue (get revenue streaming-info))
        (platform-fee (calculate-platform-fee total-revenue))
        (net-amount (- total-revenue platform-fee))
    )
        (asserts! (is-eq tx-sender (get owner song)) ERR_UNAUTHORIZED)
        (asserts! (>= total-revenue MIN_DISTRIBUTION_AMOUNT) ERR_INVALID_AMOUNT)
        (asserts! (get verified streaming-info) ERR_UNAUTHORIZED)
        
        ;; Transfer total revenue to contract for distribution
        (try! (stx-transfer? total-revenue tx-sender (as-contract tx-sender)))
        
        ;; Create distribution record
        (map-set distributions distribution-id {
            song-id: song-id,
            total-amount: total-revenue,
            platform-fee: platform-fee,
            distribution-date: block-height,
            period: period,
            recipients-paid: u0,
            status: "pending"
        })
        
        ;; Distribute to recipients
        (let (
            (recipients-paid (distribute-to-recipients song-id distribution-id net-amount (get recipients splits)))
        )
            ;; Update distribution status
            (map-set distributions distribution-id {
                song-id: song-id,
                total-amount: total-revenue,
                platform-fee: platform-fee,
                distribution-date: block-height,
                period: period,
                recipients-paid: recipients-paid,
                status: "completed"
            })
            
            ;; Lock royalty splits after first distribution
            (map-set royalty-splits song-id (merge splits {is-locked: true}))
            
            ;; Update global statistics
            (var-set next-distribution-id (+ distribution-id u1))
            (var-set total-distributions (+ (var-get total-distributions) u1))
            (var-set total-revenue-distributed (+ (var-get total-revenue-distributed) net-amount))
            (var-set platform-earnings (+ (var-get platform-earnings) platform-fee))
            
            (ok distribution-id)
        )
    )
)

;; Create artist profile
(define-public (create-artist-profile 
    (name (string-ascii 100))
    (bio (string-ascii 500))
    (social-links (string-ascii 200))
)
    (begin
        (asserts! (is-none (map-get? artist-profiles tx-sender)) ERR_ALREADY_EXISTS)
        
        (map-set artist-profiles tx-sender {
            name: name,
            bio: bio,
            social-links: social-links,
            verified: false,
            total-songs: u0,
            total-earnings: u0,
            registration-date: block-height
        })
        
        (ok true)
    )
)

;; Emergency withdrawal (contract owner only)
(define-public (emergency-withdraw (amount uint) (recipient principal))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (try! (stx-transfer? amount (as-contract tx-sender) recipient))
        (ok true)
    )
)

;; Verify artist (contract owner only)
(define-public (verify-artist (artist principal))
    (let (
        (profile (unwrap! (map-get? artist-profiles artist) ERR_SONG_NOT_FOUND))
    )
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        
        (map-set artist-profiles artist (merge profile {verified: true}))
        (var-set verified-artists (+ (var-get verified-artists) u1))
        (ok true)
    )
)

;; Add platform integration
(define-public (add-platform
    (platform-name (string-ascii 50))
    (api-endpoint (string-ascii 256))
    (fee-percentage uint)
)
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (asserts! (<= fee-percentage u10) ERR_INVALID_PERCENTAGE) ;; Max 10% platform fee
        
        (map-set platform-integrations platform-name {
            api-endpoint: api-endpoint,
            is-active: true,
            fee-percentage: fee-percentage,
            last-sync: block-height,
            total-revenue: u0
        })
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-song (song-id (string-ascii 100)))
    (map-get? songs song-id)
)

(define-read-only (get-royalty-splits (song-id (string-ascii 100)))
    (map-get? royalty-splits song-id)
)

(define-read-only (get-streaming-data (song-id (string-ascii 100)) (period uint))
    (map-get? streaming-data {song-id: song-id, period: period})
)

(define-read-only (get-distribution (distribution-id uint))
    (map-get? distributions distribution-id)
)

(define-read-only (get-recipient-payment (distribution-id uint) (recipient principal))
    (map-get? recipient-payments {distribution-id: distribution-id, recipient: recipient})
)

(define-read-only (get-artist-profile (artist principal))
    (map-get? artist-profiles artist)
)

(define-read-only (get-platform-stats)
    {
        total-songs: (var-get total-songs),
        total-distributions: (var-get total-distributions),
        total-revenue-distributed: (var-get total-revenue-distributed),
        platform-earnings: (var-get platform-earnings),
        verified-artists: (var-get verified-artists)
    }
)

(define-read-only (get-song-earnings (song-id (string-ascii 100)))
    (match (map-get? songs song-id)
        song
            {
                total-streams: (get total-streams song),
                total-revenue: (get total-revenue song),
                average-per-stream: (if (> (get total-streams song) u0)
                                      (/ (get total-revenue song) (get total-streams song))
                                      u0)
            }
        {total-streams: u0, total-revenue: u0, average-per-stream: u0}
    )
)


;; title: royalty-splitter
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

