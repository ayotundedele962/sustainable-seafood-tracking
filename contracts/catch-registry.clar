;; catch-registry
;; Records fish catches, species verification, methods, quota compliance, and chain of custody

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u700))
(define-constant err-not-found (err u701))
(define-constant err-unauthorized (err u702))
(define-constant err-invalid-data (err u703))
(define-constant err-quota-exceeded (err u704))

;; Data Variables
(define-data-var catch-nonce uint u0)
(define-data-var custody-nonce uint u0)
(define-data-var verification-nonce uint u0)

;; Fishing methods
(define-constant method-line-caught u0)
(define-constant method-net-caught u1)
(define-constant method-farmed u2)
(define-constant method-trap u3)

;; Sustainability ratings
(define-constant rating-excellent u0)
(define-constant rating-good u1)
(define-constant rating-concern u2)
(define-constant rating-avoid u3)

;; Data Maps
(define-map vessels
    { vessel-id: (string-ascii 50) }
    {
        owner: principal,
        vessel-name: (string-ascii 100),
        license-number: (string-ascii 50),
        registered: bool,
        active: bool
    }
)

(define-map catches
    { catch-id: uint }
    {
        vessel-id: (string-ascii 50),
        species: (string-ascii 100),
        quantity: uint,
        catch-method: uint,
        gps-latitude: (string-ascii 20),
        gps-longitude: (string-ascii 20),
        catch-date: uint,
        verified: bool,
        sustainability-rating: uint
    }
)

(define-map species-verification
    { verification-id: uint }
    {
        catch-id: uint,
        claimed-species: (string-ascii 100),
        verified-species: (string-ascii 100),
        dna-test-hash: (string-ascii 64),
        verified-by: principal,
        match: bool
    }
)

(define-map chain-of-custody
    { custody-id: uint }
    {
        catch-id: uint,
        handler-type: (string-ascii 50),
        handler: principal,
        handler-name: (string-ascii 100),
        received-date: uint,
        storage-conditions: (string-ascii 200),
        transferred: bool
    }
)

(define-map fishing-quotas
    { vessel-id: (string-ascii 50), species: (string-ascii 100), period: uint }
    {
        quota-limit: uint,
        current-catch: uint,
        remaining: uint
    }
)

(define-map sustainability-certifications
    { vessel-id: (string-ascii 50) }
    {
        certification-type: (string-ascii 100),
        certified-by: (string-ascii 100),
        expiry-date: uint,
        valid: bool
    }
)

(define-map zone-restrictions
    { zone-id: (string-ascii 50) }
    {
        zone-name: (string-ascii 100),
        restricted: bool,
        restriction-reason: (string-ascii 200),
        allowed-methods: (list 10 uint)
    }
)

;; Read-only functions
(define-read-only (get-vessel (vessel-id (string-ascii 50)))
    (map-get? vessels { vessel-id: vessel-id })
)

(define-read-only (get-catch (catch-id uint))
    (map-get? catches { catch-id: catch-id })
)

(define-read-only (get-verification (verification-id uint))
    (map-get? species-verification { verification-id: verification-id })
)

(define-read-only (get-custody (custody-id uint))
    (map-get? chain-of-custody { custody-id: custody-id })
)

(define-read-only (get-quota (vessel-id (string-ascii 50)) (species (string-ascii 100)) (period uint))
    (map-get? fishing-quotas { vessel-id: vessel-id, species: species, period: period })
)

;; Public functions

;; Register vessel
(define-public (register-vessel (vessel-id (string-ascii 50)) (vessel-name (string-ascii 100)) (license-number (string-ascii 50)))
    (begin
        (map-set vessels
            { vessel-id: vessel-id }
            {
                owner: tx-sender,
                vessel-name: vessel-name,
                license-number: license-number,
                registered: true,
                active: true
            }
        )
        (ok true)
    )
)

;; Record catch
(define-public (record-catch 
    (vessel-id (string-ascii 50))
    (species (string-ascii 100))
    (quantity uint)
    (catch-method uint)
    (gps-latitude (string-ascii 20))
    (gps-longitude (string-ascii 20)))
    (let
        (
            (catch-id (var-get catch-nonce))
            (vessel (unwrap! (get-vessel vessel-id) err-not-found))
            (quota (get-quota vessel-id species u0))
        )
        (asserts! (is-eq tx-sender (get owner vessel)) err-unauthorized)
        (asserts! (get active vessel) err-invalid-data)
        
        ;; Check quota if exists
        (match quota
            q (asserts! (<= (+ (get current-catch q) quantity) (get quota-limit q)) err-quota-exceeded)
            true
        )
        
        (map-set catches
            { catch-id: catch-id }
            {
                vessel-id: vessel-id,
                species: species,
                quantity: quantity,
                catch-method: catch-method,
                gps-latitude: gps-latitude,
                gps-longitude: gps-longitude,
                catch-date: stacks-block-height,
                verified: false,
                sustainability-rating: rating-good
            }
        )
        
        ;; Update quota
        (match quota
            q (map-set fishing-quotas
                { vessel-id: vessel-id, species: species, period: u0 }
                (merge q {
                    current-catch: (+ (get current-catch q) quantity),
                    remaining: (- (get quota-limit q) (+ (get current-catch q) quantity))
                })
            )
            true
        )
        
        (var-set catch-nonce (+ catch-id u1))
        (ok catch-id)
    )
)

;; Verify species
(define-public (verify-species (catch-id uint) (verified-species (string-ascii 100)) (dna-test-hash (string-ascii 64)))
    (let
        (
            (catch (unwrap! (get-catch catch-id) err-not-found))
            (verification-id (var-get verification-nonce))
            (species-match (is-eq (get species catch) verified-species))
        )
        (map-set species-verification
            { verification-id: verification-id }
            {
                catch-id: catch-id,
                claimed-species: (get species catch),
                verified-species: verified-species,
                dna-test-hash: dna-test-hash,
                verified-by: tx-sender,
                match: species-match
            }
        )
        
        (map-set catches
            { catch-id: catch-id }
            (merge catch { verified: true })
        )
        
        (var-set verification-nonce (+ verification-id u1))
        (ok species-match)
    )
)

;; Add to chain of custody
(define-public (add-custody 
    (catch-id uint)
    (handler-type (string-ascii 50))
    (handler-name (string-ascii 100))
    (storage-conditions (string-ascii 200)))
    (let
        (
            (custody-id (var-get custody-nonce))
        )
        (asserts! (is-some (get-catch catch-id)) err-not-found)
        
        (map-set chain-of-custody
            { custody-id: custody-id }
            {
                catch-id: catch-id,
                handler-type: handler-type,
                handler: tx-sender,
                handler-name: handler-name,
                received-date: stacks-block-height,
                storage-conditions: storage-conditions,
                transferred: false
            }
        )
        (var-set custody-nonce (+ custody-id u1))
        (ok custody-id)
    )
)

;; Set quota
(define-public (set-quota (vessel-id (string-ascii 50)) (species (string-ascii 100)) (period uint) (quota-limit uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set fishing-quotas
            { vessel-id: vessel-id, species: species, period: period }
            {
                quota-limit: quota-limit,
                current-catch: u0,
                remaining: quota-limit
            }
        )
        (ok true)
    )
)

;; Update sustainability rating
(define-public (update-sustainability (catch-id uint) (new-rating uint))
    (let
        (
            (catch (unwrap! (get-catch catch-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rating u3) err-invalid-data)
        
        (map-set catches
            { catch-id: catch-id }
            (merge catch { sustainability-rating: new-rating })
        )
        (ok true)
    )
)
