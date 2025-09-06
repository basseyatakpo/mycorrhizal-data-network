;; Mycorrhizal-Data-Network
;; Enables scientific institutions to maintain authenticated plant material records with cryptographic verification
;; Supports collaborative research initiatives through permissioned access control mechanisms

;; ===============================
;; PROTOCOL CONFIGURATION CONSTANTS
;; ===============================

;; System administrator designation
(define-constant CONTRACT_ADMINISTRATOR tx-sender)

;; Error response definitions for protocol violations
(define-constant ERR_INSUFFICIENT_PRIVILEGES (err u700))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERR_DUPLICATE_REGISTRATION (err u702))
(define-constant ERR_INVALID_SCIENTIFIC_NAME (err u703))
(define-constant ERR_MORPHOLOGICAL_DATA_INVALID (err u704))
(define-constant ERR_ACCESS_DENIED (err u705))

;; ===============================
;; DATA STORAGE ARCHITECTURE
;; ===============================

;; Core botanical specimen database structure
(define-map botanical-specimen-registry
  { specimen-id: uint }
  {
    scientific-nomenclature: (string-ascii 80),
    specimen-curator: principal,
    morphological-measurement: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { can-view-specimen: bool }
)

;; Sequential identifier tracking variable
(define-data-var next-specimen-id uint u0)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Verifies existence of botanical specimen in registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-id: specimen-id }))
)

;; Confirms genetic marker data meets scientific standards
(define-private (genetic-markers-conform-to-standards (identifiers (list 8 (string-ascii 40))))
  (and
    (> (len identifiers) u0)
    (<= (len identifiers) u8)
    (is-eq (len (filter validate-single-genetic-marker identifiers)) (len identifiers))
  )
)

;; Authenticates specimen curator permissions
(define-private (verify-curator-authority (specimen-id uint) (curator principal))
  (match (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    specimen-record (is-eq (get specimen-curator specimen-record) curator)
    false
  )
)

;; Retrieves morphological data from specimen record
(define-private (get-morphological-measurement (specimen-id uint))
  (default-to u0 
    (get morphological-measurement 
      (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    )
  )
)

;; Validates individual genetic marker format
(define-private (validate-single-genetic-marker (identifier (string-ascii 40)))
  (and 
    (> (len identifier) u0)
    (< (len identifier) u41)
  )
)

;; ===============================
;; SPECIMEN REGISTRATION FUNCTIONS
;; ===============================

;; Primary specimen registration with comprehensive metadata
(define-public (register-botanical-specimen 
    (scientific-name (string-ascii 80)) 
    (morphological-data uint) 
    (research-annotation (string-ascii 256)) 
    (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get next-specimen-id) u1))
    )
    ;; Validate scientific nomenclature parameters
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate morphological measurement boundaries
    (asserts! (> morphological-data u0) ERR_MORPHOLOGICAL_DATA_INVALID)
    (asserts! (< morphological-data u2000000000) ERR_MORPHOLOGICAL_DATA_INVALID)

    ;; Validate research annotation requirements
    (asserts! (> (len research-annotation) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len research-annotation) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate genetic marker conformity
    (asserts! (genetic-markers-conform-to-standards genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Register specimen in immutable ledger
    (map-insert botanical-specimen-registry
      { specimen-id: new-specimen-id }
      {
        scientific-nomenclature: scientific-name,
        specimen-curator: tx-sender,
        morphological-measurement: morphological-data,
        registration-block: block-height,
        research-notes: research-annotation,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Establish curator access privileges
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { can-view-specimen: true }
    )

    ;; Update specimen counter
    (var-set next-specimen-id new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen cataloging implementation
(define-public (catalog-plant-material 
    (taxonomic-designation (string-ascii 80)) 
    (physical-measurements uint) 
    (scientific-description (string-ascii 256)) 
    (molecular-markers (list 8 (string-ascii 40))))
  (let
    (
      (assigned-specimen-id (+ (var-get next-specimen-id) u1))
    )
    ;; Taxonomic name validation protocols
    (asserts! (> (len taxonomic-designation) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len taxonomic-designation) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Physical measurement validation protocols
    (asserts! (> physical-measurements u0) ERR_MORPHOLOGICAL_DATA_INVALID)
    (asserts! (< physical-measurements u2000000000) ERR_MORPHOLOGICAL_DATA_INVALID)

    ;; Scientific description validation protocols
    (asserts! (> (len scientific-description) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-description) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Molecular marker validation protocols
    (asserts! (genetic-markers-conform-to-standards molecular-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Permanent specimen record creation
    (map-insert botanical-specimen-registry
      { specimen-id: assigned-specimen-id }
      {
        scientific-nomenclature: taxonomic-designation,
        specimen-curator: tx-sender,
        morphological-measurement: physical-measurements,
        registration-block: block-height,
        research-notes: scientific-description,
        genetic-identifiers: molecular-markers
      }
    )

    ;; Initialize research access controls
    (map-insert research-access-permissions
      { specimen-id: assigned-specimen-id, researcher: tx-sender }
      { can-view-specimen: true }
    )

    ;; Increment specimen tracking counter
    (var-set next-specimen-id assigned-specimen-id)
    (ok assigned-specimen-id)
  )
)

;; ===============================
;; SPECIMEN MODIFICATION FUNCTIONS
;; ===============================

;; Comprehensive specimen record modification system
(define-public (modify-specimen-record 
    (target-specimen-id uint) 
    (updated-scientific-name (string-ascii 80)) 
    (updated-morphological-data uint) 
    (updated-research-notes (string-ascii 256)) 
    (updated-genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists in registry
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Verify curator authorization
    (asserts! (is-eq (get specimen-curator current-specimen-data) tx-sender) ERR_INSUFFICIENT_PRIVILEGES)

    ;; Validate updated scientific nomenclature
    (asserts! (> (len updated-scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate updated morphological measurements
    (asserts! (> updated-morphological-data u0) ERR_MORPHOLOGICAL_DATA_INVALID)
    (asserts! (< updated-morphological-data u2000000000) ERR_MORPHOLOGICAL_DATA_INVALID)

    ;; Validate updated research annotations
    (asserts! (> (len updated-research-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-research-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate updated genetic markers
    (asserts! (genetic-markers-conform-to-standards updated-genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Apply modifications to specimen record
    (map-set botanical-specimen-registry
      { specimen-id: target-specimen-id }
      (merge current-specimen-data { 
        scientific-nomenclature: updated-scientific-name, 
        morphological-measurement: updated-morphological-data, 
        research-notes: updated-research-notes, 
        genetic-identifiers: updated-genetic-markers 
      })
    )
    (ok true)
  )
)

;; Specimen removal from registry system
(define-public (remove-specimen-from-registry (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen existence
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Verify removal authorization
    (asserts! (is-eq (get specimen-curator specimen-data) tx-sender) ERR_INSUFFICIENT_PRIVILEGES)

    ;; Execute specimen removal
    (map-delete botanical-specimen-registry { specimen-id: target-specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL OPERATIONS
;; ===============================

;; Optimized specimen data retrieval for minimal gas consumption
(define-public (fetch-specimen-essentials (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen identification data
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-data),
      specimen-curator: (get specimen-curator specimen-data),
      morphological-measurement: (get morphological-measurement specimen-data)
    })
  )
)

;; Comprehensive specimen visualization data assembly
(define-public (assemble-specimen-display-data (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Compile complete specimen information package
    (ok {
      nomenclature: (get scientific-nomenclature specimen-record),
      curator: (get specimen-curator specimen-record),
      morphological-data: (get morphological-measurement specimen-record),
      research-annotation: (get research-notes specimen-record),
      genetic-markers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Minimal specimen identification for citation purposes
(define-public (get-specimen-citation-data (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready specimen identification
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; Research annotation extraction utility
(define-public (extract-research-notes (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-record))
  )
)

;; Specimen record visualization for research interface
(define-public (generate-specimen-visualization (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Structure visualization data for research platform
    (ok {
      interface-section: "Botanical Specimen Visualization",
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      research-notes: (get research-notes specimen-record),
      genetic-identifiers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Registration parameter validation utility
(define-public (verify-registration-parameters 
    (scientific-name (string-ascii 80)) 
    (morphological-data uint) 
    (research-notes (string-ascii 256)) 
    (genetic-markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature conformity verification
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Morphological measurement range verification
    (asserts! (> morphological-data u0) ERR_MORPHOLOGICAL_DATA_INVALID)
    (asserts! (< morphological-data u2000000000) ERR_MORPHOLOGICAL_DATA_INVALID)

    ;; Research annotation standards verification
    (asserts! (> (len research-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len research-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Genetic marker format verification
    (asserts! (genetic-markers-conform-to-standards genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)
    (ok true)
  )
)

