;; Customs Documentation Automator
;; Automate customs documentation and regulatory filings

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_INVALID_DOCUMENT (err u1002))
(define-constant ERR_DOCUMENT_NOT_FOUND (err u1004))
(define-constant ERR_INVALID_STATUS (err u1005))
(define-constant ERR_COMPLIANCE_FAILED (err u1006))

;; Document Status Types
(define-constant STATUS_DRAFT u1)
(define-constant STATUS_SUBMITTED u2)
(define-constant STATUS_APPROVED u4)
(define-constant STATUS_REJECTED u5)

;; Document Types
(define-constant DOC_TYPE_IMPORT_DECLARATION u1)
(define-constant DOC_TYPE_EXPORT_DECLARATION u2)
(define-constant DOC_TYPE_COMMERCIAL_INVOICE u3)
(define-constant DOC_TYPE_PACKING_LIST u4)
(define-constant DOC_TYPE_CERTIFICATE_ORIGIN u5)

;; Data Maps
(define-map CustomsDocuments
  {document-id: uint}
  {
    document-type: uint,
    shipper: principal,
    consignee: principal,
    description: (string-ascii 500),
    value: uint,
    weight: uint,
    country-origin: (string-ascii 50),
    destination-country: (string-ascii 50),
    status: uint,
    submission-time: uint,
    approval-time: (optional uint),
    created-at: uint,
    updated-at: uint,
    compliance-checked: bool,
    form-data-hash: (buff 32)
  }
)

(define-map DocumentApprovals
  {document-id: uint}
  {
    approval-officer: principal,
    approval-notes: (string-ascii 300),
    valid-until: uint
  }
)

(define-map UserDocuments
  {user: principal}
  {document-ids: (list 100 uint)}
)

;; Data Variables
(define-data-var next-document-id uint u1)
(define-data-var total-documents uint u0)
(define-data-var processing-fee-rate uint u100)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

;; Utility Functions
(define-private (is-valid-document-type (doc-type uint))
  (and (>= doc-type u1) (<= doc-type u5))
)

(define-private (is-valid-status (status uint))
  (and (>= status u1) (<= status u5))
)

(define-private (calculate-processing-fee (document-value uint))
  (+ (var-get processing-fee-rate) (/ (* document-value u10) u10000))
)

;; Document Creation Function
(define-public (create-customs-document 
    (document-type uint)
    (consignee principal)
    (description (string-ascii 500))
    (value uint)
    (weight uint)
    (country-origin (string-ascii 50))
    (destination-country (string-ascii 50))
    (form-data-hash (buff 32)))
  
  (let ((document-id (var-get next-document-id)))
    (asserts! (is-valid-document-type document-type) ERR_INVALID_DOCUMENT)
    (asserts! (> value u0) ERR_INVALID_DOCUMENT)
    (asserts! (> weight u0) ERR_INVALID_DOCUMENT)
    
    (map-set CustomsDocuments
      {document-id: document-id}
      {
        document-type: document-type,
        shipper: tx-sender,
        consignee: consignee,
        description: description,
        value: value,
        weight: weight,
        country-origin: country-origin,
        destination-country: destination-country,
        status: STATUS_DRAFT,
        submission-time: u0,
        approval-time: none,
        created-at: stacks-block-height,
        updated-at: stacks-block-height,
        compliance-checked: false,
        form-data-hash: form-data-hash
      }
    )
    
    (match (map-get? UserDocuments {user: tx-sender})
      user-docs (map-set UserDocuments 
                  {user: tx-sender} 
                  {document-ids: (unwrap! (as-max-len? 
                    (append (get document-ids user-docs) document-id) u100) 
                    ERR_INVALID_DOCUMENT)})
      (map-set UserDocuments 
        {user: tx-sender} 
        {document-ids: (list document-id)}))
    
    (var-set next-document-id (+ document-id u1))
    (var-set total-documents (+ (var-get total-documents) u1))
    
    (print {
      action: "document-created",
      document-id: document-id,
      shipper: tx-sender,
      document-type: document-type
    })
    
    (ok document-id)
  )
)

;; Document Submission
(define-public (submit-document-for-review (document-id uint))
  (let ((document (unwrap! (map-get? CustomsDocuments {document-id: document-id}) ERR_DOCUMENT_NOT_FOUND)))
    (asserts! (is-eq (get shipper document) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status document) STATUS_DRAFT) ERR_INVALID_STATUS)
    
    ;; Basic compliance check
    (asserts! (> (get value document) u0) ERR_COMPLIANCE_FAILED)
    (asserts! (> (get weight document) u0) ERR_COMPLIANCE_FAILED)
    (asserts! (> (len (get description document)) u10) ERR_COMPLIANCE_FAILED)
    
    (map-set CustomsDocuments
      {document-id: document-id}
      (merge document {
        status: STATUS_SUBMITTED,
        submission-time: stacks-block-height,
        updated-at: stacks-block-height,
        compliance-checked: true
      })
    )
    
    (print {
      action: "document-submitted",
      document-id: document-id,
      submission-time: stacks-block-height
    })
    
    (ok true)
  )
)

;; Document Review and Approval
(define-public (review-document (document-id uint) (new-status uint) (notes (string-ascii 300)))
  (let ((document (unwrap! (map-get? CustomsDocuments {document-id: document-id}) ERR_DOCUMENT_NOT_FOUND)))
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)
    (asserts! (is-eq (get status document) STATUS_SUBMITTED) ERR_INVALID_STATUS)
    
    (map-set CustomsDocuments
      {document-id: document-id}
      (merge document {
        status: new-status,
        updated-at: stacks-block-height,
        approval-time: (if (is-eq new-status STATUS_APPROVED) (some stacks-block-height) none)
      })
    )
    
    (if (is-eq new-status STATUS_APPROVED)
      (map-set DocumentApprovals
        {document-id: document-id}
        {
          approval-officer: tx-sender,
          approval-notes: notes,
          valid-until: (+ stacks-block-height u52560)
        })
      true)
    
    (print {
      action: "document-reviewed",
      document-id: document-id,
      new-status: new-status,
      reviewer: tx-sender
    })
    
    (ok true)
  )
)

;; Query Functions
(define-read-only (get-document (document-id uint))
  (map-get? CustomsDocuments {document-id: document-id})
)

(define-read-only (get-document-approval (document-id uint))
  (map-get? DocumentApprovals {document-id: document-id})
)

(define-read-only (get-user-documents (user principal))
  (map-get? UserDocuments {user: user})
)

(define-read-only (get-processing-fee (document-value uint))
  (calculate-processing-fee document-value)
)

(define-read-only (get-total-documents)
  (var-get total-documents)
)

;; Administrative Functions
(define-public (update-processing-fee-rate (new-rate uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set processing-fee-rate new-rate)
    (print {action: "processing-fee-updated", new-rate: new-rate})
    (ok true)
  )
)

(define-public (extend-document-validity (document-id uint) (additional-blocks uint))
  (let ((approval (unwrap! (map-get? DocumentApprovals {document-id: document-id}) ERR_DOCUMENT_NOT_FOUND)))
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    
    (map-set DocumentApprovals
      {document-id: document-id}
      (merge approval {
        valid-until: (+ (get valid-until approval) additional-blocks)
      })
    )
    
    (print {
      action: "validity-extended",
      document-id: document-id,
      additional-blocks: additional-blocks
    })
    
    (ok true)
  )
)