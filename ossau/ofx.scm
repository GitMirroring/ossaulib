
;; Reading transactions from a Nationwide OFX file.

(define-module (ossau ofx)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (sxml match)
  #:use-module (sxml simple)
  #:export (format-2dp
	    get-transactions
	    tx:date
	    tx:type
	    tx:description
	    tx:amount))

;; Format an AMOUNT of money as a string with 2 decimal places.
;; AMOUNT can be a string or a number."
(define (format-2dp amount)
  (format #f "~,2f" (cond ((number? amount) amount)
			  ((string? amount) (string->number amount))
			  (else (error "AMOUNT should be a number or a string")))))

;; Read and returns the list of transactions from OFXFILE.  Each
;; transaction is represented as (DATE TYPE DESCRIPTION AMOUNT), with
;; all elements being strings.  AMOUNT is positive for income and
;; negative for expenses.
(define (get-transactions ofxfile)
  (let loop ((data (get-tag-value (xml->sxml (get-string-all (open-input-file ofxfile)))
				  'OFX
				  'BANKMSGSRSV1
				  'STMTTRNRS
				  'STMTRS
				  'BANKTRANLIST))
	     (transactions '()))
    (cond ((null? data)
	   (reverse transactions))
	  ((eq? (caar data) 'STMTTRN)
	   (loop (cdr data)
		 (cons (sxml-match (car data)
		         [(STMTTRN (TRNTYPE ,type) (DTPOSTED ,date) (TRNAMT ,amount) (FITID ,fitid) (NAME ,name))
			  (list date type name (format-2dp amount))])
		       transactions)))
	  (else
	   (loop (cdr data) transactions)))))

(define (get-tag-value x . tags)
  (let loop ((x x) (tags tags))
    (cond ((null? tags)
	   x)
	  ((null? x)
	   (error "Unexpected end of data"))
	  ((and (pair? (car x)) (eq? (caar x) (car tags)))
	   (loop (cdar x) (cdr tags)))
	  (else
	   (loop (cdr x) tags)))))

(define tx:date car)
(define tx:type cadr)
(define tx:description caddr)
(define tx:amount cadddr)
