;; (audio tags): reads and changes the tags of music files: MP3 (ID3v1 and
;; ID3v2), FLAC and M4A, and reads those of Ogg Vorbis and Opus.
;;
;; Every format has its own names and encodings for the same few things. Here
;; a tag is a pair of a key and a value, whatever the format: (artist . "Ada").
;; The table fields says what a key is called in each of them. Changes are
;; made field by field in the format's own data, so what this library does not
;; know stays in the file.
(define-library (audio tags)
  (import (scheme base)
          (scheme char)
          (scheme file)
          (srfi 1)
          (srfi 13)
          (only (srfi 151) bitwise-and)
          (scm bytevector)
          (scm charset)
          (scm compression)
          (scm crypto)
          (only (scm fs) file-mode file-size move-file set-file-mode!)
          (scm random access))
  (export audio-tag-ref
          audio-tag-values
          make-picture
          picture-data
          picture-description
          picture-mime-type
          picture-type
          picture?
          read-audio-pictures
          read-audio-properties
          read-audio-tags
          update-audio-tags
          update-audio-tags!)
  (begin

    ;; --- fields -------------------------------------------------------------

    ;; (key kind ID3v2 Vorbis M4A): kind is text, number, flag or date. A key
    ;; without a name in M4A gets a free-form item with the Vorbis name.
    (define fields
      '((title text "TIT2" "TITLE" "\xA9;nam")
        (subtitle text "TIT3" "SUBTITLE" #f)
        (artist text "TPE1" "ARTIST" "\xA9;ART")
        (album text "TALB" "ALBUM" "\xA9;alb")
        (album-artist text "TPE2" "ALBUMARTIST" "aART")
        (composer text "TCOM" "COMPOSER" "\xA9;wrt")
        (lyricist text "TEXT" "LYRICIST" #f)
        (conductor text "TPE3" "CONDUCTOR" #f)
        (remixer text "TPE4" "REMIXER" #f)
        (genre text "TCON" "GENRE" "\xA9;gen")
        (date date "TDRC" "DATE" "\xA9;day")
        (original-date date "TDOR" "ORIGINALDATE" #f)
        (track number "TRCK" "TRACKNUMBER" "trkn")
        (track-total number "TRCK" "TRACKTOTAL" "trkn")
        (disc number "TPOS" "DISCNUMBER" "disk")
        (disc-total number "TPOS" "DISCTOTAL" "disk")
        (grouping text "TIT1" "GROUPING" "\xA9;grp")
        (bpm number "TBPM" "BPM" "tmpo")
        (initial-key text "TKEY" "INITIALKEY" #f)
        (mood text "TMOO" "MOOD" #f)
        (compilation flag "TCMP" "COMPILATION" "cpil")
        (comment text "COMM" "COMMENT" "\xA9;cmt")
        (lyrics text "USLT" "LYRICS" "\xA9;lyr")
        (language text "TLAN" "LANGUAGE" #f)
        (isrc text "TSRC" "ISRC" #f)
        (publisher text "TPUB" "PUBLISHER" #f)
        (copyright text "TCOP" "COPYRIGHT" "cprt")
        (encoded-by text "TENC" "ENCODEDBY" #f)
        (encoder text "TSSE" "ENCODER" "\xA9;too")
        (title-sort text "TSOT" "TITLESORT" "sonm")
        (artist-sort text "TSOP" "ARTISTSORT" "soar")
        (album-sort text "TSOA" "ALBUMSORT" "soal")
        (album-artist-sort text "TSO2" "ALBUMARTISTSORT" "soaa")
        (composer-sort text "TSOC" "COMPOSERSORT" "soco")))

    (define field-key car)
    (define field-kind cadr)
    (define field-id3 caddr)
    (define field-vorbis cadddr)
    (define (field-mp4 f) (list-ref f 4))

    ;; other names some programs use in Vorbis comments
    (define vorbis-aliases
      '(("ALBUM ARTIST" . album-artist)
        ("TOTALTRACKS" . track-total)
        ("TOTALDISCS" . disc-total)
        ("DESCRIPTION" . comment)
        ("UNSYNCEDLYRICS" . lyrics)
        ("LABEL" . publisher)
        ("ORGANIZATION" . publisher)
        ("YEAR" . date)
        ("KEY" . initial-key)))

    ;; Winamp's list; ID3v1 has the number of a genre, ID3v2 may have it
    (define genres
      '#("Blues" "Classic Rock" "Country" "Dance" "Disco" "Funk" "Grunge"
         "Hip-Hop" "Jazz" "Metal" "New Age" "Oldies" "Other" "Pop" "R&B" "Rap"
         "Reggae" "Rock" "Techno" "Industrial" "Alternative" "Ska"
         "Death Metal" "Pranks" "Soundtrack" "Euro-Techno" "Ambient"
         "Trip-Hop" "Vocal" "Jazz+Funk" "Fusion" "Trance" "Classical"
         "Instrumental" "Acid" "House" "Game" "Sound Clip" "Gospel" "Noise"
         "Alt. Rock" "Bass" "Soul" "Punk" "Space" "Meditative"
         "Instrumental Pop" "Instrumental Rock" "Ethnic" "Gothic" "Darkwave"
         "Techno-Industrial" "Electronic" "Pop-Folk" "Eurodance" "Dream"
         "Southern Rock" "Comedy" "Cult" "Gangsta Rap" "Top 40"
         "Christian Rap" "Pop/Funk" "Jungle" "Native American" "Cabaret"
         "New Wave" "Psychedelic" "Rave" "Showtunes" "Trailer" "Lo-Fi"
         "Tribal" "Acid Punk" "Acid Jazz" "Polka" "Retro" "Musical"
         "Rock & Roll" "Hard Rock" "Folk" "Folk-Rock" "National Folk" "Swing"
         "Fast-Fusion" "Bebop" "Latin" "Revival" "Celtic" "Bluegrass"
         "Avantgarde" "Gothic Rock" "Progressive Rock" "Psychedelic Rock"
         "Symphonic Rock" "Slow Rock" "Big Band" "Chorus" "Easy Listening"
         "Acoustic" "Humour" "Speech" "Chanson" "Opera" "Chamber Music"
         "Sonata" "Symphony" "Booty Bass" "Primus" "Porn Groove" "Satire"
         "Slow Jam" "Club" "Tango" "Samba" "Folklore" "Ballad" "Power Ballad"
         "Rhythmic Soul" "Freestyle" "Duet" "Punk Rock" "Drum Solo"
         "A Cappella" "Euro-House" "Dance Hall" "Goa" "Drum & Bass"
         "Club-House" "Hardcore" "Terror" "Indie" "BritPop" "Afro-Punk"
         "Polsk Punk" "Beat" "Christian Gangsta Rap" "Heavy Metal"
         "Black Metal" "Crossover" "Contemporary Christian" "Christian Rock"
         "Merengue" "Salsa" "Thrash Metal" "Anime" "JPop" "Synthpop"
         "Abstract" "Art Rock" "Baroque" "Bhangra" "Big Beat" "Breakbeat"
         "Chillout" "Downtempo" "Dub" "EBM" "Eclectic" "Electro"
         "Electroclash" "Emo" "Experimental" "Garage" "Global" "IDM"
         "Illbient" "Industro-Goth" "Jam Band" "Krautrock" "Leftfield"
         "Lounge" "Math Rock" "New Romantic" "Nu-Breakz" "Post-Punk"
         "Post-Rock" "Psytrance" "Shoegaze" "Space Rock" "Trop Rock"
         "World Music" "Neoclassical" "Audiobook" "Audio Theatre"
         "Neue Deutsche Welle" "Podcast" "Indie Rock" "G-Funk" "Dubstep"
         "Garage Rock" "Psybient"))

    (define (genre-name n)
      (and (exact-integer? n)
           (< -1 n (vector-length genres))
           (vector-ref genres n)))

    (define (genre-number name)
      (let loop ((i 0))
        (cond ((= i (vector-length genres)) #f)
              ((string-ci=? name (vector-ref genres i)) i)
              (else (loop (+ i 1))))))

    ;; --- pictures -------------------------------------------------------------

    (define-record-type picture
      (%make-picture type mime-type description data)
      picture?
      (type picture-type)
      (mime-type picture-mime-type)
      (description picture-description)
      (data picture-data))

    (define picture-types
      '#(other icon other-icon front-cover back-cover leaflet media
         lead-artist artist conductor band composer lyricist
         recording-location during-recording during-performance screen-capture
         fish illustration band-logo publisher-logo))

    (define (picture-type-name n)
      (if (< -1 n (vector-length picture-types))
          (vector-ref picture-types n)
          'other))

    (define (picture-type-number type)
      (or (list-index (lambda (t) (eq? t type)) (vector->list picture-types))
          (error "unknown type of picture" type)))

    (define (image-mime-type data)
      (cond ((bytes-at? data 0 "\xFF;\xD8;") "image/jpeg")
            ((bytes-at? data 1 "PNG") "image/png")
            ((bytes-at? data 0 "GIF8") "image/gif")
            ((and (bytes-at? data 0 "RIFF") (bytes-at? data 8 "WEBP"))
             "image/webp")
            ((bytes-at? data 0 "BM") "image/bmp")
            (else #f)))

    (define (make-picture data . options)
      "Syntax: (make-picture data [type [description]])
Library: (audio tags)
Description: A picture for the field pictures of update-audio-tags. data is a
  bytevector with a JPEG, PNG, GIF, WebP or BMP. type is a symbol, by default
  front-cover; others are back-cover, leaflet, media, artist, band, composer
  and other. description is a string.
Example:
  (make-picture cover-jpeg)"
      (let ((type (if (pair? options) (car options) 'front-cover))
            (description (if (and (pair? options) (pair? (cdr options)))
                             (cadr options)
                             "")))
        (picture-type-number type)
        (%make-picture type
                       (or (image-mime-type data)
                           (error "not a picture with a known format"))
                       description
                       data)))

    ;; --- bytes ----------------------------------------------------------------

    ;; Where the bytes come from: a bytevector or an open file. (read pos n)
    ;; returns at most n bytes, fewer at the end.
    (define-record-type source
      (make-source size read)
      source?
      (size source-size)
      (read source-read))

    (define (bytevector-source bv)
      (let ((size (bytevector-length bv)))
        (make-source size
                     (lambda (pos n) (bytevector-copy bv pos (+ pos n))))))

    (define (read-at src pos n)
      (if (or (< pos 0) (<= n 0) (>= pos (source-size src)))
          (bytevector)
          (let
              ((bv ((source-read src) pos (min n (- (source-size src) pos)))))
            (if (bytevector? bv) bv (bytevector)))))

    ;; Calls proc with a source for audio, a file name or a bytevector.
    (define (call-with-source audio proc)
      (if (bytevector? audio)
          (proc (bytevector-source audio))
          (call-with-random-access-file audio
            'read
            (lambda (f)
              (proc (make-source (random-access-file-size f)
                                 (lambda (pos n)
                                   (random-access-file-read f pos n))))))))

    (define (u8 bv i) (bytevector-u8-ref bv i))
    (define (u16be bv i) (bytevector-u16-ref bv i 'big))
    (define (u24be bv i) (+ (* 65536 (u8 bv i)) (u16be bv (+ i 1))))
    (define (u32be bv i) (bytevector-u32-ref bv i 'big))
    (define (u32le bv i) (bytevector-u32-ref bv i 'little))
    (define (u64be bv i) (+ (* 4294967296 (u32be bv i)) (u32be bv (+ i 4))))

    ;; n as size bytes, the highest first
    (define (integer->bytes n size)
      (let ((bv (make-bytevector size 0)))
        (let loop ((i (- size 1))
                   (n n))
          (when (>= i 0)
            (bytevector-u8-set! bv i (modulo n 256))
            (loop (- i 1) (quotient n 256))))
        bv))

    (define (u32le-bytes n)
      (let ((bv (make-bytevector 4 0)))
        (bytevector-u32-set! bv 0 n 'little)
        bv))

    ;; sizes in ID3 have only 7 bits in a byte
    (define (syncsafe bv i)
      (fold (lambda (k n) (+ (* 128 n) (bitwise-and (u8 bv (+ i k)) 127)))
            0
            '(0 1 2 3)))

    (define (syncsafe-bytes n)
      (when (>= n 268435456) (error "the tag gets too large" n))
      (bytevector (quotient n 2097152)
                  (modulo (quotient n 16384) 128)
                  (modulo (quotient n 128) 128)
                  (modulo n 128)))

    (define (bytes-at? bv pos string)
      (let ((n (string-length string)))
        (and (<= (+ pos n) (bytevector-length bv))
             (let loop ((i 0))
               (or (= i n)
                   (and (= (u8 bv (+ pos i))
                           (char->integer (string-ref string i)))
                        (loop (+ i 1))))))))

    (define (bytes-concatenate parts) (apply bytevector-append parts))

    (define (ascii? string)
      (string-every (lambda (c) (< (char->integer c) 128)) string))

    (define (latin1? string)
      (string-every (lambda (c) (< (char->integer c) 256)) string))

    ;; --- values ---------------------------------------------------------------

    (define (text->number s)
      (let* ((s (string-trim-both s))
             (n (or (string-index s (lambda (c) (not (char-numeric? c))))
                    (string-length s))))
        (and (> n 0) (string->number (substring s 0 n)))))

    ;; "3/12" -> (3 . 12), either may be #f
    (define (text->pair s)
      (let ((slash (string-index s #\/)))
        (if slash
            (cons (text->number (substring s 0 slash))
                  (text->number (substring s (+ slash 1) (string-length s))))
            (cons (text->number s) #f))))

    (define (pair->text n total)
      (string-append (number->string (or n 0))
                     (if total
                         (string-append "/" (number->string total))
                         "")))

    ;; a list with the tag, or without anything if value means nothing
    (define (tag key value)
      (if (or (not value) (equal? value "")) '() (list (cons key value))))

    ;; the tags for the text s of the field f
    (define (text->tags f s)
      (let ((key (field-key f)))
        (case (field-kind f)
          ((number)
           (let ((p (text->pair s)))
             (case key
               ((track)
                (append (tag 'track (nonzero (car p)))
                        (tag 'track-total (nonzero (cdr p)))))
               ((disc)
                (append (tag 'disc (nonzero (car p)))
                        (tag 'disc-total (nonzero (cdr p)))))
               (else (tag key (nonzero (car p)))))))
          ((flag)
           (tag key (and (member (string-trim-both s) '("1" "true")) #t)))
          (else (tag key s)))))

    (define (nonzero n) (and n (> n 0) n))

    (define (value->text v)
      (cond ((string? v) v)
            ((number? v) (number->string v))
            (else "1")))

    ;; The tags in the order of the table, then the others; every field comes
    ;; from where it was found first, unless it has several values there.
    (define (order-tags tags)
      (append (append-map (lambda (f)
                            (filter (lambda (t) (eq? (car t) (field-key f)))
                                    tags))
                          fields)
              (filter (lambda (t) (string? (car t))) tags)))

    (define (audio-tag-values tags key)
      "Syntax: (audio-tag-values tags key)
Library: (audio tags)
Description: The list of all values of key in tags, as read-audio-tags returns
  them; empty if there is none.
Example:
  (audio-tag-values (read-audio-tags \"song.flac\") 'artist)
    => (\"Ada\" \"Grace\")"
      (filter-map (lambda (t) (and (same-key? (car t) key) (cdr t))) tags))

    (define (audio-tag-ref tags key . default)
      "Syntax: (audio-tag-ref tags key [default])
Library: (audio tags)
Description: The first value of key in tags, as read-audio-tags returns them,
  or default (without it, #f) if there is none.
Example:
  (audio-tag-ref (read-audio-tags \"song.mp3\") 'title \"(unknown)\")"
      (let ((values (audio-tag-values tags key)))
        (cond ((pair? values) (car values))
              ((pair? default) (car default))
              (else #f))))

    ;; names that are strings have no fixed upper and lower case
    (define (same-key? a b)
      (if (and (string? a) (string? b)) (string-ci=? a b) (eq? a b)))

    ;; --- changes ----------------------------------------------------------------

    (define (bad-value key value)
      (error (string-append "bad value for the tag "
                            (if (symbol? key) (symbol->string key) key))
             value))

    ;; changes -> ((key value ...) ...), checked; no values: remove
    (define (check-changes changes)
      (map (lambda (change)
             (let* ((key (car change))
                    (value (cdr change))
                    (values (cond ((not value) '())
                                  ((list? value) value)
                                  (else (list value))))
                    (field (assq key fields)))
               (cond ((eq? key 'pictures)
                      (unless (every picture? values) (bad-value key value))
                      (cons key values))
                     ((string? key)
                      (unless
                          (and (every string? values)
                               (not (string-null? key))
                               (not (string-index key #\=)))
                        (bad-value key value))
                      (cons key (remove string-null? values)))
                     ((not field) (error "unknown tag" key))
                     (else (cons key
                                 (remove
                                  (lambda (v) (equal? v ""))
                                  (map (lambda (v) (check-value key field v))
                                       values)))))))
           changes))

    (define (check-value key field v)
      (case (field-kind field)
        ((number)
         (if (and (exact-integer? v) (<= 0 v 65535)) v (bad-value key v)))
        ((flag) (if (eq? v #t) v (bad-value key v)))
        ((date)
         (cond ((string? v) v)
               ((and (exact-integer? v) (<= 1000 v 9999)) (number->string v))
               (else (bad-value key v))))
        (else (if (string? v) v (bad-value key v)))))

    (define (change-for key changes)
      (find (lambda (c) (same-key? (car c) key)) changes))

    ;; the tags after the changes
    (define (merge-tags tags changes)
      (append (remove (lambda (t) (change-for (car t) changes)) tags)
              (append-map (lambda (c)
                            (if (eq? (car c) 'pictures)
                                '()
                                (map (lambda (v) (cons (car c) v)) (cdr c))))
                          changes)))

    ;; The track and the disc share a place with their totals: the first of
    ;; the two keys stands for both.
    (define (main-key key)
      (case key
        ((track-total) 'track)
        ((disc-total) 'disc)
        (else key)))

    (define (total-key key)
      (case key
        ((track) 'track-total)
        ((disc) 'disc-total)
        (else #f)))

    (define (changed-keys changes)
      (delete-duplicates (map (lambda (c) (main-key (car c)))
                              (remove (lambda (c) (eq? (car c) 'pictures))
                                      changes))
                         same-key?))

    ;; the texts for key (a main key) in tags
    (define (tag-texts tags key)
      (let ((total (total-key key)))
        (if total
            (let ((n (audio-tag-ref tags key))
                  (t (audio-tag-ref tags total)))
              (if (or n t) (list (pair->text n t)) '()))
            (map value->text (audio-tag-values tags key)))))

    ;; --- ID3v2 --------------------------------------------------------------------

    ;; A frame as stored: flags are its two bytes, body everything after them.
    (define-record-type frame
      (make-frame id flags body)
      frame?
      (id frame-id)
      (flags frame-flags)
      (body frame-body))

    ;; version 2, 3 or 4; size: the bytes it takes in the file
    (define-record-type id3
      (make-id3 version unsync? frames size)
      id3?
      (version id3-version)
      (unsync? id3-unsync?)
      (frames id3-frames)
      (size id3-size))

    ;; FF 00 stands for FF, so that no player takes a tag for sound
    (define (undo-unsync bv)
      (let ((n (bytevector-length bv)))
        (let ((out (make-bytevector n 0)))
          (let loop ((i 0) (o 0))
            (if (= i n)
                (bytevector-copy out 0 o)
                (let ((b (u8 bv i)))
                  (bytevector-u8-set! out o b)
                  (loop (if (and (= b 255)
                                 (< (+ i 1) n)
                                 (= (u8 bv (+ i 1)) 0))
                            (+ i 2)
                            (+ i 1))
                        (+ o 1))))))))

    (define (frame-id-at? bv i n)
      (and (<= (+ i n) (bytevector-length bv))
           (every (lambda (k)
                    (let ((b (u8 bv (+ i k))))
                      (or (<= 65 b 90) (and (> k 0) (<= 48 b 57)))))
                  (iota n))))

    ;; -> the ID3v2 tag at the start of src, or #f
    (define (read-id3 src)
      (let ((head (read-at src 0 10)))
        (and (= (bytevector-length head) 10)
             (bytes-at? head 0 "ID3")
             (<= 2 (u8 head 3) 4)
             (every (lambda (i) (< (u8 head i) 128)) '(6 7 8 9))
             (let* ((version (u8 head 3))
                    (flags (u8 head 5))
                    (size (syncsafe head 6))
                    (flag? (lambda (n) (odd? (quotient flags n))))
                    (data (read-at src 10 size))
                    (data (if (and (flag? 128) (< version 4))
                              (undo-unsync data)
                              data)))
               (make-id3 version
                         (and (flag? 128) (= version 4))
                         (cond ((not (flag? 64)) (read-frames data 0 version))
                               ;; a compressed ID3v2.2 tag, never used
                               ((= version 2) '())
                               (else (read-frames
                                      data
                                      (extended-header data version)
                                      version)))
                         (+ 10 size
                            (if (and (flag? 16) (= version 4)) 10 0)))))))

    (define (extended-header data version)
      (cond ((< (bytevector-length data) 4) 0)
            ;; some programs set the flag without having the header
            ((frame-id-at? data 0 4) 0)
            ((= version 4) (syncsafe data 0))
            (else (+ 4 (u32be data 0)))))

    (define (read-frames data start version)
      (let* ((n (bytevector-length data))
             (id-size (if (= version 2) 3 4))
             (head-size (if (= version 2) 6 10)))
        (let loop ((i start) (acc '()))
          (if (or (> (+ i head-size) n) (not (frame-id-at? data i id-size)))
              (reverse acc)
              (let* ((size (case version
                             ((2) (u24be data (+ i 3)))
                             ((3) (u32be data (+ i 4)))
                             (else (frame-size data i))))
                     (body (+ i head-size))
                     (end (+ body size)))
                (if (> end n)
                    (reverse acc)
                    (loop end
                          (cons (make-frame
                                 (latin1->string
                                  (bytevector-copy data i (+ i id-size)))
                                 (if (= version 2)
                                     (bytevector 0 0)
                                     (bytevector-copy data (+ i 8) (+ i 10)))
                                 (bytevector-copy data body end))
                                acc))))))))

    ;; ID3v2.4 has sizes with 7 bits in a byte, but iTunes wrote ordinary ones
    ;; for a while. The right size leads to another frame or to the end.
    (define (frame-size data i)
      (let ((safe (syncsafe data (+ i 4)))
            (plain (u32be data (+ i 4))))
        (define (fits? size)
          (let ((next (+ i 10 size)))
            (or (= next (bytevector-length data))
                (and (< next (bytevector-length data))
                     (or (= (u8 data next) 0) (frame-id-at? data next 4))))))
        (cond ((= safe plain) safe)
              ((any (lambda (k) (> (u8 data (+ i k)) 127)) '(4 5 6 7)) plain)
              ((fits? safe) safe)
              ((fits? plain) plain)
              (else safe))))

    ;; the contents of a frame, or #f if they are encrypted or damaged
    (define (frame-content f version unsync?)
      (let* ((flags (u8 (frame-flags f) 1))
             (flag? (lambda (n) (odd? (quotient flags n))))
             (body (frame-body f)))
        (define (drop-bytes bv n)
          (bytevector-copy bv (min n (bytevector-length bv))))
        (guard (e (else #f))
          (case version
            ((2) body)
            ((3)
             (and (not (flag? 64))
                  (let
                      ((body (drop-bytes
                              body
                              (+ (if (flag? 128) 4 0) (if (flag? 32) 1 0)))))
                    (if (flag? 128) (zlib-decompress body) body))))
            (else (and (not (flag? 4))
                       (let* ((body (drop-bytes
                                     body
                                     (+ (if (flag? 64) 1 0)
                                        (if (flag? 1) 4 0))))
                              (body (if (or unsync? (flag? 2))
                                        (undo-unsync body)
                                        body)))
                         (if (flag? 8) (zlib-decompress body) body))))))))

    ;; Text in ID3: the encoding is a byte; 0 Latin-1, 1 UTF-16 with a byte
    ;; order mark, 2 UTF-16 (the high byte first), 3 UTF-8.

    (define (decode-text encoding bv)
      (case encoding
        ((0) (latin1->string bv))
        ((1)
         (let ((mark (and (>= (bytevector-length bv) 2) (u16be bv 0))))
           (cond ((eqv? mark #xFEFF)
                  (bytevector->string/charset bv "utf-16be" 2))
                 ((eqv? mark #xFFFE)
                  (bytevector->string/charset bv "utf-16le" 2))
                 (else (bytevector->string/charset bv "utf-16le")))))
        ((2) (bytevector->string/charset bv "utf-16be"))
        (else (bytevector->string/charset bv 'auto))))

    ;; the position of the zero that ends the text at i, or the end
    (define (text-end encoding bv i)
      (let ((n (bytevector-length bv)))
        (if (memv encoding '(1 2))
            (let loop ((i i))
              (cond ((>= (+ i 1) n) n)
                    ((and (= (u8 bv i) 0) (= (u8 bv (+ i 1)) 0)) i)
                    (else (loop (+ i 2)))))
            (let loop ((i i))
              (cond ((>= i n) n)
                    ((= (u8 bv i) 0) i)
                    (else (loop (+ i 1))))))))

    (define (after-zero encoding bv end)
      (min (bytevector-length bv) (+ end (if (memv encoding '(1 2)) 2 1))))

    ;; the texts from i on, separated by zeros, without empty ones
    (define (decode-texts encoding bv i)
      (let loop ((i i) (acc '()))
        (if (>= i (bytevector-length bv))
            (reverse acc)
            (let* ((end (text-end encoding bv i))
                   (s (decode-text encoding (bytevector-copy bv i end))))
              (loop (after-zero encoding bv end)
                    (if (string-null? s) acc (cons s acc)))))))

    ;; a content with a description: (description . position after it)
    (define (described bv i)
      (let* ((encoding (u8 bv 0))
             (end (text-end encoding bv i)))
        (cons (decode-text encoding (bytevector-copy bv i end))
              (after-zero encoding bv end))))

    ;; "(17)", "17", "(17)Rock", "(4)(51)", "((bracket": the older versions
    ;; have numbers of genres in parentheses
    (define (genre-texts s)
      (let loop ((s s) (acc '()))
        (let
            ((close (and (string-prefix? "(" s)
                         (not (string-prefix? "((" s))
                         (string-index s #\)))))
          (if close
              (let* ((code (substring s 1 close))
                     (name (cond ((genre-name (string->number code 10)))
                                 ((string=? code "RX") "Remix")
                                 ((string=? code "CR") "Cover")
                                 (else #f)))
                     (rest (substring s (+ close 1) (string-length s))))
                (if name (loop rest (cons name acc)) (reverse (cons s acc))))
              (let ((s (if (string-prefix? "((" s) (string-drop s 1) s)))
                (delete-duplicates (reverse
                                    (cond
                                     ((string-null? s) acc)
                                     ((and (string-every char-numeric? s)
                                           (genre-name (string->number s 10)))
                                      =>
                                      (lambda (name) (cons name acc)))
                                     (else (cons s acc))))
                                   string-ci=?))))))

    ;; ID3v2.2 has names with three letters
    (define old-frames
      '(("TT1" . "TIT1")
        ("TT2" . "TIT2")
        ("TT3" . "TIT3")
        ("TP1" . "TPE1")
        ("TP2" . "TPE2")
        ("TP3" . "TPE3")
        ("TP4" . "TPE4")
        ("TCM" . "TCOM")
        ("TXT" . "TEXT")
        ("TLA" . "TLAN")
        ("TCO" . "TCON")
        ("TAL" . "TALB")
        ("TPA" . "TPOS")
        ("TRK" . "TRCK")
        ("TRC" . "TSRC")
        ("TYE" . "TYER")
        ("TDA" . "TDAT")
        ("TIM" . "TIME")
        ("TRD" . "TRDA")
        ("TMT" . "TMED")
        ("TFT" . "TFLT")
        ("TBP" . "TBPM")
        ("TCR" . "TCOP")
        ("TPB" . "TPUB")
        ("TEN" . "TENC")
        ("TSS" . "TSSE")
        ("TOF" . "TOFN")
        ("TLE" . "TLEN")
        ("TSI" . "TSIZ")
        ("TDY" . "TDLY")
        ("TKE" . "TKEY")
        ("TOT" . "TOAL")
        ("TOA" . "TOPE")
        ("TOL" . "TOLY")
        ("TOR" . "TORY")
        ("TXX" . "TXXX")
        ("TCP" . "TCMP")
        ("TST" . "TSOT")
        ("TSP" . "TSOP")
        ("TSA" . "TSOA")
        ("TS2" . "TSO2")
        ("TSC" . "TSOC")
        ("WAF" . "WOAF")
        ("WAR" . "WOAR")
        ("WAS" . "WOAS")
        ("WCM" . "WCOM")
        ("WCP" . "WCOP")
        ("WPB" . "WPUB")
        ("WXX" . "WXXX")
        ("COM" . "COMM")
        ("ULT" . "USLT")
        ("SLT" . "SYLT")
        ("IPL" . "IPLS")
        ("MCI" . "MCDI")
        ("ETC" . "ETCO")
        ("MLL" . "MLLT")
        ("STC" . "SYTC")
        ("RVA" . "RVAD")
        ("EQU" . "EQUA")
        ("REV" . "RVRB")
        ("GEO" . "GEOB")
        ("CNT" . "PCNT")
        ("POP" . "POPM")
        ("BUF" . "RBUF")
        ("CRA" . "AENC")
        ("UFI" . "UFID")
        ("PIC" . "APIC")
        ("PCS" . "PCST")
        ("GP1" . "GRP1")))

    ;; The tag as ID3v2.3, which has the same frames with longer names; only
    ;; pictures differ. Frames without a counterpart are left out.
    (define (upgrade-id3 t)
      (if (> (id3-version t) 2)
          t
          (make-id3 3 #f
                    (filter-map (lambda (f)
                                  (let ((new (assoc (frame-id f) old-frames))
                                        (body (frame-body f)))
                                    (and
                                     new
                                     (make-frame
                                      (cdr new)
                                      (bytevector 0 0)
                                      (if
                                       (and (string=? (cdr new) "APIC")
                                            (> (bytevector-length body) 4))
                                       (upgrade-picture body)
                                       body)))))
                                (id3-frames t))
                    (id3-size t))))

    (define (upgrade-picture body)
      (let
          ((format (string-downcase (latin1->string
                                     (bytevector-copy body 1 4)))))
        (bytevector-append (bytevector-copy body 0 1)
                           (string->latin1
                            (string-append
                             "image/"
                             (if (string=? format "jpg") "jpeg" format)))
                           (bytevector 0)
                           (bytevector-copy body 4))))

    ;; Calls (proc content) with every readable frame id of t (at least
    ;; version 3) and returns the list of the results.
    (define (map-frames proc t id)
      (filter-map (lambda (f)
                    (and (string=? (frame-id f) id)
                         (let
                             ((content (frame-content f
                                                      (id3-version t)
                                                      (id3-unsync? t))))
                           (and content
                                (> (bytevector-length content) 1)
                                ;; a damaged frame counts as none
                                (guard (e (else #f)) (proc content))))))
                  (id3-frames t)))

    (define (frame-texts t id)
      (concatenate (map-frames (lambda (c) (decode-texts (u8 c 0) c 1))
                               t
                               id)))

    ;; the frames COMM and USLT: ((description . text) ...)
    (define (language-texts t id)
      (map-frames (lambda (c)
                    (let ((d (described c 4)))
                      (cons (car d)
                            (decode-text
                             (u8 c 0)
                             (bytevector-copy
                              c
                              (cdr d)
                              (text-end (u8 c 0) c (cdr d)))))))
                  t
                  id))

    ;; Programs put data of their own into comments, with a description. The
    ;; comment for people has none, or at least is not one of iTunes'.
    (define (plain-text? description)
      (not (or (string-prefix-ci? "iTun" description)
               (string-prefix-ci? "ID3v1" description)
               (string-prefix-ci? "Songs-DB" description))))

    (define (main-texts texts)
      (let ((plain (filter (lambda (t) (string-null? (car t))) texts)))
        (if (pair? plain)
            plain
            (filter (lambda (t) (plain-text? (car t))) texts))))

    ;; ID3v2.3 has the date in three frames: year, DDMM, HHMM
    (define (id3-date t)
      (let* ((first (lambda (id)
                      (let ((ts (frame-texts t id)))
                        (and (pair? ts) (car ts)))))
             (year (first "TYER"))
             (day (first "TDAT"))
             (time (first "TIME"))
             (four? (lambda (s)
                      (and s
                           (= (string-length s) 4)
                           (string-every char-numeric? s)))))
        (cond ((first "TDRC"))
              ((not year) #f)
              ((not (and (four? year) (four? day))) year)
              (else (string-append year "-"
                                   (substring day 2 4)
                                   "-"
                                   (substring day 0 2)
                                   (if (four? time)
                                       (string-append "T"
                                                      (substring time 0 2)
                                                      ":"
                                                      (substring time 2 4))
                                       ""))))))

    (define (id3-tags old)
      (let ((t (upgrade-id3 old)))
        (order-tags (append (append-map
                             (lambda (f)
                               (let ((id (field-id3 f)))
                                 (case (field-key f)
                                   ((track-total disc-total) '())
                                   ((date) (tag 'date (id3-date t)))
                                   ((original-date)
                                    (let
                                        ((ts
                                          (append (frame-texts t id)
                                                  (frame-texts t "TORY"))))
                                      (if (pair? ts)
                                          (tag 'original-date (car ts))
                                          '())))
                                   ((genre)
                                    (map
                                     (lambda (s) (cons 'genre s))
                                     (append-map genre-texts
                                                 (frame-texts t id))))
                                   ((comment lyrics)
                                    (append-map
                                     (lambda (d) (tag (field-key f) (cdr d)))
                                     (main-texts (language-texts t id))))
                                   (else
                                    (let ((ts (frame-texts t id)))
                                      (cond
                                       ((null? ts) '())
                                       ((eq? (field-kind f) 'text)
                                        (map
                                         (lambda (s) (cons (field-key f) s))
                                         ts))
                                       (else (text->tags f (car ts)))))))))
                             fields)
                            (concatenate
                             (map-frames
                              (lambda (c)
                                (let ((d (described c 1)))
                                  (map (lambda (s) (cons (car d) s))
                                       (decode-texts (u8 c 0) c (cdr d)))))
                              t
                              "TXXX"))))))

    (define (id3-pictures old)
      (let ((t (upgrade-id3 old)))
        (map-frames (lambda (c)
                      (let* ((mime-end (text-end 0 c 1))
                             (mime (latin1->string
                                    (bytevector-copy c 1 mime-end)))
                             (d (described c (+ mime-end 2)))
                             (data (bytevector-copy c (cdr d))))
                        ;; "-->": only the address of a picture
                        (and (not (string=? mime "-->"))
                             (%make-picture
                              (picture-type-name (u8 c (+ mime-end 1)))
                              (or (image-mime-type data) mime)
                              (car d)
                              data))))
                    t
                    "APIC")))

    ;; Writing

    ;; -> the encoding for all of strings: version 3 has no UTF-8
    (define (encoding-for version strings)
      (cond ((every ascii? strings) 0)
            ((= version 4) 3)
            ((every latin1? strings) 0)
            (else 1)))

    (define (encode-text encoding s)
      (case encoding
        ((0) (string->latin1 s))
        ((1)
         (bytevector-append (bytevector #xFF #xFE)
                            (string->bytevector/charset s "utf-16le")))
        (else (string->utf8 s))))

    (define (zero encoding)
      (if (= encoding 1) (bytevector 0 0) (bytevector 0)))

    (define (new-frame id . parts)
      (make-frame id (bytevector 0 0) (bytes-concatenate parts)))

    ;; texts, separated by zeros
    (define (join-texts encoding texts)
      (bytes-concatenate (cons (encode-text encoding (car texts))
                               (append-map
                                (lambda (s)
                                  (list (zero encoding)
                                        (encode-text encoding s)))
                                (cdr texts)))))

    (define (text-frame version id texts)
      (let ((encoding (encoding-for version texts)))
        (new-frame id (bytevector encoding) (join-texts encoding texts))))

    (define (language-frame version id text)
      (let ((encoding (encoding-for version (list text))))
        (new-frame id
                   (bytevector encoding)
                   (string->utf8 "eng")
                   (encode-text encoding "")
                   (zero encoding)
                   (encode-text encoding text))))

    (define (user-frame version name texts)
      (let ((encoding (encoding-for version (cons name texts))))
        (new-frame "TXXX"
                   (bytevector encoding)
                   (encode-text encoding name)
                   (zero encoding)
                   (join-texts encoding texts))))

    (define (picture-frame version p)
      (let* ((description (picture-description p))
             (encoding (encoding-for version (list description))))
        (new-frame "APIC"
                   (bytevector encoding)
                   (string->latin1 (picture-mime-type p))
                   (bytevector 0 (picture-type-number (picture-type p)))
                   (encode-text encoding description)
                   (zero encoding)
                   (picture-data p))))

    ;; "2024-05-01T12:30" as the frames of ID3v2.3
    (define (date-frames s)
      (define (digits i n)
        (and (<= (+ i n) (string-length s))
             (string-every char-numeric? (substring s i (+ i n)))
             (substring s i (+ i n))))
      (let ((year (digits 0 4))
            (month (digits 5 2))
            (day (digits 8 2))
            (hour (digits 11 2))
            (minute (digits 14 2)))
        (define day-and-month
          (and year month day (list (string-append day month))))
        (define hour-and-minute
          (and day-and-month hour minute (list (string-append hour minute))))
        (filter-map (lambda (id texts) (and texts (text-frame 3 id texts)))
                    '("TYER" "TDAT" "TIME")
                    (list (list (or year s)) day-and-month hour-and-minute))))

    (define (new-frames version key tags)
      (let ((texts (tag-texts tags key)))
        (cond ((null? texts) '())
              ((string? key) (list (user-frame version key texts)))
              (else (let ((id (field-id3 (assq key fields))))
                      (case key
                        ((comment lyrics)
                         (list (language-frame version id
                                               (string-join texts "\n"))))
                        ((date)
                         (if (= version 3)
                             (date-frames (car texts))
                             (list (text-frame version id
                                               (list (car texts))))))
                        ((original-date)
                         (list (text-frame version
                                           (if (= version 3) "TORY" id)
                                           (list (car texts)))))
                        (else (list (text-frame version id texts)))))))))

    ;; is f one of the frames that have the value of key?
    (define (frame-of-key? t f key)
      (let ((id (frame-id f)))
        (define (description at)
          (let ((c (frame-content f (id3-version t) (id3-unsync? t))))
            (guard (e (else #f)) (and c (car (described c at))))))
        (cond ((string? key)
               (and (string=? id "TXXX")
                    (let ((d (description 1))) (and d (string-ci=? d key)))))
              ((eq? key 'date) (member id '("TDRC" "TYER" "TDAT" "TIME")))
              ((eq? key 'original-date) (member id '("TDOR" "TORY")))
              ((not (string=? id (field-id3 (assq key fields)))) #f)
              ((memq key '(comment lyrics))
               (let ((d (description 4)))
                 (and d
                      (if (any (lambda (x) (string-null? (car x)))
                               (language-texts t id))
                          (string-null? d)
                          (plain-text? d)))))
              (else #t))))

    ;; tags: all of them after the changes. -> the new tag, or no bytes
    (define (update-id3 old tags changes)
      (let* ((t (if old (upgrade-id3 old) (make-id3 4 #f '() 0)))
             (version (id3-version t))
             (keys (changed-keys changes))
             (pictures (assq 'pictures changes))
             (kept (remove (lambda (f)
                             (or (and pictures (string=? (frame-id f) "APIC"))
                                 (any (lambda (key) (frame-of-key? t f key))
                                      keys)))
                           (id3-frames t)))
             (frames (append (map (lambda (f) (plain-frame t f)) kept)
                             (append-map
                              (lambda (key) (new-frames version key tags))
                              keys)
                             (if pictures
                                 (map (lambda (p) (picture-frame version p))
                                      (cdr pictures))
                                 '()))))
        (if (null? frames)
            (bytevector)
            (write-id3 version frames (id3-size t)))))

    ;; The new tag says nothing about unsynchronisation, so a frame that
    ;; relied on the tag's word is written without it.
    (define (plain-frame t f)
      (if (and (id3-unsync? t) (even? (quotient (u8 (frame-flags f) 1) 2)))
          (make-frame (frame-id f)
                      (frame-flags f)
                      (undo-unsync (frame-body f)))
          f))

    ;; The tag gets the size it had if that is enough, and otherwise some
    ;; space for later changes.
    (define (write-id3 version frames old-size)
      (let* ((body (bytes-concatenate (append-map
                                       (lambda (f)
                                         (let
                                             ((n
                                               (bytevector-length
                                                (frame-body f))))
                                           (list
                                            (string->latin1 (frame-id f))
                                            (if (= version 4)
                                                (syncsafe-bytes n)
                                                (integer->bytes n 4))
                                            (frame-flags f)
                                            (frame-body f))))
                                       frames)))
             (n (bytevector-length body))
             (size (if (<= (+ n 10) old-size) (- old-size 10) (+ n 1024))))
        (bytevector-append (string->utf8 "ID3")
                           (bytevector version 0 0)
                           (syncsafe-bytes size)
                           body
                           (make-bytevector (- size n) 0))))

    ;; --- ID3v1 ----------------------------------------------------------------------

    ;; 128 bytes at the end of the file, or #f
    (define (read-id3v1 src)
      (let ((bv (read-at src (- (source-size src) 128) 128)))
        (and (= (bytevector-length bv) 128) (bytes-at? bv 0 "TAG") bv)))

    (define (id3v1-tags bv)
      (define (text key start end)
        (let ((stop (min end (text-end 0 bv start))))
          (tag key
               (string-trim-both (latin1->string
                                  (bytevector-copy bv start stop))))))
      (let ((track? (and (= (u8 bv 125) 0) (> (u8 bv 126) 0))))
        (append (text 'title 3 33)
                (text 'artist 33 63)
                (text 'album 63 93)
                (tag 'genre (genre-name (u8 bv 127)))
                (text 'date 93 97)
                (tag 'track (and track? (u8 bv 126)))
                (text 'comment 97 (if track? 125 127)))))

    (define (write-id3v1 tags)
      (define (text key n)
        (let* ((s (value->text (audio-tag-ref tags key "")))
               (bv (string->bytevector/charset s "iso-8859-1"))
               (out (make-bytevector n 0)))
          (bytevector-copy! out 0 bv 0 (min n (bytevector-length bv)))
          out))
      (let ((track (audio-tag-ref tags 'track 0)))
        (bytevector-append (string->utf8 "TAG")
                           (text 'title 30)
                           (text 'artist 30)
                           (text 'album 30)
                           (text 'date 4)
                           (text 'comment 28)
                           (bytevector 0
                                       (if (< track 256) track 0)
                                       (or
                                        (genre-number
                                         (audio-tag-ref tags 'genre ""))
                                        255)))))

    ;; --- MP3 --------------------------------------------------------------------------

    (define (mp3-tags src)
      (let* ((t (read-id3 src))
             (tags (if t (id3-tags t) '()))
             (v1 (read-id3v1 src)))
        ;; ID3v1 cuts everything at 30 characters, so it only helps out
        (if v1
            (order-tags (append tags
                                (remove (lambda (x) (assq (car x) tags))
                                        (id3v1-tags v1))))
            tags)))

    (define (update-mp3 bv changes)
      (let* ((src (bytevector-source bv))
             (old (read-id3 src))
             (v1 (read-id3v1 src))
             (tags (merge-tags (mp3-tags src) changes))
             ;; what only ID3v1 has gets its frames, too
             (extra (if (and v1 (not old))
                        (filter-map (lambda (x)
                                      (and (not (change-for (car x) changes))
                                           (list (car x) (cdr x))))
                                    (id3v1-tags v1))
                        '()))
             (start (min (if old (id3-size old) 0) (bytevector-length bv)))
             (end (- (bytevector-length bv) (if v1 128 0))))
        (bytevector-append (update-id3 old tags (append changes extra))
                           (bytevector-copy bv start (max start end))
                           (if v1 (write-id3v1 tags) (bytevector)))))

    ;; kbit/s by index, for layers 1 to 3 of MPEG 1 and of MPEG 2
    (define bitrates
      '#(#(0 32 64 96 128 160 192 224 256 288 320 352 384 416 448)
         #(0 32 48 56 64 80 96 112 128 160 192 224 256 320 384)
         #(0 32 40 48 56 64 80 96 112 128 160 192 224 256 320)
         #(0 32 48 56 64 80 96 112 128 144 160 176 192 224 256)
         #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160)
         #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160)))

    ;; The header of an MPEG frame at i: (size samples rate channels bitrate
    ;; mpeg1?), or #f if there is none.
    (define (mpeg-header bv i)
      (and (<= (+ i 4) (bytevector-length bv))
           (= (u8 bv i) 255)
           (let* ((b1 (u8 bv (+ i 1)))
                  (b2 (u8 bv (+ i 2)))
                  (version (modulo (quotient b1 8) 4)) ; 3: 1, 2: 2, 0: 2.5
                  (layer (- 4 (modulo (quotient b1 2) 4)))
                  (rate-index (modulo (quotient b2 4) 4))
                  (bitrate-index (quotient b2 16)))
             (and (>= b1 224)
                  (not (= version 1))
                  (< layer 4)
                  (< rate-index 3)
                  (< 0 bitrate-index 15)
                  (let* ((mpeg1? (= version 3))
                         (rate (quotient
                                (vector-ref '#(44100 48000 32000) rate-index)
                                (case version
                                  ((3) 1)
                                  ((2) 2)
                                  (else 4))))
                         (bitrate (* 1000
                                     (vector-ref
                                      (vector-ref
                                       bitrates
                                       (+ (- layer 1) (if mpeg1? 0 3)))
                                      bitrate-index)))
                         (samples (cond ((= layer 1) 384)
                                        ((and (= layer 3) (not mpeg1?)) 576)
                                        (else 1152)))
                         (padding (modulo (quotient b2 2) 2)))
                    (list (if (= layer 1)
                              (* 4 (+ (quotient (* 12 bitrate) rate) padding))
                              (+ (quotient (* (quotient samples 8) bitrate)
                                           rate)
                                 padding))
                          samples
                          rate
                          (if (= (quotient (u8 bv (+ i 3)) 64) 3) 1 2)
                          bitrate
                          mpeg1?))))))

    ;; -> (position . header) of the first frame, which another one follows
    (define (first-mpeg-frame src start)
      (let* ((bv (read-at src start 131072))
             (n (bytevector-length bv)))
        (let loop ((i 0))
          (let ((h (mpeg-header bv i)))
            (cond ((>= i n) #f)
                  ((and h
                        (let ((next (+ i (car h))))
                          (if (< (+ next 4) n)
                              (mpeg-header bv next)
                              (= (+ start next) (source-size src)))))
                   (cons (+ start i) h))
                  (else (loop (+ i 1))))))))

    (define (mp3-properties src)
      (let* ((t (read-id3 src))
             (found (first-mpeg-frame src (if t (id3-size t) 0))))
        (if (not found)
            '((format . mp3))
            (let-values
                (((samples rate channels bitrate mpeg1?)
                  (apply values (cddr found))))
              (let* ((start (car found))
                     (bytes (- (source-size src)
                               start
                               (if (read-id3v1 src) 128 0)))
                     (bv (read-at src start 200))
                     ;; the first frame may say how many there are
                     (xing (+ 4
                              (if mpeg1?
                                  (if (= channels 1) 17 32)
                                  (if (= channels 1) 9 17))))
                     (frames (cond ((and
                                     (or (bytes-at? bv xing "Xing")
                                         (bytes-at? bv xing "Info"))
                                     (odd? (u8 bv (+ xing 7))))
                                    (u32be bv (+ xing 8)))
                                   ((bytes-at? bv 36 "VBRI") (u32be bv 50))
                                   (else #f)))
                     (duration (if (and frames (> frames 0))
                                   (/ (* frames samples) rate)
                                   (/ (* 8 bytes) bitrate))))
                (properties 'mp3 duration rate channels bytes))))))

    ;; duration: exact seconds or #f; bytes: those of the sound
    (define (properties format duration rate channels bytes)
      `((format . ,format)
        ,@(if (and duration (> duration 0))
              `((duration . ,(inexact duration))
                (bitrate . ,(exact (round (/ (* 8 bytes) duration)))))
              '())
        (sample-rate . ,rate)
        (channels . ,channels)))

    ;; --- Vorbis comments (FLAC and Ogg) -------------------------------------------------

    ;; bv from i on: -> (vendor (NAME . value) ...); names in upper case
    (define (read-comments bv i)
      (define (size-at i)
        (let ((size (and (<= (+ i 4) (bytevector-length bv)) (u32le bv i))))
          (if (and size (<= (+ i 4 size) (bytevector-length bv)))
              size
              (error "the comments in the file are damaged"))))
      (define (text i n) (bytevector->string/charset bv 'auto i (+ i n)))
      (let* ((n (bytevector-length bv))
             (vendor-size (size-at i))
             (start (+ i 4 vendor-size)))
        (cons (text (+ i 4) vendor-size)
              (let loop ((i (+ start 4))
                         (count (if (<= (+ start 4) n) (u32le bv start) 0))
                         (acc '()))
                (if (or (= count 0) (> (+ i 4) n) (> (+ i 4 (u32le bv i)) n))
                    (reverse acc)
                    (let* ((size (u32le bv i))
                           (s (text (+ i 4) size))
                           (eq (string-index s #\=)))
                      (loop (+ i 4 size)
                            (- count 1)
                            (if eq
                                (cons (cons (string-upcase (substring s 0 eq))
                                            (string-drop s (+ eq 1)))
                                      acc)
                                acc))))))))

    (define picture-comment "METADATA_BLOCK_PICTURE")

    ;; the field for a name, or #f
    (define (vorbis-field name)
      (or (find (lambda (f) (string=? (field-vorbis f) name)) fields)
          (let ((alias (assoc name vorbis-aliases)))
            (and alias (assq (cdr alias) fields)))))

    (define (comments-tags comments)
      (order-tags (let loop ((cs comments) (acc '()))
                    (if (null? cs)
                        (reverse acc)
                        (let* ((name (caar cs))
                               (f (vorbis-field name))
                               (new (cond
                                     ((member
                                       name
                                       (list picture-comment "COVERART"))
                                      '())
                                     (f (text->tags f (cdar cs)))
                                     (else (tag name (cdar cs)))))
                               ;; only texts can have several values
                               (new (remove
                                     (lambda (t)
                                       (and f
                                            (not (eq? (field-kind f) 'text))
                                            (assq (car t) acc)))
                                     new)))
                          (loop (cdr cs) (append (reverse new) acc)))))))

    (define (update-comments comments tags changes)
      (let ((keys (changed-keys changes)))
        (append (remove (lambda (c)
                          (let ((f (vorbis-field (car c))))
                            (any (lambda (key)
                                   (if (string? key)
                                       (string-ci=? key (car c))
                                       (and
                                        f
                                        (eq? (main-key (field-key f)) key))))
                                 keys)))
                        comments)
                (append-map (lambda (key)
                              (append-map
                               (lambda (key)
                                 (let
                                     ((name
                                       (if (string? key)
                                           (string-upcase key)
                                           (field-vorbis (assq key fields)))))
                                   (map
                                    (lambda (v) (cons name (value->text v)))
                                    (audio-tag-values tags key))))
                               (if (total-key key)
                                   (list key (total-key key))
                                   (list key))))
                            keys))))

    (define (write-comments vendor comments)
      (define (sized s)
        (let ((bv (string->utf8 s)))
          (bytevector-append (u32le-bytes (bytevector-length bv)) bv)))
      (bytes-concatenate (append (list (sized vendor)
                                       (u32le-bytes (length comments)))
                                 (map (lambda (c)
                                        (sized
                                         (string-append (car c) "=" (cdr c))))
                                      comments))))

    (define (read-picture-block bv)
      (guard (e (else #f))
        (let* ((mime-size (u32be bv 4))
               (i (+ 8 mime-size))
               (text-size (u32be bv i))
               (j (+ i 4 text-size 16))
               (size (u32be bv j))
               (data (bytevector-copy bv (+ j 4) (+ j 4 size))))
          (%make-picture (picture-type-name (u32be bv 0))
                         (or (image-mime-type data)
                             (latin1->string (bytevector-copy bv 8 i)))
                         (bytevector->string/charset bv
                                                     'auto
                                                     (+ i 4)
                                                     (+ i 4 text-size))
                         data))))

    (define (write-picture-block p)
      (let ((mime (string->latin1 (picture-mime-type p)))
            (text (string->utf8 (picture-description p)))
            (data (picture-data p)))
        (bytevector-append (integer->bytes
                            (picture-type-number (picture-type p))
                            4)
                           (integer->bytes (bytevector-length mime) 4)
                           mime
                           (integer->bytes (bytevector-length text) 4)
                           text
                           ;; width, height, depth and colors: unknown
                           (make-bytevector 16 0)
                           (integer->bytes (bytevector-length data) 4)
                           data)))

    ;; --- FLAC ---------------------------------------------------------------------------

    ;; some files have an ID3 tag in front
    (define (flac-start src)
      (let* ((t (read-id3 src))
             (start (if t (id3-size t) 0)))
        (and (bytes-at? (read-at src start 4) 0 "fLaC") start)))

    ;; -> ((type start . end) ...) of the metadata blocks' contents
    (define (flac-blocks src)
      (let loop ((pos (+ 4 (flac-start src)))
                 (acc '()))
        (let ((head (read-at src pos 4)))
          (if (< (bytevector-length head) 4)
              (error "the FLAC file is damaged")
              (let* ((start (+ pos 4))
                     (end (+ start (u24be head 1)))
                     (acc (cons (cons* (modulo (u8 head 0) 128) start end)
                                acc)))
                (cond ((> end (source-size src))
                       (error "the FLAC file is damaged"))
                      ((>= (u8 head 0) 128) (reverse acc))
                      (else (loop end acc))))))))

    (define (block-bytes src b) (read-at src (cadr b) (- (cddr b) (cadr b))))

    (define (flac-comments src blocks)
      (let ((b (assv 4 blocks)))
        (if b (read-comments (block-bytes src b) 0) '("dabscm"))))

    (define (flac-tags src)
      (comments-tags (cdr (flac-comments src (flac-blocks src)))))

    (define (flac-pictures src)
      (filter-map (lambda (b)
                    (and (= (car b) 6)
                         (read-picture-block (block-bytes src b))))
                  (flac-blocks src)))

    (define (flac-properties src)
      (let* ((blocks (flac-blocks src))
             (info (block-bytes src (car blocks)))
             (rate (quotient (u24be info 10) 16))
             (channels (+ 1 (modulo (quotient (u8 info 12) 2) 8)))
             (samples (+ (* (modulo (u8 info 13) 16) 4294967296)
                         (u32be info 14))))
        (properties 'flac
                    (and (> rate 0) (/ samples rate))
                    rate
                    channels
                    (- (source-size src) (cddr (last blocks))))))

    (define (update-flac bv changes)
      (let* ((src (bytevector-source bv))
             (blocks (flac-blocks src))
             (old (flac-comments src blocks))
             (tags (merge-tags (comments-tags (cdr old)) changes))
             (pictures (assq 'pictures changes))
             (new (append (filter-map (lambda (b)
                                        (and
                                         (not
                                          (memv
                                           (car b)
                                           (if pictures '(1 4 6) '(1 4))))
                                         (cons (car b) (block-bytes src b))))
                                      blocks)
                          (list (cons 4
                                      (write-comments
                                       (car old)
                                       (update-comments (cdr old)
                                                        tags
                                                        changes))))
                          (if pictures
                              (map (lambda (p)
                                     (cons 6 (write-picture-block p)))
                                   (cdr pictures))
                              '())))
             (start (+ 4 (flac-start src)))
             (end (cddr (last blocks)))
             (size (fold (lambda (b n) (+ n 4 (bytevector-length (cdr b))))
                         4
                         new))
             ;; the old size if possible, else some space for later changes
             (padding (if (<= size (- end start)) (- end start size) 1024)))
        (define (write-block b last?)
          (let ((n (bytevector-length (cdr b))))
            (when (>= n 16777216)
              (error "too large for a FLAC file (16 MB)" n))
            (bytevector-append (bytevector (+ (car b) (if last? 128 0)))
                               (integer->bytes n 3)
                               (cdr b))))
        (bytes-concatenate (append (list (bytevector-copy bv 0 start))
                                   (map (lambda (b) (write-block b #f)) new)
                                   (list
                                    (write-block
                                     (cons 1 (make-bytevector padding 0))
                                     #t)
                                    (bytevector-copy bv end))))))

    ;; --- Ogg (Vorbis and Opus) ------------------------------------------------------------

    ;; the first two packets of the first stream, and its number
    (define (ogg-start src)
      (let loop ((pos 0) (serial #f) (parts '()) (packets '()))
        (let* ((head (read-at src pos 282)))
          (unless
              (and (>= (bytevector-length head) 27)
                   (bytes-at? head 0 "OggS")
                   (>= (bytevector-length head) (+ 27 (u8 head 26))))
            (error "the Ogg file is damaged"))
          (let* ((count (u8 head 26))
                 (sizes (map (lambda (i) (u8 head (+ 27 i))) (iota count)))
                 (body (+ pos 27 count))
                 (next (+ body (fold + 0 sizes)))
                 (id (u32le head 14)))
            (if (and serial (not (= id serial)))
                (loop next serial parts packets)
                (let ((data (read-at src body (- next body))))
                  (let segment
                      ((sizes sizes)
                       (i 0)
                       (from 0)
                       (parts parts)
                       (packets packets))
                    (cond ((= (length packets) 2)
                           (list id (cadr packets) (car packets)))
                          ((null? sizes)
                           (loop next id
                                 (cons (bytevector-copy data from i) parts)
                                 packets))
                          ;; a segment of less than 255 bytes ends a packet
                          ((< (car sizes) 255)
                           (let
                               ((end (min (+ i (car sizes))
                                          (bytevector-length data))))
                             (segment (cdr sizes)
                                      end
                                      end
                                      '()
                                      (cons
                                       (bytes-concatenate
                                        (reverse
                                         (cons (bytevector-copy data from end)
                                               parts)))
                                       packets))))
                          (else (segment
                                 (cdr sizes)
                                 (min (+ i 255) (bytevector-length data))
                                 from
                                 parts
                                 packets))))))))))

    (define (ogg-comments src)
      (let ((packet (caddr (ogg-start src))))
        (cond ((bytes-at? packet 0 "\x3;vorbis")
               (cdr (read-comments packet 7)))
              ((bytes-at? packet 0 "OpusTags") (cdr (read-comments packet 8)))
              (else (error "not an Ogg file with Vorbis or Opus")))))

    (define (ogg-pictures src)
      (filter-map (lambda (c)
                    (and (string=? (car c) picture-comment)
                         (guard (e (else #f))
                           (read-picture-block (base64-decode (cdr c))))))
                  (ogg-comments src)))

    ;; the position in samples at the end of the stream: in its last page
    (define (ogg-samples src serial)
      (let* ((start (max 0 (- (source-size src) 70000)))
             (bv (read-at src start 70000)))
        (let loop ((i (- (bytevector-length bv) 27)))
          (cond ((< i 0) 0)
                ((and (= (u8 bv i) 79)
                      (bytes-at? bv i "OggS")
                      (= (u32le bv (+ i 14)) serial)
                      (< (u8 bv (+ i 13)) 128))
                 (+ (u32le bv (+ i 6)) (* 4294967296 (u32le bv (+ i 10)))))
                (else (loop (- i 1)))))))

    (define (ogg-properties src)
      (let* ((start (ogg-start src))
             (head (cadr start))
             (samples (ogg-samples src (car start))))
        (if (bytes-at? head 0 "OpusHead")
            ;; Opus always counts at 48 kHz, with some samples to skip
            (properties 'opus
                        (/ (max 0
                                (- samples
                                   (bytevector-u16-ref head 10 'little)))
                           48000)
                        48000
                        (u8 head 9)
                        (source-size src))
            (let ((rate (u32le head 12)))
              (properties 'vorbis
                          (and (> rate 0) (/ samples rate))
                          rate
                          (u8 head 11)
                          (source-size src))))))

    ;; --- M4A ------------------------------------------------------------------------------

    ;; An M4A file consists of boxes in boxes: a size, a type with four letters,
    ;; and the contents. The tags are in moov/udta/meta/ilst.

    (define-record-type box
      (make-box type start body end)
      box?
      (type box-type)
      (start box-start)
      (body box-body)
      (end box-end))

    (define (boxes src start end)
      (let loop ((pos start) (acc '()))
        (let ((head (read-at src pos 16)))
          (if (or (< (bytevector-length head) 8) (> (+ pos 8) end))
              (reverse acc)
              (let* ((size (u32be head 0))
                     (large? (and (= size 1) (= (bytevector-length head) 16)))
                     (size (cond (large? (u64be head 8))
                                 ;; up to the end: only the last of the file
                                 ((and (= size 0) (= end (source-size src)))
                                  (- end pos))
                                 (else size)))
                     (stop (+ pos size)))
                (if (or (< size 8) (> stop end))
                    (reverse acc)
                    (loop stop
                          (cons (make-box
                                 (latin1->string (bytevector-copy head 4 8))
                                 pos
                                 (+ pos (if large? 16 8))
                                 stop)
                                acc))))))))

    (define (children src b)
      (boxes src
             (+ (box-body b)
                ;; meta starts with a version, except in QuickTime
                (if (and (string=? (box-type b) "meta")
                         (not (bytes-at? (read-at src (box-body b) 8)
                                         4
                                         "hdlr")))
                    4
                    0))
             (box-end b)))

    ;; Raises an error unless the boxes in b (if there is one) fill it: a
    ;; change would lose what comes after the damage. QuickTime ends some with
    ;; four zeros.
    (define (check-children src b)
      (when b
        (let ((bs (children src b)))
          (when
              (>= (- (box-end b)
                     (if (null? bs) (box-body b) (box-end (last bs))))
                  (if (null? bs) 13 8))
            (error "the M4A file is damaged")))))

    (define (find-box bs type)
      (find (lambda (b) (string=? (box-type b) type)) bs))

    ;; the box at the end of path, a list of types, below b; or #f
    (define (box-at src b path)
      (cond ((not b) #f)
            ((null? path) b)
            (else (box-at src
                          (find-box (children src b) (car path))
                          (cdr path)))))

    (define (moov src) (find-box (boxes src 0 (source-size src)) "moov"))

    ;; the items of the tags as bytevectors, each a whole box
    (define (mp4-items src)
      (let ((ilst (box-at src (moov src) '("udta" "meta" "ilst"))))
        (if ilst
            (map (lambda (b)
                   (read-at src (box-start b) (- (box-end b) (box-start b))))
                 (children src ilst))
            '())))

    (define (item-type item) (latin1->string (bytevector-copy item 4 8)))

    ;; -> ((type . contents) ...) of the data boxes of an item; the type is
    ;; 1 for UTF-8, 13 JPEG, 14 PNG, 21 a number, 0 fixed by the item
    (define (item-data item)
      (let ((src (bytevector-source item)))
        (filter-map (lambda (b)
                      (and (string=? (box-type b) "data")
                           (>= (- (box-end b) (box-body b)) 8)
                           (cons (u24be item (+ (box-body b) 1))
                                 (bytevector-copy item
                                                  (+ (box-body b) 8)
                                                  (box-end b)))))
                    (boxes src 8 (bytevector-length item)))))

    (define (item-name item)
      (let* ((src (bytevector-source item))
             (b (find-box (boxes src 8 (bytevector-length item)) "name")))
        (if (and b (>= (- (box-end b) (box-body b)) 4))
            (bytevector->string/charset item
                                        'auto
                                        (+ (box-body b) 4)
                                        (box-end b))
            "")))

    (define (bytes->integer bv)
      (let loop ((i 0) (n 0))
        (if (= i (bytevector-length bv))
            n
            (loop (+ i 1) (+ (* 256 n) (u8 bv i))))))

    (define (item-field item)
      (let ((type (item-type item)))
        (cond ((string=? type "----")
               (let ((name (string-upcase (item-name item))))
                 (find (lambda (f)
                         (and (not (field-mp4 f))
                              (string=? (field-vorbis f) name)))
                       fields)))
              ((string=? type "gnre") (assq 'genre fields))
              (else (find (lambda (f) (equal? (field-mp4 f) type)) fields)))))

    (define (item-tags item)
      (let ((type (item-type item))
            (f (item-field item))
            (data (map cdr (item-data item))))
        (define (text bv) (bytevector->string/charset bv 'auto))
        (cond ((null? data) '())
              ((string=? type "gnre")
               (tag 'genre (genre-name (- (bytes->integer (car data)) 1))))
              ((member type '("trkn" "disk"))
               (let ((bv (car data))
                     (key (field-key f)))
                 (if (< (bytevector-length bv) 6)
                     '()
                     (append (tag key (nonzero (u16be bv 2)))
                             (tag (total-key key) (nonzero (u16be bv 4)))))))
              ((and f (field-mp4 f) (eq? (field-kind f) 'number))
               (tag (field-key f) (nonzero (bytes->integer (car data)))))
              ((and f (field-mp4 f) (eq? (field-kind f) 'flag))
               (tag (field-key f) (> (bytes->integer (car data)) 0)))
              (f (append-map (lambda (bv) (text->tags f (text bv))) data))
              ((string=? type "----")
               (append-map (lambda (d)
                             ;; not the free-form items with bytes
                             (if (= (car d) 1)
                                 (tag (item-name item) (text (cdr d)))
                                 '()))
                           (item-data item)))
              (else '()))))

    (define (mp4-tags src)
      (order-tags (append-map (lambda (item)
                                (guard (e (else '())) (item-tags item)))
                              (mp4-items src))))

    (define (mp4-pictures src)
      (append-map (lambda (item)
                    (if (string=? (item-type item) "covr")
                        (map (lambda (d)
                               (%make-picture
                                'front-cover
                                (or (image-mime-type (cdr d))
                                    "application/octet-stream")
                                ""
                                (cdr d)))
                             (item-data item))
                        '()))
                  (mp4-items src)))

    ;; the first sound track, or #f
    (define (sound-track src)
      (let ((m (moov src)))
        (and m
             (find (lambda (b)
                     (and (string=? (box-type b) "trak")
                          (let ((h (box-at src b '("mdia" "hdlr"))))
                            (and h
                                 (bytes-at? (read-at src (box-body h) 12)
                                            8
                                            "soun")))))
                   (children src m)))))

    (define (mp4-properties src)
      (let* ((track (sound-track src))
             (mdhd (box-at src track '("mdia" "mdhd")))
             (stsd (box-at src track '("mdia" "minf" "stbl" "stsd"))))
        (if (not (and mdhd stsd))
            '((format . mp4))
            (let* ((h (read-at src (box-body mdhd) 32))
                   (long? (= (u8 h 0) 1))
                   (scale (u32be h (if long? 20 12)))
                   (length (if long? (u64be h 24) (u32be h 16)))
                   (entry (read-at src (+ (box-body stsd) 8) 36))
                   (codec (latin1->string (bytevector-copy entry 4 8)))
                   (rate (u16be entry 32)))
              (properties (cond ((string=? codec "mp4a") 'aac)
                                ((string=? codec "alac") 'alac)
                                (else 'mp4))
                          (and (> scale 0) (/ length scale))
                          ;; rates above 65535 do not fit
                          (if (= rate 0) scale rate)
                          (u16be entry 24)
                          (fold (lambda (b n)
                                  (if (string=? (box-type b) "mdat")
                                      (+ n (- (box-end b) (box-body b)))
                                      n))
                                0
                                (boxes src 0 (source-size src))))))))

    (define (make-box-bytes type . parts)
      (let ((body (bytes-concatenate parts)))
        (bytevector-append (integer->bytes (+ 8 (bytevector-length body)) 4)
                           (string->latin1 type)
                           body)))

    (define (data-box type bv)
      (make-box-bytes "data"
                      (integer->bytes type 4)
                      (make-bytevector 4 0)
                      bv))

    ;; the items for key (a main key) in tags
    (define (new-items key tags)
      (let* ((f (and (symbol? key) (assq key fields)))
             (type (and f (field-mp4 f)))
             (values (audio-tag-values tags key))
             (total (total-key key)))
        (define (texts)
          (map (lambda (v) (data-box 1 (string->utf8 (value->text v))))
               values))
        (cond (total (let ((n (audio-tag-ref tags key 0))
                           (t (audio-tag-ref tags total 0)))
                       (if (and (= n 0) (= t 0))
                           '()
                           (list (make-box-bytes
                                  type
                                  (data-box
                                   0
                                   (bytevector-append
                                    (integer->bytes n 4)
                                    (integer->bytes t 2)
                                    (if (eq? key 'track)
                                        (bytevector 0 0)
                                        (bytevector)))))))))
              ((null? values) '())
              ((not type)
               (list (apply make-box-bytes "----"
                            (make-box-bytes "mean"
                                            (make-bytevector 4 0)
                                            (string->utf8 "com.apple.iTunes"))
                            (make-box-bytes
                             "name"
                             (make-bytevector 4 0)
                             (string->utf8 (if f (field-vorbis f) key)))
                            (texts))))
              ((eq? (field-kind f) 'number)
               (list (make-box-bytes type
                                     (data-box
                                      21
                                      (integer->bytes (car values) 2)))))
              ((eq? (field-kind f) 'flag)
               (list (make-box-bytes type (data-box 21 (bytevector 1)))))
              (else (list (apply make-box-bytes type (texts)))))))

    (define (picture-item pictures)
      (apply make-box-bytes "covr"
             (map (lambda (p)
                    (let ((mime (picture-mime-type p)))
                      (data-box (cond ((string=? mime "image/jpeg") 13)
                                      ((string=? mime "image/png") 14)
                                      (else
                                       (error
                                        "an M4A file can only have JPEG and PNG pictures"
                                        mime)))
                                (picture-data p))))
                  pictures)))

    (define (update-items items tags changes)
      (let ((keys (changed-keys changes))
            (pictures (assq 'pictures changes)))
        (append (remove (lambda (item)
                          (let ((type (item-type item))
                                (f (item-field item)))
                            (or (and pictures (string=? type "covr"))
                                (any (lambda (key)
                                       (if
                                        (string? key)
                                        (and
                                         (string=? type "----")
                                         (string-ci=? (item-name item) key))
                                        (and f (eq? (field-key f) key))))
                                     keys))))
                        items)
                (append-map (lambda (key) (new-items key tags)) keys)
                (if (and pictures (pair? (cdr pictures)))
                    (list (picture-item (cdr pictures)))
                    '()))))

    ;; what a player needs to know what meta contains
    (define tag-handler
      (bytevector-append (make-bytevector 8 0)
                         (string->utf8 "mdirappl")
                         (make-bytevector 9 0)))

    (define (update-mp4 bv changes)
      (let* ((src (bytevector-source bv))
             (top (boxes src 0 (source-size src)))
             (old (or (find-box top "moov")
                      (error "the M4A file is damaged")))
             (udta (box-at src old '("udta")))
             (meta (box-at src old '("udta" "meta")))
             (tags (merge-tags (mp4-tags src) changes))
             (items (update-items (mp4-items src) tags changes))
             (old-size (- (box-end old) (box-start old))))
        (define (copy b) (bytevector-copy bv (box-start b) (box-end b)))
        ;; the boxes in b, without those of types
        (define (others b . types)
          (if b
              (map copy
                   (remove (lambda (c) (member (box-type c) types))
                           (children src b)))
              '()))
        ;; free: the size of a box for later changes, or 0
        (define (new-moov free)
          (apply make-box-bytes "moov"
                 (append (others old "udta")
                         (list (apply make-box-bytes "udta"
                                      (append
                                       (others udta "meta")
                                       (list
                                        (apply
                                         make-box-bytes
                                         "meta"
                                         (make-bytevector 4 0)
                                         (append
                                          (if
                                           (and meta
                                                (box-at src meta '("hdlr")))
                                           '()
                                           (list
                                            (make-box-bytes "hdlr"
                                                            tag-handler)))
                                          (others meta "ilst" "free")
                                          (list
                                           (apply make-box-bytes "ilst"
                                                  items))
                                          (if
                                           (= free 0)
                                           '()
                                           (list
                                            (make-box-bytes
                                             "free"
                                             (make-bytevector (- free 8)
                                                              0)))))))))))))
        (when (find-box top "moof")
          (error "tags can be read, but not changed, in a fragmented file"))
        (for-each (lambda (b) (check-children src b))
                  (list old udta meta (box-at src meta '("ilst"))))
        (unless (= (box-end (last top)) (bytevector-length bv))
          (error "the M4A file is damaged"))
        ;; If the size stays the same, so do the positions of the sound.
        (let* ((size (bytevector-length (new-moov 0)))
               (room (- old-size size))
               (new (new-moov (cond ((= room 0) 0)
                                    ((>= room 8) room)
                                    (else 1024))))
               (shift (- (bytevector-length new) old-size)))
          (unless (= shift 0) (move-chunks! new (box-start old) shift))
          (bytevector-append (bytevector-copy bv 0 (box-start old))
                             new
                             (bytevector-copy bv (box-end old))))))

    ;; Adds shift to the positions of the sound (and pictures) in the file that
    ;; are after start, in all tracks of new, a moov box.
    (define (move-chunks! new start shift)
      (let ((src (bytevector-source new)))
        (for-each (lambda (trak)
                    (let
                        ((stbl (and (string=? (box-type trak) "trak")
                                    (box-at src trak
                                            '("mdia" "minf" "stbl")))))
                      (when stbl
                        (for-each (lambda (b)
                                    (let
                                        ((size
                                          (cond
                                           ((string=? (box-type b) "stco") 4)
                                           ((string=? (box-type b) "co64") 8)
                                           (else #f)))
                                         (first (+ (box-body b) 8)))
                                      (when size
                                        (do ((i 0 (+ i 1)))
                                            ((=
                                              i
                                              (u32be new (+ (box-body b) 4))))
                                          (let*
                                              ((at (+ first (* i size)))
                                               (pos
                                                (if (= size 4)
                                                    (u32be new at)
                                                    (u64be new at)))
                                               (pos
                                                (if (> pos start)
                                                    (+ pos shift)
                                                    pos)))
                                            (when (>= pos (expt 256 size))
                                              (error
                                               "the M4A file gets too large"))
                                            (bytevector-copy!
                                             new
                                             at
                                             (integer->bytes pos size)))))))
                                  (children src stbl)))))
                  (children src
                            (car (boxes src 0 (bytevector-length new)))))))

    ;; --- all formats --------------------------------------------------------------------

    (define (audio-format src)
      (let ((head (read-at src 0 12)))
        (cond ((flac-start src) 'flac)
              ((bytes-at? head 0 "OggS") 'ogg)
              ((bytes-at? head 4 "ftyp") 'mp4)
              ((or (bytes-at? head 0 "ID3") (first-mpeg-frame src 0)) 'mp3)
              (else (error "not an audio file with a known format")))))

    (define (read-audio-tags audio)
      "Syntax: (read-audio-tags audio)
Library: (audio tags)
Description: The tags of audio, a file name or a bytevector with the contents
  of an MP3, FLAC, M4A, Ogg Vorbis or Opus file: an association list with the
  same keys for all formats, such as title, artist, album, album-artist,
  genre, date, track and comment. Numbers (track, track-total, disc,
  disc-total, bpm) are exact integers, compilation is #t, all others are
  strings. A key with several values is there several times. Tags without a
  common name have their own as a string. Only the needed parts of a file are
  read. Raises an error if audio has another format.
Example:
  (read-audio-tags \"song.mp3\")
    => ((title . \"Halo\") (artist . \"Ada\") (track . 3) (track-total . 12)
        (\"MusicBrainz Album Id\" . \"3a1f...\"))"
      (call-with-source audio
        (lambda (src)
          (case (audio-format src)
            ((mp3) (mp3-tags src))
            ((flac) (flac-tags src))
            ((ogg) (comments-tags (ogg-comments src)))
            (else (mp4-tags src))))))

    (define (read-audio-pictures audio)
      "Syntax: (read-audio-pictures audio)
Library: (audio tags)
Description: The pictures in audio (a file name or bytevector, as for
  read-audio-tags), such as the cover: a list of records with picture-type (a
  symbol, for example front-cover), picture-mime-type, picture-description
  and picture-data, a bytevector.
Example:
  (map picture-type (read-audio-pictures \"song.mp3\")) => (front-cover)"
      (call-with-source audio
        (lambda (src)
          (case (audio-format src)
            ((mp3) (let ((t (read-id3 src))) (if t (id3-pictures t) '())))
            ((flac) (flac-pictures src))
            ((ogg) (ogg-pictures src))
            (else (mp4-pictures src))))))

    (define (read-audio-properties audio)
      "Syntax: (read-audio-properties audio)
Library: (audio tags)
Description: What the sound of audio (a file name or bytevector, as for
  read-audio-tags) is like: an association list with format (mp3, flac, aac,
  alac, vorbis, opus or mp4), duration in seconds, the average bitrate in
  bits per second, sample-rate and channels. The duration of an MP3 with a
  variable bitrate is only right if its first frame states the length, as
  almost all encoders do.
Example:
  (read-audio-properties \"song.mp3\")
    => ((format . mp3) (duration . 215.4) (bitrate . 192000)
        (sample-rate . 44100) (channels . 2))"
      (call-with-source audio
        (lambda (src)
          (case (audio-format src)
            ((mp3) (mp3-properties src))
            ((flac) (flac-properties src))
            ((ogg) (ogg-properties src))
            (else (mp4-properties src))))))

    (define (update-audio-tags audio changes)
      "Syntax: (update-audio-tags audio changes)
Library: (audio tags)
Description: A new audio file with other tags. audio is a bytevector with an
  MP3, FLAC or M4A. changes is an association list with only the tags to
  change, in the form of read-audio-tags; a list of values gives a tag
  several, #f removes it. A string as the key is a name of your own. The key
  pictures has a list of pictures (see make-picture), or #f for none.
  Everything else in the file stays as it is. An MP3 keeps its version of
  ID3 (2.2 becomes 2.3), a new tag is ID3v2.4, and an ID3v1 tag is adapted if
  there is one. Raises an error for an unknown key, an unsuitable value, and
  for Ogg files.
Example:
  (update-audio-tags mp3 '((title . \"Halo\") (genre \"Jazz\" \"Live\")
                           (comment . #f)))"
      (let ((format (audio-format (bytevector-source audio)))
            (changes (check-changes changes)))
        (cond ((eq? format 'ogg)
               (error "tags can be read, but not changed, in this format"
                      format))
              ((null? changes) audio)
              ((eq? format 'mp3) (update-mp3 audio changes))
              ((eq? format 'flac) (update-flac audio changes))
              (else (update-mp4 audio changes)))))

    (define (read-file file)
      (let
          ((bv (call-with-port (open-binary-input-file file)
                 (lambda (port)
                   (read-bytevector (max 1 (file-size file)) port)))))
        (if (eof-object? bv) (bytevector) bv)))

    ;; Writes to a new file first, so that a crash never leaves half a file.
    (define (write-file file bv)
      (let ((new (string-append file ".new~"))
            (mode (and (file-exists? file) (file-mode file))))
        (call-with-port (open-binary-output-file new)
          (lambda (port) (write-bytevector bv port)))
        (when mode (set-file-mode! new mode))
        (move-file new file)))

    (define (update-audio-tags! file changes . out)
      "Syntax: (update-audio-tags! file changes [out-file])
Library: (audio tags)
Description: Changes the tags of the audio file as update-audio-tags does.
  With out-file, the result is written there and file stays as it is. The
  file is replaced in one step at the end, so an error leaves it unchanged.
Example:
  (update-audio-tags! \"song.mp3\" '((artist . \"Ada\") (track . 4)))"
      (let* ((old (read-file file))
             (new (update-audio-tags old changes))
             (to (if (pair? out) (car out) file)))
        (unless (and (equal? to file) (equal? old new))
          (write-file to new))))))
