(in-package :gtk-test)

(def-suite gtk-text-buffer :in gtk-suite)
(in-suite gtk-text-buffer)

(defvar *sample-text-1*
  "Weit hinten, hinter den Wortbergen, fern der Länder Vokalien und Konsonantien
leben die Blindtexte. Abgeschieden wohnen Sie in Buchstabenhausen an der Küste
des Semantik, eines großen Sprachozeans. Ein kleines Bächlein namens Duden
fließt durch ihren Ort und versorgt sie mit den nötigen Regelialien. Es ist ein
paradiesmatisches Land, in dem einem gebratene Satzteile in den Mund fliegen.
Nicht einmal von der allmächtigen Interpunktion werden die Blindtexte beherrscht
– ein geradezu unorthographisches Leben.

Eines Tages aber beschloss eine kleine Zeile Blindtext, ihr Name war Lorem
Ipsum, hinaus zu gehen in die weite Grammatik. Der große Oxmox riet ihr davon
ab, da es dort wimmele von bösen Kommata, wilden Fragezeichen und hinterhältigen
Semikola, doch das Blindtextchen ließ sich nicht beirren. Es packte seine sieben
Versalien, schob sich sein Initial in den Gürtel und machte sich auf den Weg.

Als es die ersten Hügel des Kursivgebirges erklommen hatte, warf es einen
letzten Blick zurück auf die Skyline seiner Heimatstadt Buchstabenhausen, die
Headline von Alphabetdorf und die Subline seiner eigenen Straße, der
Zeilengasse. Wehmütig lief ihm eine rhetorische Frage über die Wange, dann
setzte es seinen Weg fort.

Unterwegs traf es eine Copy. Die Copy warnte das Blindtextchen, da, wo sie
herkäme, wäre sie zigmal umgeschrieben worden und alles, was von ihrem Ursprung
noch übrig wäre, sei das Wort »und« und das Blindtextchen solle umkehren und
wieder in sein eigenes, sicheres Land zurückkehren.

Doch alles Gutzureden konnte es nicht überzeugen und so dauerte es nicht lange,
bis ihm ein paar heimtückische Werbetexter auflauerten, es mit Longe und Parole
betrunken machten und es dann in ihre Agentur schleppten, wo sie es für ihre
Projekte wieder und wieder missbrauchten. Und wenn es nicht umgeschrieben wurde,
dann benutzen Sie es immer noch.")

(defvar *sample-text-2*
  "Dies ist ein Typoblindtext.
An ihm kann man sehen, ob alle Buchstaben da sind und wie sie aussehen. Manchmal
benutzt man Worte wie Hamburgefonts, Rafgenduks oder Handgloves, um Schriften zu
testen. Manchmal Sätze, die alle Buchstaben des Alphabets enthalten – man nennt
diese Sätze »Pangramme«. Sehr bekannt ist dieser: The quick brown fox jumps over
the lazy dog. Oft werden in Typoblindtexte auch fremdsprachige Satzteile
eingebaut (AVAIL® and Wefox™ are testing aussi la Kerning), um die Wirkung in
anderen Sprachen zu testen. In Lateinisch sieht zum Beispiel fast jede Schrift
gut aus. Quod erat demonstrandum.

Seit 1975 fehlen in den meisten Testtexten die Zahlen, weswegen nach TypoGb.
204 § ab dem Jahr 2034 Zahlen in 86 der Texte zur Pflicht werden.
Nichteinhaltung wird mit bis zu 245 € oder 368 $ bestraft. Genauso wichtig in
sind mittlerweile auch Â ç c è ñ t ë , die in neueren Schriften aber fast immer
enthalten sind. Ein wichtiges, aber schwierig zu integrierendes Feld sind
OpenType-Funktionalitäten. Je nach Software und Voreinstellungen können
eingebaute Kapitälchen, Kerning oder Ligaturen (sehr pfi ffi g) nicht richtig
dargestellt werden.")

;;; --- Types and Values -------------------------------------------------------

;;;     GtkTextBufferTargetInfo

(test gtk-text-buffer-target-info
  ;; Check type
  (is (g:type-is-enum "GtkTextBufferTargetInfo"))
  ;; Check type initializer
  (is (eq (g:gtype "GtkTextBufferTargetInfo")
          (g:gtype (cffi:foreign-funcall "gtk_text_buffer_target_info_get_type" :size))))
  ;; Check registered name
  (is (eq 'gtk:text-buffer-target-info
          (glib:symbol-for-gtype "GtkTextBufferTargetInfo")))
  ;; Check names
  (is (equal '("GTK_TEXT_BUFFER_TARGET_INFO_BUFFER_CONTENTS"
               "GTK_TEXT_BUFFER_TARGET_INFO_RICH_TEXT"
               "GTK_TEXT_BUFFER_TARGET_INFO_TEXT")
             (glib-test:list-enum-item-names "GtkTextBufferTargetInfo")))
  ;; Check values
  (is (equal '(-1 -2 -3)
             (glib-test:list-enum-item-values "GtkTextBufferTargetInfo")))
  ;; Check nick names
  (is (equal '("buffer-contents" "rich-text" "text")
             (glib-test:list-enum-item-nicks "GtkTextBufferTargetInfo")))
  ;; Check enum definition
  (is (equal '(GOBJECT:DEFINE-GENUM "GtkTextBufferTargetInfo"
                                    GTK:TEXT-BUFFER-TARGET-INFO
                                    (:EXPORT T
                                     :TYPE-INITIALIZER
                                     "gtk_text_buffer_target_info_get_type")
                                    (:BUFFER-CONTENTS -1)
                                    (:RICH-TEXT -2)
                                    (:TEXT -3))
             (gobject:get-gtype-definition "GtkTextBufferTargetInfo"))))

;;;     GtkTextBuffer

(test gtk-text-buffer-class
  ;; Check type
  (is (g:type-is-object "GtkTextBuffer"))
  ;; Check registered name
  (is (eq 'gtk:text-buffer
          (glib:symbol-for-gtype "GtkTextBuffer")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkTextBuffer")
          (g:gtype (cffi:foreign-funcall "gtk_text_buffer_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject") (g:type-parent "GtkTextBuffer")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkTextBuffer")))
  ;; Check interfaces
  (is (equal '()
             (glib-test:list-interfaces "GtkTextBuffer")))
  ;; Check class properties
  (is (equal '("copy-target-list" "cursor-position" "has-selection"
               "paste-target-list" "tag-table" "text")
             (glib-test:list-properties "GtkTextBuffer")))
  ;; Check signals
  (is (equal '("apply-tag" "begin-user-action" "changed" "delete-range"
               "end-user-action" "insert-child-anchor" "insert-pixbuf"
               "insert-text" "mark-deleted" "mark-set" "modified-changed"
               "paste-done" "remove-tag")
             (glib-test:list-signals "GtkTextBuffer")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkTextBuffer" GTK:TEXT-BUFFER
                      (:SUPERCLASS G:OBJECT
                       :EXPORT T
                       :INTERFACES NIL
                       :TYPE-INITIALIZER "gtk_text_buffer_get_type")
                      ((COPY-TARGET-LIST TEXT-BUFFER-COPY-TARGET-LIST
                        "copy-target-list" "GtkTargetList" T NIL)
                       (CURSOR-POSITION TEXT-BUFFER-CURSOR-POSITION
                        "cursor-position" "gint" T NIL)
                       (HAS-SELECTION TEXT-BUFFER-HAS-SELECTION
                        "has-selection" "gboolean" T NIL)
                       (PASTE-TARGET-LIST TEXT-BUFFER-PASTE-TARGET-LIST
                        "paste-target-list" "GtkTargetList" T NIL)
                       (TAG-TABLE TEXT-BUFFER-TAG-TABLE
                        "tag-table" "GtkTextTagTable" T NIL)
                       (TEXT TEXT-BUFFER-TEXT "text" "gchararray" T T)))
             (gobject:get-gtype-definition "GtkTextBuffer"))))

;;; --- Properties -------------------------------------------------------------

;;;     copy-target-list
;;;     cursor-position
;;;     has-selection
;;;     paste-target-list
;;;     tag-table
;;;     text

(test gtk-text-buffer-properties
  (glib-test:with-check-memory (buffer :strong 1)
    (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
    (is (typep (gtk:text-buffer-copy-target-list buffer) 'gtk:target-list))
    (is (= 0 (gtk:text-buffer-cursor-position buffer)))
    (is-false (gtk:text-buffer-has-selection buffer))
    (is (typep (gtk:text-buffer-paste-target-list buffer) 'gtk:target-list))
    (is (typep (gtk:text-buffer-tag-table buffer) 'gtk:text-tag-table))
    (is (string= "" (gtk:text-buffer-text buffer)))))

;;; --- Functions --------------------------------------------------------------

;;;   gtk_text_buffer_new

(test gtk-text-buffer-new.1
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))))

(test gtk-text-buffer-new.2
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new nil)) 'gtk:text-buffer))))

(test gtk-text-buffer-new.3
  (glib-test:with-check-memory (buffer (table :ref 3) :strong 1)
    (is (typep (setf table (gtk:text-tag-table-new)) 'gtk:text-tag-table))
    (is (typep (setf buffer (gtk:text-buffer-new table)) 'gtk:text-buffer))
    (is (eq table (gtk:text-buffer-tag-table (gtk:text-buffer-new table))))))

;;;   gtk_text_buffer_get_line_count

(test gtk-text-buffer-line-count.1
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (stringp (setf (gtk:text-buffer-text buffer) *sample-text-1*)))
    (is (= 30 (gtk:text-buffer-line-count buffer)))))

(test gtk-text-buffer-line-count.2
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (stringp (setf (gtk:text-buffer-text buffer) *sample-text-2*)))
    (is (= 18 (gtk:text-buffer-line-count buffer)))))

;;;   gtk_text_buffer_get_char_count

#-windows
(test gtk-text-buffer-char-count.1
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (stringp (setf (gtk:text-buffer-text buffer) *sample-text-1*)))
    (is (= 1866 (gtk:text-buffer-char-count buffer)))))

#-windows
(test gtk-text-buffer-char-count.2
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (stringp (setf (gtk:text-buffer-text buffer) *sample-text-2*)))
    (is (= 1160 (gtk:text-buffer-char-count buffer)))))

;;;     gtk_text_buffer_insert
;;;     gtk_text_buffer_insert_at_cursor
;;;     gtk_text_buffer_insert_interactive
;;;     gtk_text_buffer_insert_interactive_at_cursor

(test gtk-text-buffer-insert.1
  (glib-test:with-check-memory (buffer)
    (let (iter)
      (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
      (is (typep (setf iter (gtk:text-buffer-start-iter buffer)) 'gtk:text-iter))
      (is-true (gtk:text-buffer-insert buffer "text1"))
      (is (string= "text1" (gtk:text-buffer-text buffer)))
      (is (= 5 (gtk:text-buffer-cursor-position buffer)))

      (is-true (setf iter (gtk:text-buffer-end-iter buffer)))
      (is-true (gtk:text-buffer-insert buffer "text2" :position iter))
      (is (string= "text1text2" (gtk:text-buffer-text buffer)))
      (is (= 10 (gtk:text-buffer-cursor-position buffer)))

      (is-true (gtk:text-buffer-insert buffer "text3" :interactive t))
      (is (string= "text1text2text3" (gtk:text-buffer-text buffer)))
      (is (= 15 (gtk:text-buffer-cursor-position buffer)))

      (is-true (setf iter (gtk:text-buffer-end-iter buffer)))
      (is-true (gtk:text-buffer-insert buffer "text4" :position iter :interactive t))
      (is (string= "text1text2text3text4" (gtk:text-buffer-text buffer)))
      (is (= 20 (gtk:text-buffer-cursor-position buffer))))))

(test gtk-text-buffer-insert.2
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
    (is-true (gtk:text-buffer-insert buffer "text"))
    (is (string= "text" (gtk:text-buffer-text buffer)))
    (is (= 4 (gtk:text-buffer-cursor-position buffer)))

    (is-true (gtk:text-buffer-insert buffer "text"))
    (is (string= "texttext" (gtk:text-buffer-text buffer)))
    (is (= 8 (gtk:text-buffer-cursor-position buffer)))))

(test gtk-text-buffer-insert.3
  (glib-test:with-check-memory (buffer)
    (let (iter)
      (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
      (is (typep (setf iter (gtk:text-buffer-start-iter buffer)) 'gtk:text-iter))
      (is-true (gtk:text-buffer-insert buffer "text" :position iter :interactive t))
      (is (string= "text" (gtk:text-buffer-text buffer)))
      (is (= 4 (gtk:text-buffer-cursor-position buffer)))

      (is-true (gtk:text-buffer-insert buffer "text" :position iter :interactive t))
      (is (string= "texttext" (gtk:text-buffer-text buffer)))
      (is (= 8 (gtk:text-buffer-cursor-position buffer)))

      (is-false (gtk:text-buffer-insert buffer "text" :position iter
                                                      :interactive t
                                                      :editable nil))
      (is (string= "texttext" (gtk:text-buffer-text buffer)))
      (is (= 8 (gtk:text-buffer-cursor-position buffer))))))

(test gtk-text-buffer-insert.4
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
    (is-true (gtk:text-buffer-insert buffer "text" :interactive t))
    (is (string= "text" (gtk:text-buffer-text buffer)))
    (is (= 4 (gtk:text-buffer-cursor-position buffer)))

    (is-true (gtk:text-buffer-insert buffer "text" :interactive t))
    (is (string= "texttext" (gtk:text-buffer-text buffer)))
    (is (= 8 (gtk:text-buffer-cursor-position buffer)))

    (is-false (gtk:text-buffer-insert buffer "text" :interactive t
                                                    :editable nil))
    (is (string= "texttext" (gtk:text-buffer-text buffer)))
    (is (= 8 (gtk:text-buffer-cursor-position buffer)))))

;;;     gtk_text_buffer_insert_range
;;;     gtk_text_buffer_insert_range_interactive

;;;     gtk_text_buffer_insert_with_tags
;;;     gtk_text_buffer_insert_with_tags_by_name

(test gtk-text-buffer-insert-with-tags.1
  (glib-test:with-check-memory (buffer :strong 1)
    (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
    (let ((iter (gtk:text-buffer-start-iter buffer))
          (bold (make-instance 'gtk:text-tag
                               :name "bold"
                               :weight 700))
          (underline (make-instance 'gtk:text-tag
                                    :name "underline"
                                    :underline :single)))
      (is-true (gtk:text-tag-table-add (gtk:text-buffer-tag-table buffer) bold))
      (is-true (gtk:text-tag-table-add (gtk:text-buffer-tag-table buffer) underline))

      (is-true (gtk:text-buffer-insert-with-tags buffer iter "text1"))
      (is (string= "text1" (gtk:text-buffer-text buffer)))
      (is (= 5 (gtk:text-buffer-cursor-position buffer)))

      (is-true (setf iter (gtk:text-buffer-end-iter buffer)))
      (is-true (gtk:text-buffer-insert-with-tags buffer iter "text2" bold))
      (is (string= "text1text2" (gtk:text-buffer-text buffer)))
      (is (= 10 (gtk:text-buffer-cursor-position buffer)))

      (is-true (gtk:text-buffer-insert-with-tags buffer iter "text3" bold underline))
      (is (string= "text1text2text3" (gtk:text-buffer-text buffer)))
      (is (= 15 (gtk:text-buffer-cursor-position buffer)))
      ;; Remove tags from tag table
      (let ((table (gtk:text-buffer-tag-table buffer)))
        (is-false (gtk:text-tag-table-remove table bold))
        (is-false (gtk:text-tag-table-remove table underline))))))

(test gtk-text-buffer-insert-with-tags.2
  (glib-test:with-check-memory (buffer :strong 1)
    (is (typep (setf buffer (make-instance 'gtk:text-buffer)) 'gtk:text-buffer))
    (let ((iter (gtk:text-buffer-start-iter buffer))
          (bold (make-instance 'gtk:text-tag
                               :name "bold"
                               :weight 700))
          (underline (make-instance 'gtk:text-tag
                                    :name "underline"
                                    :underline :single)))
      (is-true (gtk:text-tag-table-add (gtk:text-buffer-tag-table buffer) bold))
      (is-true (gtk:text-tag-table-add (gtk:text-buffer-tag-table buffer) underline))

      (is-true (gtk:text-buffer-insert-with-tags buffer iter "text1"))
      (is (string= "text1" (gtk:text-buffer-text buffer)))
      (is (= 5 (gtk:text-buffer-cursor-position buffer)))

      (is-true (setf iter (gtk:text-buffer-end-iter buffer)))
      (is-true (gtk:text-buffer-insert-with-tags buffer iter "text2" "bold"))
      (is (string= "text1text2" (gtk:text-buffer-text buffer)))
      (is (= 10 (gtk:text-buffer-cursor-position buffer)))

      (is-true (gtk:text-buffer-insert-with-tags buffer
                                                 iter "text3" "bold" "underline"))
      (is (string= "text1text2text3" (gtk:text-buffer-text buffer)))
      (is (= 15 (gtk:text-buffer-cursor-position buffer)))
      ;; Remove tags from tag table
      (let ((table (gtk:text-buffer-tag-table buffer)))
        (is-false (gtk:text-tag-table-remove table bold))
        (is-false (gtk:text-tag-table-remove table underline))))))

;;;     gtk_text_buffer_delete
;;;     gtk_text_buffer_delete_interactive
;;;     gtk_text_buffer_backspace

;;;   gtk_text_buffer_set_text

(test gtk-text-buffer-text.1
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (string= *sample-text-1*
                 (setf (gtk:text-buffer-text buffer) *sample-text-1*)))
    (is (string= *sample-text-1* (gtk:text-buffer-text buffer)))))

(test gtk-text-buffer-text.2
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (string= *sample-text-2*
                 (setf (gtk:text-buffer-text buffer) *sample-text-2*)))
    (is (string= *sample-text-2* (gtk:text-buffer-text buffer)))))

;;;     gtk_text_buffer_get_text
;;;     gtk_text_buffer_get_slice
;;;     gtk_text_buffer_insert_pixbuf
;;;     gtk_text_buffer_insert_child_anchor
;;;     gtk_text_buffer_create_child_anchor
;;;     gtk_text_buffer_create_mark
;;;     gtk_text_buffer_move_mark
;;;     gtk_text_buffer_move_mark_by_name
;;;     gtk_text_buffer_add_mark

;;;     gtk_text_buffer_delete_mark
;;;     gtk_text_buffer_delete_mark_by_name

(test gtk-text-buffer-delete-mark
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer (gtk:text-buffer-new)) 'gtk:text-buffer))
    (is (stringp (setf (gtk:text-buffer-text buffer) *sample-text-1*)))
    (let ((iter (gtk:text-buffer-start-iter buffer))
          (mark (gtk:text-mark-new "mark" t)))
      (is-false (gtk:text-buffer-add-mark buffer mark iter))
      (is-false (gtk:text-mark-deleted mark))
      (is-false (gtk:text-buffer-delete-mark buffer mark))
      (is-true (gtk:text-mark-deleted mark))

      (is-false (gtk:text-buffer-add-mark buffer mark iter))
      (is-false (gtk:text-mark-deleted mark))
      (is-false (gtk:text-buffer-delete-mark buffer "mark"))
      (is-true (gtk:text-mark-deleted mark)))))

;;;     gtk_text_buffer_get_mark
;;;     gtk_text_buffer_get_insert
;;;     gtk_text_buffer_get_selection_bound
;;;     gtk_text_buffer_get_has_selection
;;;     gtk_text_buffer_place_cursor
;;;     gtk_text_buffer_select_range
;;;     gtk_text_buffer_apply_tag
;;;     gtk_text_buffer_remove_tag
;;;     gtk_text_buffer_apply_tag_by_name
;;;     gtk_text_buffer_remove_tag_by_name
;;;     gtk_text_buffer_remove_all_tags

;;;     gtk_text_buffer_create_tag

(test gtk-text-buffer-create-tag
  (glib-test:with-check-memory (buffer tag1 tag2 :strong 1)
    (is (typep (setf buffer
                     (make-instance 'gtk:text-buffer :text "Some sample text."))
               'gtk:text-buffer))
    (is (typep (setf tag1
                     (gtk:text-buffer-create-tag buffer "bold" :weight 400))
               'gtk:text-tag))
    (is (typep (setf tag2
                     (gtk:text-buffer-create-tag buffer "font-italic"
                                                        :font "fixed"
                                                        :style :italic))
               'gtk:text-tag))
    ;; Remove tags from tag table
    (let ((table (gtk:text-buffer-tag-table buffer)))
      (is-false (gtk:text-tag-table-remove table tag1))
      (is-false (gtk:text-tag-table-remove table tag2)))))


;;;     gtk_text_buffer_get_iter_at_line_offset
;;;     gtk_text_buffer_get_iter_at_offset
;;;     gtk_text_buffer_get_iter_at_line
;;;     gtk_text_buffer_get_iter_at_line_index
;;;     gtk_text_buffer_get_iter_at_mark
;;;     gtk_text_buffer_get_iter_at_child_anchor
;;;     gtk_text_buffer_get_start_iter
;;;     gtk_text_buffer_get_end_iter
;;;     gtk_text_buffer_get_bounds

;;;     gtk_text_buffer_get_modified
;;;     gtk_text_buffer_set_modified

(test gtk-text-buffer-modified
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer
                     (make-instance 'gtk:text-buffer :text *sample-text-1*))
               'gtk:text-buffer))
    (is-true (gtk:text-buffer-modified buffer))
    (is-false (setf (gtk:text-buffer-modified buffer) nil))
    (is-false (gtk:text-buffer-modified buffer))
    ;; Modify the buffer
    (is-true (gtk:text-buffer-insert buffer "text"))
    (is-true (gtk:text-buffer-modified buffer))))

;;;     gtk_text_buffer_delete_selection
;;;     gtk_text_buffer_paste_clipboard
;;;     gtk_text_buffer_copy_clipboard
;;;     gtk_text_buffer_cut_clipboard
;;;     gtk_text_buffer_get_selection_bounds
;;;     gtk_text_buffer_begin_user_action
;;;     gtk_text_buffer_end_user_action
;;;     gtk_text_buffer_add_selection_clipboard
;;;     gtk_text_buffer_remove_selection_clipboard

;;;     GtkTextBufferTargetInfo

;;;     gtk_text_buffer_deserialize
;;;     gtk_text_buffer_deserialize_get_can_create_tags
;;;     gtk_text_buffer_deserialize_set_can_create_tags
;;;     gtk_text_buffer_get_copy_target_list
;;;     gtk_text_buffer_get_deserialize_formats
;;;     gtk_text_buffer_get_paste_target_list
;;;     gtk_text_buffer_get_serialize_formats
;;;     gtk_text_buffer_register_deserialize_format
;;;     gtk_text_buffer_register_deserialize_tagset
;;;     gtk_text_buffer_register_serialize_format
;;;     gtk_text_buffer_register_serialize_tagset
;;;     gtk_text_buffer_serialize
;;;     gtk_text_buffer_unregister_deserialize_format
;;;     gtk_text_buffer_unregister_serialize_format

;;; 2026-06-29
