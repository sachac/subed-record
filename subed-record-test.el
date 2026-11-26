(require 'ert)
(ert-deftest subed-record-compile-get-audio-info ()
  "Tests `subed-record-compile-get-audio-info'."
  (should
	 (equal
		(subed-record-compile-get-audio-info
		 '((:start-ms 0 :stop-ms 999 :text "Hello" :comment "#+AUDIO: test.opus")
			 (:start-ms 1000 :stop-ms 1999 :text "world")))
		'((:start-ms 0 :stop-ms 999 :text "Hello" :comment "" :audio-file
								 "test.opus")
			(:start-ms 1000 :stop-ms 1999 :text "world" :audio-file "test.opus"))))
	(should
	 (equal
		(subed-record-compile-get-audio-info
		 '((:start-ms 0 :stop-ms 999 :text "Hello" :comment "#+AUDIO: test.opus\n#+AV_OFFSET: -200")
			 (:start-ms 1000 :stop-ms 1999 :text "world")))
		'((:start-ms 0 :stop-ms 999 :text "Hello" :comment "" :audio-file
								 "test.opus" :av-offset -200)
			(:start-ms 1000 :stop-ms 1999 :text "world" :audio-file "test.opus")))))


(defmacro with-temp-vtt-buffer (&rest body)
  "Call `subed-vtt--init' in temporary buffer before running BODY."
  `(with-temp-buffer
     (subed-vtt-mode)
     (progn ,@body)))

(ert-deftest subed-record-compile-add-open-captions ()
	(let ((list
				 (subed-record-compile-add-open-captions
					'((:caption "Test"
											:comment "#+OPEN_CAPTIONS :align \"center center\""
											:start-ms 0
											:stop-ms 1000)
						(:caption "Test 2"
											:start-ms 1001
											:stop-ms 2000)))))
		(should (string=
						 (plist-get (plist-get (car list) :open-captions)
												:align)
						 "center center"))
		(should (string=
						 (plist-get (plist-get (elt list 1) :open-captions)
												:align)
						 "center center"))))

(ert-deftest subed-record-compile--format-tracks ()
 (should
	(equal
	 (alist-get 'open-captions
							(subed-record-compile--format-tracks
							 (subed-record-compile--process-selection
								'((nil 0 999 "Test" "#+OPEN_CAPTIONS :align \"center center\"")
									(nil 3000 3999 "Test 2")
									))
							 ))
	 '((:start-ms 0 :stop-ms 999 :text "Test" :align "center center")
		 (:start-ms 1000 :stop-ms 1999 :text "Test 2" :align "center center")))))


(ert-deftest subed-record--compile-selection-descriptions ()
	(should
	 (equal
		(:compile--selection-descriptions '((:start-ms 0 :stop-ms 100 :description "test")))
		'((:start-ms 0 :stop-ms 100 :text "test")))))

(ert-deftest subed-record-compile--format-tracks ()
 (should
	(equal (subed-record-compile--format-tracks '((:start-ms 0 :stop-ms 100 :description "test"))
																							'(video text audio))
				 '((video) (text (:start-ms 0 :stop-ms 100 :text "test")) (audio)))))

(ert-deftest subed-record-compile-get-base-selection ()
 (should
 (equal
	(with-temp-buffer
		(subed-vtt-mode)
		(insert "NOTE
#+OUTPUT: test.webm
[[file:/home/sacha/recordings/2023-12-16-09-45-42.svg]]
#+OPEN_CAPTIONS

00:00:26.200 --> 00:00:28.439
If I use keywords like \"start\" or \"stop\"

00:00:28.440 --> 00:00:31.479
along with things like \"topic\", \"reminder\", or \"summary\",

00:00:31.480 --> 00:00:34.439
then I can put those on separate lines automatically.

NOTE [[file:/home/sacha/recordings/2023-12-16-09-46-07.svg]]

00:00:34.440 --> 00:00:36.399
I use subed-align to get the timestamps,")
		(subed-record-compile-get-base-selection (point-min) (point-max)))
	'((:comment "#+OPEN_CAPTIONS" :caption
							"If I use keywords like \"start\" or \"stop\""
							:open-captions t :start-ms 26200 :stop-ms 28439
							:description "If I use keywords like \"start\" or \"stop\""
							:visual-file
							"/home/sacha/recordings/2023-12-16-09-45-42.svg"
							:audio-file nil :output "test.webm")
		(:comment nil :caption
							"along with things like \"topic\", \"reminder\", or \"summary\","
							:open-captions t :start-ms 28440 :stop-ms 31479
							:description
							"along with things like \"topic\", \"reminder\", or \"summary\","
							:audio-file nil :output "test.webm")
		(:comment nil :caption
							"then I can put those on separate lines automatically."
							:open-captions t :start-ms 31480 :stop-ms 34439
							:description
							"then I can put those on separate lines automatically."
							:audio-file nil :output "test.webm")
		(:comment "" :caption "I use subed-align to get the timestamps,"
							:open-captions t :start-ms 34440 :stop-ms 36399
							:description "I use subed-align to get the timestamps,"
							:visual-file
							"/home/sacha/recordings/2023-12-16-09-46-07.svg"
							:audio-file nil :output "test.webm")))))

(ert-deftest subed-record-compile-video-get-command ()
	(should
	 (equal
		(with-temp-buffer
			(subed-vtt-mode)
			(insert "NOTE
#+OUTPUT: test.webm
[[file:/home/sacha/recordings/2023-12-16-09-45-42.svg]]
#+OPEN_CAPTIONS

00:00:26.200 --> 00:00:28.439
If I use keywords like \"start\" or \"stop\"

00:00:28.440 --> 00:00:31.479
along with things like \"topic\", \"reminder\", or \"summary\",

00:00:31.480 --> 00:00:34.439
then I can put those on separate lines automatically.

NOTE [[file:/home/sacha/recordings/2023-12-16-09-46-07.svg]]

00:00:34.440 --> 00:00:36.399
I use subed-align to get the timestamps,")
			(subed-record-compile-video-get-command (point-min) (point-max) '(video audio text)))
		"ffmpeg \"-loop\" \"1\" \"-t\" \"8.237\" \"-i\" \"/home/sacha/recordings/2023-12-16-09-45-42.svg\" \"-loop\" \"1\" \"-t\" \"1.959\" \"-i\" \"/home/sacha/recordings/2023-12-16-09-46-07.svg\" \"-filter_complex\" \"[0:v]scale=1280:650:force_original_aspect_ratio=decrease,setsar=sar=1,pad=1280:720:(ow-iw)/2:70+(oh-70-ih)/2[r0];[1:v]scale=1280:650:force_original_aspect_ratio=decrease,setsar=sar=1,pad=1280:720:(ow-iw)/2:70+(oh-70-ih)/2[r1];[r0][r1]concat=n=2:v=1:a=0[v-video];[v-video]drawtext=fontcolor=white:x=5:y=5:fontsize=40:text=If I use keywords like \"start\" or \"stop\":enable='between(t,26.200,28.439)',drawtext=fontcolor=white:x=5:y=5:fontsize=40:text=along with things like \"topic\"\\, \"reminder\"\\, or \"summary\"\\,:enable='between(t,28.440,31.479)',drawtext=fontcolor=white:x=5:y=5:fontsize=40:text=then I can put those on separate lines automatically.:enable='between(t,31.480,34.439)',drawtext=fontcolor=white:x=5:y=5:fontsize=40:text=I use subed-align to get the timestamps\\,:enable='between(t,34.440,36.399)'[v]\" \"-map:v\" \"[v]\" \"-c:v\" \"vp8\" \"-vsync\" \"2\" \"-b:v\" \"800k\" \"-auto-alt-ref\" \"0\" \"-y\" \"test.webm\""))
	(should
	 (equal
		(with-temp-buffer
			(subed-vtt-mode)
			(insert "WEBVTT

NOTE
#+OPEN_CAPTIONS
#+OUTPUT: 2023-12-22-audio-workflow.webm
[[file:~/proj/2023-12-audio-workflow/frames/frame-004.svg.png]]

00:00:00.000 --> 00:00:02.359
Audio recording is handy for capturing thoughts

NOTE [[file:~/sync/Phone/screen-recording-audio-clipped.mp4]]

00:00:17.400 --> 00:00:19.919
I use a lapel mic to record on my phone.
")
			(subed-record-compile-video-get-command (point-min) (point-max) '(video audio text)))
		"ffmpeg \"-loop\" \"1\" \"-t\" \"2.359\" \"-i\" \"/home/sacha/proj/2023-12-audio-workflow/frames/frame-004.svg.png\" \"-i\" \"/home/sacha/sync/Phone/screen-recording-audio-clipped.mp4\" \"-filter_complex\" \"[0:v]scale=320:240:force_original_aspect_ratio=decrease,setsar=sar=1,pad=320:240:(ow-iw)/2:0+(oh-0-ih)/2[r0];[1:v]setpts=(PTS-STARTPTS)*0.359[r1];[r0][r1]concat=n=2:v=1:a=0[v]\" \"-map:v\" \"[v]\" \"-c:v\" \"vp8\" \"-vsync\" \"2\" \"-b:v\" \"800k\" \"-auto-alt-ref\" \"0\" \"-y\" \"output.webm\"")))

(ert-deftest subed-record-compile-get-base-selection ()
	(with-temp-buffer
		(subed-vtt-mode)
		(subed-append-subtitle-list '((nil 0 99 "Test" "#+OUTPUT: test.opus")
																	(nil 100 199 "Test2")
																	(nil 200 300 "Test3")))
		(subed-jump-to-subtitle-id-at-msecs 100)
		(should (looking-at "00:00:00\\.100"))
		(should
		 (equal
			(plist-get
			 (car (subed-record-compile-get-base-selection
						 (point)
						 (point-max)))
			 :output)
		 "test.opus"))))

(ert-deftest subed-record-replace-directive ()
  (should
   (equal
    (subed-record-replace-directive "#+REFERENCE" "foo.wav" nil)
    "#+REFERENCE: foo.wav"))
  (should
   (equal
    (subed-record-replace-directive "#+REFERENCE" "foo.wav" "#+SKIP")
    "#+SKIP\n#+REFERENCE: foo.wav"))
  (should
   (equal
    (subed-record-replace-directive "#+REFERENCE" "foo.wav" "#+REFERENCE: bar.wav")
    "#+REFERENCE: foo.wav"))
  (should
   (equal
    (subed-record-replace-directive "#+REFERENCE" "foo.wav" "#+SKIP\n#+REFERENCE: bar.wav\n#+TRIM: 0-1")
    "#+SKIP\n#+REFERENCE: foo.wav\n#+TRIM: 0-1"))
  (should
   (equal
    (subed-record-replace-directive "#+REFERENCE" nil "#+SKIP\n#+REFERENCE: bar.wav\n#+TRIM: 0-1")
    "#+SKIP\n#+TRIM: 0-1")))

(ert-deftest subed-record-compile-subset ()
	"We should be able to compile just a few subtitles."
	(let ((command (with-temp-vtt-buffer
									(insert
									 "WEBVTT

NOTE
#+OUTPUT: emacsconf-2026-ltx-talk--ltxtalk-accessible-presentations-with-oxbeamer--pedro-a-aranda-and-roger-schrch--intro.webm
[[file:/home/sacha/proj/emacsconf/2026/assets/in-between/ltx-talk.png]]
#+AUDIO: /home/sacha/proj/emacsconf/2026/assets/intros/intros-2026-11-04-100748.wav

00:00:00.440 --> 00:00:01.919
Next, we have \"ltx-talk:

00:00:01.920 --> 00:00:04.760
Accessible presentations with ox-beamer\",

NOTE
#+AUDIO: /home/sacha/proj/emacsconf/2026/assets/intros/intros-2026-11-20-105434.wav
#+REFERENCE: /home/sacha/proj/emacsconf/2026/assets/intros/reference-roger-schurch.mp4 00:00:02.100 --> 00:00:05

00:00:11.350 --> 00:00:15.600
A. by Pedro A. Aranda and Roger Schürch.

NOTE
#+REFERENCE: ~/proj/emacsconf/2026/assets/intros/reference-roger-schurch.mp4
#+AUDIO: /home/sacha/proj/emacsconf/2026/assets/intros/intros-2026-11-20-110103.wav

00:00:04.455 --> 00:00:08.685
B. by Pedro A. Aranda and Roger Schürch.
")
									(re-search-backward "^A\\.")
									(subed-record-compile-video-get-command (point) (point-max))
									)))
		(should (string-match "ltx-talk\\.png" command))
		(should (string-match "intro\\.webm" command))
		)
	)

(ert-deftest subed-record-get-last-property ()
  "Tests `subed-record-get-last-property'."
	(let ((context
				 '((:options "option-test1" :visual-file "visual-test")
					 (:output-file "out-test1")
					 (:options "option-test3" :visual-file "visual-test2"))))
		(should (equal (subed-record-get-last-property
										context :output-file)
									 "out-test1"))
		(should (equal (subed-record-get-last-property
										context :visual-file)
									 "visual-test2"))
		))

(ert-deftest subed-record-compile-set-first-property-from-context ()
  "Tests `subed-record-compile-set-first-property-from-context'."
	(let ((test
				 '((:start-ms 1000 :stop-ms 1999)))
				(context
				 '((:options "option-test1" :visual-file "visual-test")
					 (:output-file "out-test1")
					 (:options "option-test3" :visual-file "visual-test2")))
				(properties '((:redact "#\\+REDACT: \\(.+?\\) *\\(\n\\|$\\)")
											(:visual-file "\\[\\[\\(?:file:\\)?\\([^]]+?\\)\\].+\n?")
											(:visual-start "#\\+VISUAL_START: \\(.+?\\) *\\(\n\\|$\\)")
											(:visual-stop "#\\+VISUAL_START: \\(.+?\\) *\\(\n\\|$\\)")
											(:options "#\\+OPTIONS: \\(.+?\\) *\\(\n\\|$\\)"))))
		(subed-record-compile-set-first-property-from-context
		 test
		 properties
		 context)
		(should (string= (plist-get (car test) :visual-file) "visual-test2"))))
