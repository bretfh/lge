(defpackage #:lisp-graphics/studio/guide
  (:use #:cl)
  (:documentation "What to do on each page of Studio. The Help button and the manual both read it.")
  (:export #:guide #:guides #:find-guide #:guide-place #:guide-title #:guide-purpose #:guide-steps #:register-guide #:write-manual))
(in-package #:lisp-graphics/studio/guide)

(defclass guide ()
  ((place :initarg :place :reader guide-place) (title :initarg :title :reader guide-title) (purpose :initarg :purpose :reader guide-purpose) (steps :initarg :steps :reader guide-steps))
  (:documentation "How to use one page."))
(loop for (name text) in '((guide-place "The page or panel it is for.") (guide-title "Its name.") (guide-purpose "What the page is for, in a sentence.") (guide-steps "What to do, as (TASK TEXT)."))
      do (setf (documentation name 'function) text))
(defvar *guides* nil)
(defun guides () "Every guide, in the order of the manual." *guides*)
(defun find-guide (place) "The guide for PLACE, or NIL." (find place *guides* :key #'guide-place))
(defun register-guide (place title purpose &rest steps)
  "Say how to use the page called PLACE. STEPS are (TASK TEXT)."
  (let ((guide (make-instance 'guide :place place :title title :purpose purpose :steps steps)) (known (position place *guides* :key #'guide-place)))
    (if known (setf (nth known *guides*) guide) (setf *guides* (append *guides* (list guide))))
    place))

(register-guide :first "Your first project" "Make a window, change it, run it and give it to someone."
  '("Make a project" "On Projects, write a name such as harbor, look at the folder and press Window. Studio writes an ordinary ASDF system there.")
  '("Change the window" "The designer opens on it. Press the button on the canvas and change its Label on the right. The change is written in the Lisp source as you make it.")
  '("Make it do something" "With the button selected, press the one that starts with Open. It goes to the method that answers the button, and writes one if there is none.")
  '("Run it" "Press Run app. The window opens inside Studio. Change its source while it runs and it follows.")
  '("Keep a history" "On Changes, press Keep this project in Git, write a message and commit.")
  '("Give it to someone" "Press Export. When the build is ready, go to Release under Project, write a version and press Make release."))
(register-guide :projects "Projects" "Start something new, or open any system that ASDF can find."
  '("Find a tool" "Project holds files, assets, changes, checks and releases. Interface edits windows. Scene includes Walk, Takes, Drafts and Generators.")
  '("Make art and sound" "Art holds Drawings, Sprites, Tile stages and References. Audio has Patterns and Mixer. Open Assets for maps and scores.")
  '("Return to a tool" "Art, Audio and Code remember your last tool for the current project. The map and score shortcuts open a filtered asset list with a button to go back.")
  '("Write and tune" "Code holds Lisp, Game scripts, Parameters, Studio console and API search. Lisp edits a system. Game scripts control the 2D preview.")
  '("Start a project" "Write a name, choose a folder and press a kind. Every kind is an ordinary ASDF system.")
  '("Open a system" "Write part of its name in Find a system, or press Open and give the path of an .asd, a folder or a Lisp file. Opening never runs its code.")
  '("Go back to recent work" "Recent projects lists what you opened. Work that was not saved is offered again."))
(register-guide :interface "Interface" "Design a window by handling the real component."
  '("Add a control" "Press one under Add control, or drag it into the tree or onto the canvas.")
  '("Change a control" "Select it. Layout has its arguments and Style its look. An empty field removes what you set. A value that code computes is marked, and Studio asks before it replaces one.")
  '("See its source" "The header names the file and line for the selected control. Edit source opens the form in Lisp.")
  '("Select several" "Hold Shift and press more. Or use All beside and Same kind. A change then applies to all of them.")
  '("Resize and space" "Drag an edge or a corner. It stops at the edges and sizes of other controls, unless Ctrl is held. Drag the handle between two children to change the gap.")
  '("Use the keyboard" "Arrows reorder. Shift and arrows resize. Escape selects the container and Enter goes in. Ctrl+C, Ctrl+V and Delete work as usual.")
  '("Style a state" "In Style, choose Hover, Down or Focus before you change a value. Choose Class to change every control of that class."))
(register-guide :art-page "Drawings" "Draw a picture in layers that windows can use."
  '("Draw" "Choose a layer kind, then draw it on the canvas. Drag its handles to change it.")
  '("Use it" "Put a picture in a window and choose the drawing. Every use changes with it."))
(register-guide :lisp-page "Lisp" "Write the code of the system."
  '("Find your way" "Files are on the left. Go to a definition, list its uses, or rename it everywhere from the buttons over the text.")
  '("Debug an evaluation" "If the console pauses, read the condition, choose a restart or stop the evaluation. Select a frame with a source location to open it.")
  '("Compile a change" "Ctrl+S saves and compiles what changed into the running program.")
  '("Change what the system is" "Add, rename and remove files, and set dependencies and the entry point. Each change to the .asd is shown before it is saved."))
(register-guide :running-page "Running" "Use the program and see what it does."
  '("Find the source of a control" "Press Pick a control, then press one in the running window.")
  '("Fix an error" "A paused program shows its stack and variables. Open a frame, fix the code and choose a restart to go on.")
  '("Protect Studio from it" "Own process runs the program in a Lisp of its own. If that one crashes, Studio stays.")
  '("Find what is slow" "In Measure, press Measure, use the program and stop. The list names the methods the time went to. Press one to open it."))
(register-guide :scene "Scene" "Place things in a world and connect them."
  '("Choose a layout" "At 1180 pixels or wider, use F4 to switch between expanded and compact layouts. Focus hides both side panels. Panels restores them.")
  '("Find a node" "In the expanded layout, press Find a node and type a name. Links labels the selected node and its connections. Select a row under Event links to follow it.")
  '("Place something" "Select a parent in the hierarchy and press Add child. Drag in the view to move it.")
  '("Change something" "Its properties are on the right. A placed scene shows which values are its own and which come from the scene it places.")
  '("Pose a figure" "Select a figure and choose a clip. Drag a joint, or set its angles, to key it at that moment.")
  '("Reset an override" "On an instance, Reset removes that setting from the instance. Source and Default show where the resulting value comes from. Undo restores the override.")
  '("Try it" "F6 runs the entry scene from the current draft. Trigger activates a switch directly, regardless of player distance. F8 discards the simulation and returns to the draft.")
  '("Check a playtest" "Select a switch, gate or counter event to pause at that tick. In a tall window, click a gate trace to seek. Resume continues at the end of the recording."))
(register-guide :workshop "Parameters" "Tune values for game code. Changes save automatically."
  '("Make a parameter group" "Add a group and a parameter. Type a value or drag the slider between its limits. Releasing the slider saves one edit."))
(register-guide :patterns "Patterns" "Sequence sound cues in Audio."
  '("Mix a cue" "Press its name to open Mixer. Open pattern brings you back.")
  '("Write a pattern" "Press New cue and press steps on the grid."))
(register-guide :pixels "Sprites" "Draw and animate sprites."
  '("Draw" "Choose a color and drag. Erase takes pixels away.")
  '("Change frames" "Click a frame thumbnail or press Previous and Next. Duplicate frame starts a new frame from the current one."))
(register-guide :canvas "Tile stages" "Paint a 2D level and preview its game scripts."
  '("Paint a stage" "Create a sprite under Art first. Choose a brush and a layer. Solo layer hides the others. Previous and Next work even when the layer list is hidden.")
  '("Try it" "Press Preview game. The keys go to it until you close it."))
(register-guide :walk "Walk" "Go through the scene as a player."
  '("Walk" "W, A, S and D move, and dragging turns.")
  '("Fix what you see" "Press something and choose Inspect. It is selected in the scene at the same moment.")
  '("Show a moment to someone" "On Notes, write a name in Keep this moment as. Hand over can send it with a request."))
(register-guide :build "Release" "Turn the project into a program for other people."
  '("Build it" "Export in Interface builds the system from its entry point. The log is named here.")
  '("Release it" "Write a version and press Make release. It makes an archive with the program, its notices and checksums. A signing command, such as gpg --armor --detach-sign, signs it.")
  '("Install it" "Whoever gets it unpacks the archive and starts the program with --install to put it in the menu."))
(register-guide :scripts "Game scripts" "Short scripts that draw with the Canvas calls."
  '("Write a script" "Name it, write it and save. Preview game in Tile stages runs it."))
(register-guide :sound "Mixer" "Mix cues that are made of parts."
  '("Mix" "Choose a cue. Set the level, voice and place of each part and listen with Play pattern."))
(register-guide :assets "Assets" "The drawings, maps, scores, sounds and files that the system names."
  '("Bring a file in" "Write its path in Import. It is copied into the project and named in a Lisp file.")
  '("Make something" "Write a name and press Drawing, Map or Score.")
  '("Edit it" "Press Edit. In a score, press to add a note and drag to make it longer. Freeze part turns a part into a sound and keeps its notes. A score can also hold pictures, drawings and captions, for a scene that plays by itself.")
  '("See where it is used" "The uses are listed beside it. Rename changes all of them. An earlier version can be compared and restored."))
(register-guide :art "References" "Inspect images and sprite sheets." '("Compare images" "Pin an image and select another to see both together."))
(register-guide :actions "Actions" "Everything that can be done to what is selected."
  '("Do something" "Find it by name, fill in its values, look at the preview and apply it. Lisp and tools use the same actions."))
(register-guide :changes "Changes" "The history of the project, in Git."
  '("Commit" "Look through the changed files, write a message and press Commit.")
  '("See what changed" "Press a file. A scene, drawing, window or sound is shown before and after, and Lisp is compared by definition.")
  '("Work beside others" "Write a name in New for a branch. Choose one in Merge to bring it in. When both changed the same thing you decide each conflict."))
(register-guide :checks "Checks" "The project's tests, its kept moments and its crash reports."
  '("Run them" "Press Run the checks. They run in a fresh Lisp on the saved files. A failure opens at its line.")
  '("Keep a moment right" "On a moment in Notes, choose to play it again with the checks.")
  '("Open a crash report" "Give the file that a player sent. It opens at the source of the version that player had."))
(register-guide :notes "Notes" "Things to say or do about a control, a line, a file or a moment."
  '("Write one" "Choose what it is about and write it. It is kept with the project, so others see it.")
  '("Follow one" "Press its subject to go there."))
(register-guide :handoff "Hand over" "Give one thing to change to a person or a program, and review what comes back."
  '("Hand it over" "Write what you want and choose what it is about. What it will get lists everything it can see before anything is sent.")
  '("Let a program do it" "Write its command. It gets the request on standard input and works on a private draft or a branch. Stop ends it.")
  '("Decide" "Review shows what it changed. Nothing is taken until you accept or merge it."))
(register-guide :drafts "Drafts" "Private versions of the scenes, and proposals from others."
  '("Try an idea" "Name a draft and switch to it. Your own version stays as it was.")
  '("Accept a proposal" "Compare it, decide each conflict, look at the whole result and apply it. It is one step to undo."))
(register-guide :recovery "Recovery" "Earlier saved versions of parameters, art, scripts and audio cues." '("Go back" "Check for saved versions and press one."))
(register-guide :takes "Takes" "Recordings of a scenario, played again tick by tick."
  '("Look at a recording" "Step through it. Change one input to see where the result first differs."))
(register-guide :mesh "Generators" "Models made by a recipe that can be run again."
  '("Make a model" "Connect a provider and choose a generator. The result is placed in the scene.")
  '("Change it" "Set its values and rebuild it. Edits you made by hand are put back on the new model."))
(register-guide :lisp "Studio console" "Lisp in Studio itself." '("Evaluate a form" "Write it and press Enter. It runs with your permissions."))
(register-guide :help "API search" "The documented calls of the engine." '("Find a call" "Write part of a name or of what it does."))

(defgeneric write-manual (stream)
  (:documentation "Write every guide to STREAM as one Org file.")
  (:method (stream)
    (format stream "#+title: LGE Studio~%#+subtitle: What to do on each page~%#+options: toc:2 num:nil~%~%Press *Help* or F1 in Studio to read the part for the page you are on.~%This file is written from the same text by =make manual=.~%~%* Install~%~%Unpack the archive and start =./lge-studio=. It needs a 64-bit Linux with SDL3,~%libffi, Cairo, Pango and a Vulkan driver. No Lisp is needed.~%=./lge-studio --install= puts it in your menu and =--uninstall= takes it out.~%Git is optional and keeps the history of your projects.~%~%With a checkout and Guix, run =make studio-lisp=.~%")
    (dolist (guide *guides*)
      (format stream "~%* ~A~%~%~A~%~%~:{- ~A :: ~A~%~}" (guide-title guide) (guide-purpose guide) (guide-steps guide)))))
