:- module(kb_intents, [
    verb_intent/3,
    python_skill_intent/3,
    todo_intents_enabled/0,
    set_todo_intents_enabled/1,
    coding_intents_enabled/0,
    set_coding_intents_enabled/1
]).

:- dynamic verb_intent/3.
:- discontiguous verb_intent/3.
:- dynamic declared_python_skill_intent/3.
:- discontiguous declared_python_skill_intent/3.
:- multifile declared_python_skill_intent/3.
:- dynamic todo_intents_enabled/0.

todo_intents_enabled.

set_todo_intents_enabled(true) :-
    retractall(todo_intents_enabled),
    assertz(todo_intents_enabled).
set_todo_intents_enabled(false) :-
    retractall(todo_intents_enabled).

% Coding agent sessions are an optional surface: no fact by default, so the
% voice verbs below only resolve after set_coding_intents_enabled(true).
:- dynamic coding_intents_enabled/0.

set_coding_intents_enabled(true) :-
    retractall(coding_intents_enabled),
    assertz(coding_intents_enabled).
set_coding_intents_enabled(false) :-
    retractall(coding_intents_enabled).

% Core system intents and synonyms
% verb_intent(Surface, Intent, Arity)

% Greetings
verb_intent(hello, greet, 0).
verb_intent(hi, greet, 0).
verb_intent(hey, greet, 0).
verb_intent(hey_there, greet, 0).
verb_intent(hi_there, greet, 0).
verb_intent(greetings, greet, 0).
verb_intent(good_morning, greet, 0).
verb_intent(good_afternoon, greet, 0).
verb_intent(good_evening, greet, 0).
verb_intent(howdy, greet, 0).
verb_intent(yo, greet, 0).
verb_intent(sup, greet, 0).
verb_intent(what_s_up, greet, 0).
verb_intent(wassup, greet, 0).
verb_intent(hiya, greet, 0).
verb_intent(hello_there, greet, 0).
verb_intent(gday, greet, 0).
verb_intent(good_day, greet, 0).
verb_intent(hola, greet, 0).
verb_intent(hey_zara, greet, 0).
verb_intent(hi_zara, greet, 0).
verb_intent(morning, greet, 0).
verb_intent(evening, greet, 0).
verb_intent(hey_you, greet, 0).
verb_intent(hello_friend, greet, 0).
verb_intent(greetings_human, greet, 0).
verb_intent(salutations, greet, 0).
verb_intent(hail, greet, 0).
verb_intent(welcome, greet, 0).

% Media Control
verb_intent(play, play, 1).
verb_intent(pause, pause, 0).
verb_intent(stop, stop, 0).
verb_intent(resume, resume, 0).
verb_intent(next, next, 0).
verb_intent(skip, skip, 0).

% Communication
% verb_intent(call, call, 1).
% verb_intent(dial, call, 1).
% verb_intent(phone, call, 1).
verb_intent(text, text, 2).
verb_intent(message, text, 2).
verb_intent(sms, text, 2).

% Device Control
verb_intent(open, open, 1).
verb_intent(launch, open, 1).
verb_intent(start, open, 1).
verb_intent(run, open, 1).
verb_intent(lock, lock, 0).
verb_intent(unlock, unlock, 0).
verb_intent(screenshot, screenshot, 0).
verb_intent(command, open, 0).

% Dictation
% Keep these as 0-arity so “start voice mode”, “enable dictation”, etc. can resolve
% even if extra tokens follow.

% Start
verb_intent(dictate, dictation_start, 0).
verb_intent(dictation, dictation_start, 0).
verb_intent(voice, dictation_start, 0).
verb_intent(voicemode, dictation_start, 0).
verb_intent(voice_mode, dictation_start, 0).
verb_intent(startvoicemode, dictation_start, 0).
verb_intent(start_voice_mode, dictation_start, 0).
verb_intent(mic, dictation_start, 0).
verb_intent(micmode, dictation_start, 0).

% Enable/start synonyms
verb_intent(enable, dictation_start, 0).
verb_intent(begin, dictation_start, 0).
verb_intent(activate, dictation_start, 0).

% Stop/disable synonyms
verb_intent(stopdictation, dictation_stop, 0).
verb_intent(stopvoice, dictation_stop, 0).
verb_intent(quitdictation, dictation_stop, 0).

% Navigation
verb_intent(search, search, rest).
verb_intent(find, search, rest).
verb_intent(lookup, search, rest).
verb_intent(navigate, navigate, 1).
verb_intent(goto, navigate, 1).

% LLM / Queries
verb_intent(ask, ask, rest).
verb_intent(tell, ask, rest).
verb_intent(explain, ask, rest).

% Auxiliary interrogative openers (issue #495)
%
% aux_question_word(Word)
%
% A turn that opens with one of these words is a question about prior
% actions or capabilities ("did you open youtube?", "have you listed
% my todos?", "could you open youtube?"). The resolvers must route it
% to ask instead of letting the verb-head scan strip the auxiliary and
% re-execute the past action. "could"/"would" are normalizer fillers,
% so the resolvers must probe the pre-filler tokens for them; every
% word here is non-imperative (no verb_intent fact reuses it).
aux_question_word(did).
aux_question_word(have).
aux_question_word(has).
aux_question_word(was).
aux_question_word(were).
aux_question_word(do).
aux_question_word(does).
aux_question_word(could).
aux_question_word(would).

% do/does read as question auxiliaries only before a subject pronoun
% ("do you have my todos?", "does it still work?"). "do a search for
% cats" is an imperative search; "do a barrel roll" is no intent.
aux_question_subject(i).
aux_question_subject(you).
aux_question_subject(it).
aux_question_subject(he).
aux_question_subject(she).
aux_question_subject(they).
aux_question_subject(we).

% Leading addresses (vocatives) that may precede the verb head
% ("hey zara game mode"). The daemon usually strips the wake span before
% resolving; the resolver keeps the console and voice paths equivalent.
% Mirrors the legacy recognition aliases in zara/wake_words.py.
address_word(zarathushtra).
address_word(zarathustra).
address_word(zara).
address_word(sarah).
address_word(sara).

% Fun
verb_intent(say, speak, rest).

% Python skills
%
% declared_python_skill_intent/3 is the workspace-extensible fact base:
% it is dynamic and multifile, so user sources (including the Android
% Prolog workspace) may register brand-new skill verbs by adding plain
% facts. Trealla only accepts multifile clause additions for facts-only
% predicates, so the todo gate below must stay a separate rule view.
declared_python_skill_intent(greet, say_hello, rest).
declared_python_skill_intent(weather, noaa_weather, rest).
declared_python_skill_intent(forecast, noaa_weather, rest).

% Durable memory writes. "remember <fact>" stores a long-term fact
% (memory-operations skill doctrine); it is a memory skill, not a todo
% capture, so it lives in the declared table and is not gated by the
% optional todo surface. recall/list/forget stay agent tools.
declared_python_skill_intent(remember, remember_fact, rest).

% Voice profile switches (normal <-> game audio output)
python_skill_intent(gamemode, set_game_mode, 0).
python_skill_intent(normalmode, set_normal_mode, 0).

% Built-in human TODO skills are one coherent optional surface. Org is the
% default canonical backend; SQLite remains available as a legacy backend.
% todo_object_word/1 lists todo-domain object words: generic verbs
% (show/list/set/edit/update/export) only resolve to todo skills when one
% of these follows or the verb stands alone; otherwise the utterance
% belongs to the conversational agent.
todo_object_word(todo).
todo_object_word(todos).
todo_object_word(task).
todo_object_word(tasks).
todo_object_word(note).
todo_object_word(notes).
todo_object_word(reminder).
todo_object_word(reminders).
todo_object_word(org).
todo_object_word(orgmode).
todo_python_skill_intent(todo, capture_todo, rest).
todo_python_skill_intent(add, capture_todo, rest).
todo_python_skill_intent(note, capture_todo, rest).
todo_python_skill_intent(remind, capture_todo, rest).
todo_python_skill_intent(reminder, capture_todo, rest).
todo_python_skill_intent(schedule, schedule_todo, rest).
todo_python_skill_intent(sched, schedule_todo, rest).
todo_python_skill_intent(plan, schedule_todo, rest).
todo_python_skill_intent(set, schedule_todo, rest).
todo_python_skill_intent(task, capture_todo, rest).
todo_python_skill_intent(list, list_todos, rest).
todo_python_skill_intent(todos, list_todos, rest).
todo_python_skill_intent(tasks, list_todos, rest).
todo_python_skill_intent(show, list_todos, rest).
todo_python_skill_intent(edit, edit_todo, rest).
todo_python_skill_intent(update, edit_todo, rest).
todo_python_skill_intent(export, export_todos, rest).

% Org-mode editor/location intents.
todo_python_skill_intent(org, open_org_todos, rest).
todo_python_skill_intent(orgmode, open_org_todos, rest).
todo_python_skill_intent(org_mode, open_org_todos, rest).
todo_python_skill_intent(orgeditor, open_org_todos, rest).
todo_python_skill_intent(org_editor, open_org_todos, rest).

% Deterministic expert-system views over canonical human todos.
todo_python_skill_intent(brief, todo_brief, rest).
todo_python_skill_intent(prioritize, todo_brief, rest).
todo_python_skill_intent(priorities, todo_brief, rest).
todo_python_skill_intent(agenda, todo_brief, rest).

% Effective python skill view: declared skills (including workspace
% additions) plus the gated built-in todo skills.
python_skill_intent(Word, Skill, Arity) :-
    declared_python_skill_intent(Word, Skill, Arity).
python_skill_intent(Word, Skill, Arity) :-
    todo_intents_enabled,
    todo_python_skill_intent(Word, Skill, Arity).

% Coding agent session skills form one optional surface, gated like todos.
% Arity is rest so the skill layer can parse the project token and an
% optional trailing terminal/tmux selector.
coding_python_skill_intent(code, start_code_session, rest).
coding_python_skill_intent(coding, start_code_session, rest).
coding_python_skill_intent(develop, start_code_session, rest).
coding_python_skill_intent(dev, start_code_session, rest).
coding_python_skill_intent(close, stop_code_session, rest).

python_skill_intent(Word, Skill, Arity) :-
    coding_intents_enabled,
    coding_python_skill_intent(Word, Skill, Arity).

% Materialize python skill intents as verb_intent entries
verb_intent(Word, python(Skill), Arity) :-
    python_skill_intent(Word, Skill, Arity).

% Conversation stop phrases
verb_intent(bye, end_conversation, 0).
verb_intent(goodbye, end_conversation, 0).
verb_intent(farewell, end_conversation, 0).
verb_intent(see_you, end_conversation, 0).
verb_intent(see_you_later, end_conversation, 0).
verb_intent(quit, end_conversation, 0).
verb_intent(end_conversation, end_conversation, 0).
verb_intent(stop_conversation, end_conversation, 0).
verb_intent(end_session, end_conversation, 0).
verb_intent(stop_session, end_conversation, 0).

% Philosophy & deep questions
verb_intent(what, ask, rest).
verb_intent(why, ask, rest).
verb_intent(how, ask, rest).
verb_intent(when, ask, rest).
verb_intent(where, ask, rest).
verb_intent(who, ask, rest).

% ----------------------------------------------------------------------
% TODO / Reminder / Scheduling
% ----------------------------------------------------------------------
% Human todo execution is routed to Python skills above when enabled. The
% deterministic expert rules live in modules/todo_expert.pl.

% Timers
verb_intent(timer, timer, rest).
verb_intent(alarm, alarm, rest).
