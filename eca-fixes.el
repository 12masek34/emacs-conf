;;; eca-fixes.el --- Speed patches for eca-emacs streaming -*- lexical-binding: t; -*-
;;
;; Отдельный файл, чтобы его можно было отключить одной строкой в config.el
;; (закомментировать `(load! "~/.doom.d/eca-fixes.el")') или целиком через
;; `eca-fixes-enabled' = nil.
;;
;; Зачем это нужно.
;;
;; 1. Ответ сабагента приходит в родительский буфер в обход батчинга
;;    (`eca-chat-stream-flush-interval' применяется только к верхнеуровневому
;;    тексту ассистента, см. `eca-chat--render-content').  Каждый мелкий чанк
;;    идёт отдельным рендером, а после него `eca-chat--protect-changed-turn'
;;    перекладывает `read-only' по всему растущему региону хода.  Итого
;;    квадратичная стоимость по длине ответа — то самое «чем длиннее ответ,
;;    тем сильнее висит Emacs».
;;
;;    Лечение: копим подряд идущие текстовые чанки сабагента и рендерим их
;;    одним куском раз в `eca-fixes-subagent-flush-interval' секунд.  Порядок
;;    событий сохраняется: любой несливаемый контент (tool call, reasoning,
;;    смена роли) сначала сбрасывает накопленное.
;;
;; 2. `eca-chat--protect-changed-turn' вызывается на каждый чанк и каждый раз
;;    проходит `put-text-property' по всему ходу.  Дросселируем его с
;;    гарантированным хвостовым вызовом: последний сброс всегда происходит,
;;    даже если поток замолчал.
;;
;; Патчим только публично-доступным advice'ом, файлы пакета в straight/repos
;; не трогаем — их затрёт `doom sync'.

;;; Code:

(defcustom eca-fixes-enabled t
  "Non-nil включает все патчи скорости для eca-emacs."
  :type 'boolean
  :group 'eca)

(defcustom eca-fixes-subagent-flush-interval 0.4
  "Секунды между рендерами накопленного текста сабагента.
Больше значение — меньше работы Emacs на потоке, ценой того, что текст
появляется рывками.  nil отключает слияние чанков (поведение пакета)."
  :type '(choice (const :tag "Отключить слияние" nil)
                 (number :tag "Секунды"))
  :group 'eca)

(defcustom eca-fixes-protect-throttle-interval 0.5
  "Минимальный интервал между проходами `eca-chat--protect-non-prompt'.
Хвостовой вызов гарантирован: если проход пропущен, он будет выполнен
таймером не позже чем через этот интервал.  nil отключает дросселирование."
  :type '(choice (const :tag "Отключить дросселирование" nil)
                 (number :tag "Секунды"))
  :group 'eca)

;;; Состояние

(defvar eca-fixes--flushing nil
  "Non-nil, пока сброс очереди сам вызывает `eca-chat-content-received'.
Нужен, чтобы advice не пытался снова поставить в очередь то, что он же
и рендерит.")

(defvar eca-fixes--subagent-queue (make-hash-table :test #'equal)
  "chat-id сабагента → список (SESSION . PARAMS) в обратном порядке.
PARAMS — исходный plist уведомления `chat/contentReceived'.")

(defvar eca-fixes--subagent-timers (make-hash-table :test #'equal)
  "chat-id сабагента → таймер отложенного сброса, либо отсутствует.")

(defvar-local eca-fixes--protect-last nil
  "Время последнего реального прохода защиты истории в этом буфере.")

(defvar-local eca-fixes--protect-timer nil
  "Таймер гарантированного хвостового прохода защиты истории.")

(defvar-local eca-fixes--protect-tick nil
  "`buffer-chars-modified-tick', накопленный для хвостового прохода.")

;;; Часть 1: слияние чанков сабагента

(defun eca-fixes--mergeable-subagent-text-p (params)
  "Non-nil, если PARAMS — очередной кусок текста ответа сабагента.
Условие зеркалит то, по которому пакет батчит верхнеуровневый текст
ассистента: роль assistant, тип содержимого text, непустая строка.
Дополнительно требуем `:parentChatId' — верхнеуровневый путь и так
батчится самим пакетом."
  (and (plist-get params :parentChatId)
       (equal (plist-get params :role) "assistant")
       (let ((content (plist-get params :content)))
         (and (equal (plist-get content :type) "text")
              (stringp (plist-get content :text))
              (not (string-empty-p (plist-get content :text)))))))

(defun eca-fixes--subagent-flush (chat-id)
  "Отрисовать накопленные чанки сабагента CHAT-ID одним вызовом.
Вызывается таймером либо синхронно, когда приходит контент, который
нельзя слить с текстом (тогда порядок событий сохраняется)."
  (when-let* ((timer (gethash chat-id eca-fixes--subagent-timers)))
    (when (timerp timer)
      (cancel-timer timer))
    (remhash chat-id eca-fixes--subagent-timers))
  (let ((entries (nreverse (gethash chat-id eca-fixes--subagent-queue))))
    (remhash chat-id eca-fixes--subagent-queue)
    (when entries
      (let* ((eca-fixes--flushing t)
             (session (car (car (last entries))))
             (params (cdr (car (last entries))))
             (content (plist-get params :content)))
        (if (null (cdr entries))
            ;; Один чанк — отдаём как есть, без пересборки.
            (eca-chat-content-received session params)
          (let ((merged (copy-sequence content)))
            (plist-put merged :text
                       (apply #'concat
                              (mapcar (lambda (entry)
                                        (plist-get (plist-get (cdr entry) :content) :text))
                                      entries)))
            ;; Склеенный кусок не должен размечать разрыв копирования
            ;; на каждый чанк: разрыв уже мог быть отмечен раньше.
            (plist-put merged :afterContentId nil)
            (eca-chat-content-received
             session (plist-put (copy-sequence params) :content merged))))))))

(defun eca-fixes--content-received (orig session params)
  "Advice `:around' для `eca-chat-content-received'."
  (cond
   ;; Сброс очереди или несливаемый контент — отдаём пакету сразу,
   ;; предварительно вытолкнув накопленное, чтобы не переставить события.
   ((or eca-fixes--flushing
        (not eca-fixes-enabled)
        (not (eca-fixes--mergeable-subagent-text-p params)))
    (unless eca-fixes--flushing
      (let ((chat-id (plist-get params :chatId)))
        (when (gethash chat-id eca-fixes--subagent-queue)
          (eca-fixes--subagent-flush chat-id))))
    (funcall orig session params))
   (t
    (let ((chat-id (plist-get params :chatId)))
      (puthash chat-id
               (cons (cons session params) (gethash chat-id eca-fixes--subagent-queue))
               eca-fixes--subagent-queue)
      (unless (timerp (gethash chat-id eca-fixes--subagent-timers))
        (puthash chat-id
                 (run-with-timer eca-fixes-subagent-flush-interval nil
                                 #'eca-fixes--subagent-flush chat-id)
                 eca-fixes--subagent-timers))
      nil))))

;;; Часть 2: дросселирование защиты истории

(defun eca-fixes--protect-run (tick)
  "Выполнить защиту истории, если TICK устарел, и запомнить время."
  (setq eca-fixes--protect-last (float-time))
  (setq eca-fixes--protect-tick nil)
  (unless (= tick (buffer-chars-modified-tick))
    (eca-chat--protect-non-prompt
     (and (boundp 'eca-chat--last-user-message-pos)
          eca-chat--last-user-message-pos))))

(defun eca-fixes--protect-trailing (buffer)
  "Гарантированный хвостовой проход защиты истории в BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq eca-fixes--protect-timer nil)
      (let ((tick (or eca-fixes--protect-tick
                      (buffer-chars-modified-tick))))
        (eca-fixes--protect-run tick)))))

(defun eca-fixes--protect-changed-turn (orig tick)
  "Advice `:around' для `eca-chat--protect-changed-turn'."
  (let ((interval eca-fixes-protect-throttle-interval))
    (cond
     ((or (null interval) (not eca-fixes-enabled))
      (funcall orig tick))
     ((or (null eca-fixes--protect-last)
          (>= (- (float-time) eca-fixes--protect-last) interval))
      (funcall orig tick)
      (setq eca-fixes--protect-last (float-time)))
     (t
      (setq eca-fixes--protect-tick tick)
      (unless (timerp eca-fixes--protect-timer)
        (setq eca-fixes--protect-timer
              (run-with-timer interval nil
                              #'eca-fixes--protect-trailing (current-buffer))))))))

;;; Установка

(defun eca-fixes-uninstall ()
  "Снять все навешенные advice'ы."
  (interactive)
  (when (advice-member-p #'eca-fixes--content-received 'eca-chat-content-received)
    (advice-remove 'eca-chat-content-received #'eca-fixes--content-received))
  (when (advice-member-p #'eca-fixes--protect-changed-turn 'eca-chat--protect-changed-turn)
    (advice-remove 'eca-chat--protect-changed-turn #'eca-fixes--protect-changed-turn)))

(defun eca-fixes-install ()
  "Навесить патчи скорости.  Безопасно вызывать повторно."
  (interactive)
  (when (and eca-fixes-subagent-flush-interval
             (fboundp 'eca-chat-content-received)
             (not (advice-member-p #'eca-fixes--content-received
                                   'eca-chat-content-received)))
    (advice-add 'eca-chat-content-received :around #'eca-fixes--content-received))
  (when (and eca-fixes-protect-throttle-interval
             (fboundp 'eca-chat--protect-changed-turn)
             (not (advice-member-p #'eca-fixes--protect-changed-turn
                                   'eca-chat--protect-changed-turn)))
    (advice-add 'eca-chat--protect-changed-turn :around
                #'eca-fixes--protect-changed-turn)))

(with-eval-after-load 'eca-chat
  (eca-fixes-install))

(provide 'eca-fixes)
;;; eca-fixes.el ends here
