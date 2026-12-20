(define-module (beno services openwebui)
  #:use-module (guix gexp)
  #:use-module (guix records)            ; for match-record
  #:use-module (guix store)              ; for plain-file
  #:use-module (gnu services)            ; for service-type, activation-service-type
  #:use-module (gnu services shepherd)   ; for shepherd-service-type
  #:use-module (gnu packages containers) ; for podman
  #:use-module (gnu packages admin)      ; for shadow
  #:use-module (gnu system shadow)       ; for account-service-type
  #:use-module (gnu system accounts)     ; for user-account, user-group
  #:export (openwebui-service-type))

(define %openwebui-accounts
  (list (user-group
          (name "openwebui")
          (system? #t))
        (user-account
          (name "openwebui")
          (comment "Openwebui Podman User")
          (system? #t)
          (group "openwebui")
          (home-directory "/home/openwebui")
          (shell (file-append shadow "/sbin/nologin"))
          (supplementary-groups '("cgroup" "netdev")))))

(define-record-type* <openwebui-configuration>
  openwebui-configuration
  make-openwebui-configuration
  openwebui-configuration?
  (runner openwebui-runner
          (default podman))
  ;; Pinned by digest: a tag such as :latest names whatever was pulled the
  ;; first time on this machine and something else on the next one.  To
  ;; upgrade, pull the tag as the openwebui user (`podman pull ghcr.io/open-webui/open-webui:main'),
  ;; take the new digest from `podman images --digests', put it here and run
  ;; `up system-reconfigure', then `sudo herd restart openwebui'.
  (package openwebui-package
           (default "ghcr.io/open-webui/open-webui@sha256:b80a96e14bb15ea79aec96fbdad4aeab6b3ee7b61520d83b5dbc8c4f47d433a9"))
  (group openwebui-group
         (default "openwebui"))
  (user openwebui-user
        (default "openwebui"))
  (log openwebui-log
       (default "/var/log/openwebui.log"))
  (name openwebui-name
        (default "openwebui"))
  (volume openwebui-volume
          (default "openwebui-data-stable:/app/backend/data:rw,z"))
  (port openwebui-port
        (default "5000:8080"))
  (env-file openwebui-env-file
            (default (plain-file "openwebui-env"
                                 "OLLAMA_BASE_URL=http://host.containers.internal:11434"))))

(define (openwebui-activation config)
  #~(begin
      (system* "setfacl" "-R" "-m" "g:users:rwx" "/home/openwebui")
      (system* "setfacl" "-d" "-m" "g:users:rwx" "/home/openwebui")))

(define (openwebui-shepherd-service config) 
  (match-record config <openwebui-configuration> (runner package group user name volume port log env-file)
    (list
     (shepherd-service
       (provision '(openwebui))
       (documentation "Run openwebui")
       (requirement '(networking user-homes))
       (start #~(make-forkexec-constructor
                 (list
                  #$(file-append runner "/bin/podman") 
                  "run" 
                  "--rm"                
                  "--replace"
                  "--name" #$name
                  "--init"
                  "--env-file" #$env-file
                  "-v" #$volume
                  "-p" #$port
                  #$package)
                 #:user #$user
                 #:group #$group
                 #:log-file #$log
                 #:environment-variables (list "HOME=/home/openwebui")))
       ;; `podman run' stays in the foreground and forwards SIGTERM to the
       ;; container, and --rm then removes it.  Calling `podman kill' here
       ;; would run as root, which cannot see this user's rootless containers.
       (stop #~(make-kill-destructor))))))

(define-public openwebui-service-type
  (service-type
    (name 'openwebui)
    (extensions
     (list (service-extension shepherd-root-service-type
                              openwebui-shepherd-service)
           (service-extension activation-service-type
                              openwebui-activation)
           (service-extension account-service-type
                              (const %openwebui-accounts))))
    (default-value (openwebui-configuration))
    (description "Launch the openwebui server")))
