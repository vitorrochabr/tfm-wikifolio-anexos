# Consulta local: nao inicia coleta, nao altera arquivos nem faz requisicoes.
local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(length(rutas)) archivo <- tail(rutas,1L) else {
    arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
    if(!length(arg))stop("Execute este arquivo com source().")
    archivo <- sub("^--file=","",arg[1L])
  }
  raiz <- dirname(normalizePath(archivo,mustWork=TRUE))
  source(file.path(raiz,"configuracion_colecta.R"),local=TRUE,encoding="UTF-8")
  carpeta <- file.path(configurar_colecta(raiz)$campana,"colecta")
  p <- file.path(carpeta,"PROGRESO.txt")
  if(!file.exists(p))stop("Ainda nao existe arquivo de progresso nesta rodada.")
  texto <- readLines(p,warn=FALSE,encoding="UTF-8")
  valor <- function(chave) {
    hit <- grep(paste0("^",chave," "),texto,value=TRUE)
    if(!length(hit))return(NA_character_)
    sub(paste0("^",chave," +"),"",tail(hit,1L))
  }
  instante <- as.POSIXct(valor("actualizado_utc"),format="%Y-%m-%d %H:%M:%S",tz="UTC")
  formato <- function(t)format(t,"%d/%m/%Y %H:%M:%S",tz="Europe/Budapest")
  objetivo <- as.numeric(valor("objetivo"));corretas <- as.numeric(valor("correctas"))
  cat("COLETA NOVA - consulta local, sem iniciar outro processo\n\n")
  cat("Agora (Budapest):",formato(Sys.time()),"\n")
  cat("Ultima atualizacao (Budapest):",formato(instante),"\n")
  cat("Estado registrado:",valor("estado"),"\n")
  cat("Carteiras salvas:",corretas,"/",objetivo,sprintf("(%.2f%%)\n",100*corretas/objetivo))
  cat("Falhas:",valor("fallos"),"| Restantes:",valor("restantes"),"\n")
  logs <- list.files(carpeta,pattern="^consola_.*\\.log$",full.names=TRUE)
  if(length(logs)) {
    log <- logs[which.max(file.info(logs)$mtime)]
    linhas <- readLines(log,warn=FALSE,encoding="UTF-8")
    candidatos <- grep("ETA [0-9.]+ h",linhas,value=TRUE)
    if(length(candidatos)) {
      ultima <- tail(candidatos,1L)
      cat("\nUltima linha do log:\n",ultima,"\n",sep="")
      if(identical(valor("estado"),"en_curso") && !is.na(instante)) {
        eta <- as.numeric(sub(".*ETA ([0-9.]+) h.*","\\1",ultima))
        cat("ETA = horas RESTANTES na atualizacao do log.\n")
        cat("Termino aproximado (Budapest):",formato(instante+eta*3600),"\n")
        cat("A previsao muda com o ritmo e com eventuais interrupcoes.\n")
      }
    }
    cat("\nLog:",normalizePath(log,winslash="/"),"\n")
  }
  cat("\nExecute este mesmo source() novamente para atualizar.\n")
  cat("Se a contagem e o horario avancam, a coleta esta progredindo.\n")
  invisible(NULL)
})
