ejecutar <- function() {
  
  # INPUTS
  cat("===== INGRESA LOS DATOS =====\n")
  datos   <- get(readline("Nombre del dataframe: "))
  var_y   <- readline("Nombre de la variable Y: ")
  y       <- as.integer(readline("Numero de columna de Y: "))
  B1      <- as.integer(readline("Bootstraps observaciones (ej: 100): "))
  seed1   <- as.integer(readline("Semilla boot observaciones (ej: 23): "))
  B2      <- as.integer(readline("Bootstraps residuos (ej: 500): "))
  seed2   <- as.integer(readline("Semilla boot residuos (ej: 20): "))
  seed_vc <- as.integer(readline("Semilla validacion cruzada (ej: 23): "))
  n_rep   <- as.integer(readline("Repeticiones validacion cruzada (ej: 5000): "))
  prop    <- as.numeric(readline("Proporcion entrenamiento (ej: 0.7): "))

  # FUNCIONES INTERNAS
  boot1 <- function(datos, y, B, seed) {
    set.seed(seed); m <- as.matrix(datos); n <- nrow(m); p <- ncol(m)
    betas <- matrix(0,B,p)
    for(i in 1:B){ idx <- sample(1:n,n,T); betas[i,] <- lm(m[idx,y]~m[idx,-y])$coef }
    print(summary(lm(m[,y]~m[,-y])))
    return(list(modelo=apply(betas,2,mean), ee=apply(betas,2,sd)))
  }

  boot2 <- function(datos, y, B, seed) {
    set.seed(seed); m <- as.matrix(datos); n <- nrow(m); p <- ncol(m)
    betas <- matrix(0,B,p); mod <- lm(m[,y]~m[,-y])
    for(i in 1:B){ betas[i,] <- lm(mod$fit+sample(mod$resi,n,T)~m[,-y])$coef }
    print(summary(lm(m[,y]~m[,-y])))
    return(list(coefi=apply(betas,2,mean), ee=apply(betas,2,sd)))
  }

  # EJECUCION
  formula_vc <- as.formula(paste(var_y, "~ ."))
  modelo <- lm(formula_vc, data=datos)

  cat("\n===== BOOTSTRAP OBSERVACIONES =====\n")
  print(boot1(datos, y, B1, seed1))

  cat("\n===== BOOTSTRAP RESIDUOS =====\n")
  print(boot2(datos, y, B2, seed2))

  cat("\n===== VALIDACION CRUZADA (APE) =====\n")
  set.seed(seed_vc)
  ape <- mean(replicate(n_rep,{
    idx <- sample(nrow(datos), prop*nrow(datos))
    mean((datos[-idx,][[var_y]] - predict(lm(formula_vc, datos[idx,]), datos[-idx,]))^2)
  }))
  print(ape)

  cat("\n===== PRESS =====\n")
  print(sum((residuals(modelo)/(1-hatvalues(modelo)))^2)/nrow(datos))
}

