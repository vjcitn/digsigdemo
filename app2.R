library(shiny)
library(digest)

# ---------------------------------------------------------------- helpers ---

H <- function(x, algo) digest(x, algo = algo, serialize = FALSE)

# hex string -> integer vector of bits (length 4 * nchar)
hex2bits <- function(h) {
  nib <- strtoi(strsplit(h, "")[[1]], 16L)
  unlist(lapply(nib, function(x) rev(as.integer(intToBits(x))[1:4])))
}
hamming <- function(a, b) sum(hex2bits(a) != hex2bits(b))

ALGOS <- c("md5", "sha1", "sha256", "sha512")

# Tab 2: hash "<salt>-<i>" for i = 1, 2, ... truncated to `hex_digits` hex
# characters; return the number of hashes needed to see the first repeat.
first_collision <- function(hex_digits, algo = "md5") {
  M <- 2^(4 * hex_digits)
  salt <- sample.int(1e9, 1)
  n <- ceiling(5 * sqrt(M))
  repeat {
    inputs <- paste0(salt, "-", seq_len(n))
    h <- substr(vapply(inputs, H, character(1), algo = algo, USE.NAMES = FALSE),
                1, hex_digits)
    j <- which(duplicated(h))[1]
    if (!is.na(j)) {
      i <- match(h[j], h)
      return(list(tries = j, a = inputs[i], b = inputs[j], h = h[j]))
    }
    n <- n * 2  # (very unlikely) no collision yet: try a longer run
  }
}

# Tab 3: toy blockchain
block_hash <- function(index, prev, data, nonce) {
  H(paste(index, prev, data, nonce, sep = "|"), "sha256")
}
mine <- function(index, prev, data, diff, max_tries = 5e6) {
  target <- strrep("0", diff)
  nonce <- 0
  repeat {
    h <- block_hash(index, prev, data, nonce)
    if (startsWith(h, target)) return(list(nonce = nonce, hash = h, tries = nonce + 1))
    nonce <- nonce + 1
    if (nonce > max_tries) stop("Gave up mining; lower the difficulty.")
  }
}
new_block <- function(index, prev, data, diff) {
  m <- mine(index, prev, data, diff)
  data.frame(index = index, data = data, prev = prev, nonce = m$nonce,
             hash = m$hash, diff = diff, stringsAsFactors = FALSE)
}
GENESIS_PREV <- strrep("0", 64)

# ---------------------------------------------------------------------- UI ---

ui <- navbarPage(
  "Hashing Lab",

  # ---- Tab 1: avalanche ----------------------------------------------------
  tabPanel(
    "1. Avalanche effect",
    sidebarLayout(
      sidebarPanel(
        textInput("a_text", "Input A", "Hello World"),
        textInput("b_text", "Input B (edit one character!)", "Hello Worle"),
        selectInput("av_algo", "Algorithm", ALGOS, selected = "sha256"),
        hr(),
        h4("Simulation"),
        helpText("Change one random character of Input A, many times, and record how many hash bits flip."),
        sliderInput("n_sims", "Number of random edits", 100, 3000, 1000, step = 100),
        actionButton("run_av", "Simulate")
      ),
      mainPanel(
        h4("Hash of A"), verbatimTextOutput("hash_a"),
        h4("Hash of B"), verbatimTextOutput("hash_b"),
        h4("Differences"), verbatimTextOutput("av_summary"),
        helpText("Each cell is one bit of the hash; red = the bit differs between A and B."),
        plotOutput("bit_grid", height = "220px"),
        h4("Distribution over random single-character edits"),
        plotOutput("av_hist", height = "300px")
      )
    )
  ),

  # ---- Tab 2: birthday collisions -------------------------------------------
  tabPanel(
    "2. Birthday collisions",
    sidebarLayout(
      sidebarPanel(
        sliderInput("hex_digits", "Truncate hash to this many hex digits (4 bits each)",
                    min = 2, max = 5, value = 3, step = 1),
        selectInput("bd_algo", "Algorithm", ALGOS, selected = "md5"),
        sliderInput("reps", "Replicates", 20, 300, 100, step = 20),
        actionButton("run_bd", "Hunt for collisions"),
        hr(),
        helpText("With k bits there are M = 2^k possible values. A collision (any two inputs ",
                 "sharing a value) is expected after about sqrt(pi*M/2) hashes, but hitting one ",
                 "particular target value takes about M hashes.")
      ),
      mainPanel(
        h4("One colliding pair"), verbatimTextOutput("bd_example"),
        h4("Hashes needed before the first collision"), verbatimTextOutput("bd_summary"),
        plotOutput("bd_hist", height = "350px")
      )
    )
  ),

  # ---- Tab 3: toy blockchain -------------------------------------------------
  tabPanel(
    "3. Toy blockchain",
    sidebarLayout(
      sidebarPanel(
        sliderInput("difficulty", "Difficulty (required leading hex zeros)", 0, 4, 2, step = 1),
        helpText("Each extra zero multiplies the expected mining work by 16."),
        textInput("new_data", "Data for a new block", "Alice pays Bob 5"),
        actionButton("mine_btn", "Mine block"),
        hr(),
        h4("Tamper"),
        numericInput("tamper_idx", "Block #", value = 1, min = 1, step = 1),
        textInput("tamper_data", "Replace its data with", "Alice pays Bob 500"),
        actionButton("tamper_btn", "Tamper (no re-mining)"),
        hr(),
        actionButton("repair_btn", "Repair: re-mine from first broken block"),
        actionButton("reset_btn", "Reset chain")
      ),
      mainPanel(
        verbatimTextOutput("chain_msg"),
        tableOutput("chain_tbl"),
        helpText("A block is valid if (1) its stored hash equals the hash recomputed from its ",
                 "fields, (2) that hash meets its difficulty, and (3) its 'prev' field equals the ",
                 "recomputed hash of the block before it.")
      )
    )
  )
)

# ----------------------------------------------------------------- server ---

server <- function(input, output, session) {

  ## ---- Tab 1 ---------------------------------------------------------------
  ha <- reactive(H(input$a_text, input$av_algo))
  hb <- reactive(H(input$b_text, input$av_algo))
  nbits <- reactive(4 * nchar(ha()))

  output$hash_a <- renderText(ha())
  output$hash_b <- renderText(hb())

  output$av_summary <- renderText({
    d <- hamming(ha(), hb())
    sprintf("%d of %d bits differ (%.1f%%).  A random pair of hashes would differ in about 50%%.",
            d, nbits(), 100 * d / nbits())
  })

  output$bit_grid <- renderPlot({
    diffbits <- hex2bits(ha()) != hex2bits(hb())
    nc <- 32
    nr <- length(diffbits) / nc
    mat <- matrix(as.integer(diffbits), nrow = nr, ncol = nc, byrow = TRUE)
    par(mar = c(1, 1, 1, 1))
    image(1:nc, 1:nr, t(mat[nr:1, , drop = FALSE]),
          col = c("grey90", "firebrick"), zlim = c(0, 1), axes = FALSE, xlab = "", ylab = "")
    abline(v = 0:nc + 0.5, h = 0:nr + 0.5, col = "white", lwd = 1)
  })

  sims <- eventReactive(input$run_av, {
    s <- input$a_text
    req(nchar(s) > 0)
    pool <- c(letters, LETTERS, 0:9)
    algo <- input$av_algo
    h0 <- H(s, algo)
    withProgress(message = "Simulating", value = 0, {
      vapply(seq_len(input$n_sims), function(i) {
        if (i %% 100 == 0) incProgress(100 / input$n_sims)
        pos <- sample.int(nchar(s), 1)
        old <- substr(s, pos, pos)
        s2 <- s
        substr(s2, pos, pos) <- sample(setdiff(pool, old), 1)
        hamming(h0, H(s2, algo))
      }, numeric(1))
    })
  })

  output$av_hist <- renderPlot({
    d <- sims()
    nb <- 4 * nchar(H("x", isolate(input$av_algo)))
    hist(d, breaks = seq(-0.5, nb + 0.5, by = 1), freq = FALSE, col = "grey80",
         border = "white", xlim = c(nb / 2 - 5 * sqrt(nb) / 2, nb / 2 + 5 * sqrt(nb) / 2),
         xlab = "Number of differing bits", main = sprintf("Mean = %.1f of %d bits (SD %.2f)",
                                                           mean(d), nb, sd(d)))
    x <- 0:nb
    points(x, dbinom(x, nb, 0.5), col = "firebrick", pch = 19, cex = 0.6)
    legend("topright", legend = "Binomial(n bits, 0.5)", col = "firebrick", pch = 19, bty = "n")
  })

  ## ---- Tab 2 ---------------------------------------------------------------
  bd <- eventReactive(input$run_bd, {
    d <- input$hex_digits
    algo <- input$bd_algo
    reps <- input$reps
    withProgress(message = "Hunting collisions", value = 0, {
      res <- lapply(seq_len(reps), function(i) {
        incProgress(1 / reps)
        first_collision(d, algo)
      })
    })
    list(d = d, res = res, tries = vapply(res, function(r) r$tries, numeric(1)))
  })

  output$bd_example <- renderText({
    r <- bd()$res[[1]]
    sprintf("'%s' and '%s' both hash to '%s...' (first %d hex digits) -- found after %d hashes.",
            r$a, r$b, r$h, bd()$d, r$tries)
  })

  output$bd_summary <- renderText({
    b <- bd()
    k <- 4 * b$d
    M <- 2^k
    sprintf(paste0("k = %d bits, M = %s\n",
                   "Observed mean tries to first collision : %.0f\n",
                   "Theory sqrt(pi*M/2)                     : %.0f\n",
                   "Typical cost to hit ONE given value (~M) : %s"),
            k, format(M, big.mark = ","), mean(b$tries), sqrt(pi * M / 2),
            format(M, big.mark = ","))
  })

  output$bd_hist <- renderPlot({
    b <- bd()
    M <- 2^(4 * b$d)
    hist(b$tries, breaks = 20, freq = FALSE, col = "grey80", border = "white",
         xlab = "Hashes computed before first collision",
         main = sprintf("%d replicates, %d-bit truncated hash", length(b$tries), 4 * b$d))
    n <- seq(1, max(b$tries), length.out = 400)
    lines(n, n / M * exp(-n^2 / (2 * M)), col = "firebrick", lwd = 2)  # Rayleigh approx
    abline(v = sqrt(pi * M / 2), lty = 2, col = "firebrick")
    legend("topright", c("Birthday-problem density", "sqrt(pi*M/2)"),
           col = "firebrick", lty = c(1, 2), lwd = c(2, 1), bty = "n")
  })

  ## ---- Tab 3 ---------------------------------------------------------------
  chain <- reactiveVal(NULL)
  msg <- reactiveVal("")

  reset_chain <- function() {
    chain(new_block(1, GENESIS_PREV, "Genesis", 2))
    msg("Chain reset: genesis block mined at difficulty 2.")
  }
  observeEvent(TRUE, reset_chain(), once = TRUE)
  observeEvent(input$reset_btn, reset_chain())

  observeEvent(input$mine_btn, {
    ch <- chain()
    req(nchar(input$new_data) > 0)
    withProgress(message = "Mining...", value = NA, {
      nb <- new_block(nrow(ch) + 1, ch$hash[nrow(ch)], input$new_data, input$difficulty)
    })
    chain(rbind(ch, nb))
    msg(sprintf("Mined block %d with %s attempts (nonce %s).",
                nb$index, format(nb$nonce + 1, big.mark = ","), nb$nonce))
  })

  observeEvent(input$tamper_btn, {
    ch <- chain()
    i <- input$tamper_idx
    req(i >= 1, i <= nrow(ch))
    ch$data[i] <- input$tamper_data
    chain(ch)
    msg(sprintf("Block %d's data changed; hash and nonce left untouched.", i))
  })

  status <- reactive({
    ch <- chain()
    re <- mapply(block_hash, ch$index, ch$prev, ch$data, ch$nonce)
    own_ok <- re == ch$hash
    pow_ok <- mapply(function(h, d) startsWith(h, strrep("0", d)), ch$hash, ch$diff)
    link_ok <- c(ch$prev[1] == GENESIS_PREV, ch$prev[-1] == re[-nrow(ch)])
    list(re = re, own_ok = own_ok, pow_ok = pow_ok, link_ok = link_ok,
         ok = own_ok & pow_ok & link_ok)
  })

  observeEvent(input$repair_btn, {
    ch <- chain()
    st <- status()
    first_bad <- which(!st$ok)[1]
    if (is.na(first_bad)) {
      msg("Chain is already valid; nothing to repair.")
      return()
    }
    total <- 0
    withProgress(message = "Re-mining downstream blocks...", value = NA, {
      for (i in first_bad:nrow(ch)) {
        if (i > 1) ch$prev[i] <- ch$hash[i - 1]
        m <- mine(ch$index[i], ch$prev[i], ch$data[i], ch$diff[i])
        ch$nonce[i] <- m$nonce
        ch$hash[i] <- m$hash
        total <- total + m$tries
      }
    })
    chain(ch)
    msg(sprintf("Re-mined blocks %d..%d: %s total attempts. An attacker must do this for every later block, faster than honest miners add new ones.",
                first_bad, nrow(ch), format(total, big.mark = ",")))
  })

  output$chain_msg <- renderText(msg())

  output$chain_tbl <- renderTable({
    ch <- chain()
    st <- status()
    short <- function(x) paste0(substr(x, 1, 14), "...")
    reason <- ifelse(st$ok, "valid",
              ifelse(!st$own_ok, "INVALID: contents do not match hash",
              ifelse(!st$link_ok, "INVALID: broken link to previous block",
                                  "INVALID: hash misses difficulty target")))
    data.frame(Block = ch$index, Data = ch$data, Prev = short(ch$prev),
               Nonce = format(ch$nonce, big.mark = ","), Hash = short(ch$hash),
               Difficulty = ch$diff, Status = reason, check.names = FALSE)
  }, striped = TRUE, spacing = "s")
}

shinyApp(ui, server)

