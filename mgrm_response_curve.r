# Step 1: 準備地基（參數與座標）
# 1. 設定題目參數
a1 <- 1.2    # 維度 1 的辨別度
a2 <- 0.8    # 維度 2 的辨別度
d2 <- 0.0    # 進入等級 2 的門檻 (臨界點)
d3 <- -1.5   # 進入等級 3 的門檻 (更難的臨界點)

# 2. 建立座標軸（從 -3 到 3，切成 50 份）
theta_seq <- seq(-3, 3, length.out = 50)

# 3. 準備一個空表格（50x50 的矩陣），用來存放算出來的高度
result_matrix <- matrix(0, nrow = 50, ncol = 50)

# Step 2: 派工人去幹活（雙層迴圈計算）
# 開始外層迴圈：走過每一行 (代表 theta 1)
for (i in 1:50) {
  
  # 開始內層迴圈：走過每一列 (代表 theta 2)
  for (j in 1:50) {
    
    # 找出目前這格子的具體座標
    t1 <- theta_seq[i]
    t2 <- theta_seq[j]
    
    # --- 計算公式開始 ---
    
    # 計算「至少達到等級 2」的機率 (P*2)
    # 公式：exp(a1*t1 + a2*t2 + d) / (1 + exp(...))
    z2 <- a1 * t1 + a2 * t2 + d2
    p_star2 <- exp(z2) / (1 + exp(z2))
    
    # 計算「至少達到等級 3」的機率 (P*3)
    z3 <- a1 * t1 + a2 * t2 + d3
    p_star3 <- exp(z3) / (1 + exp(z3))
    
    # 兩者相減，得到「剛好落在等級 2」的機率
    prob_cat2 <- p_star2 - p_star3
    
    # --- 計算公式結束 ---
    
    # 把算好的結果填入表格的對應位置
    result_matrix[i, j] <- prob_cat2
  }
}

# Step 3: 展示成果（繪圖）
# 設定畫面：左邊放 3D，右邊放等高線
par(mfrow = c(1, 2))

# 繪製 3D 圖
persp(x = theta_seq, y = theta_seq, z = result_matrix,
      theta = 30, phi = 30, col = "lightblue", shade = 0.4,
      main = "3D: Category 2 Probability",
      xlab = "Theta 1", ylab = "Theta 2", zlab = "Prob")

# 繪製等高線圖
contour(x = theta_seq, y = theta_seq, z = result_matrix,
        nlevels = 10, main = "Contour: Category 2",
        xlab = "Theta 1", ylab = "Theta 2")
		
##########################
##  精緻化寫法
##########################
#Step 1: 環境準備與參數設定
# 1. 設定參數
a_vec <- c(1.2, 0.8)          # 兩個維度的辨別度
thresholds <- c(1.5, 0, -1.5) # 三個門檻 (對應等級間的邊界)

# 2. 定義累積機率函數 P* (至少達到等級 k 的機率)
p_star <- function(t1, t2, a, d_k) {
  eta <- a[1]*t1 + a[2]*t2 + d_k
  return(exp(eta) / (1 + exp(eta)))
}

# 3. 定義計算各類別機率的函數
calc_mgrm_probs <- function(t1, t2, a, d) {
  # P(X >= 0) 永遠是 1
  # P(X >= 1, 2, 3) 根據門檻計算
  ps1 <- p_star(t1, t2, a, d[1])
  ps2 <- p_star(t1, t2, a, d[2])
  ps3 <- p_star(t1, t2, a, d[3])
  
  # 計算具體類別機率 (相減邏輯)
  p0 <- 1 - ps1
  p1 <- ps1 - ps2
  p2 <- ps2 - ps3
  p3 <- ps3
  
  return(list(p0=p0, p1=p1, p2=p2, p3=p3))
}

