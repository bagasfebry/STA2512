#Nama: Bagas Febry Gunawan
#NIM: X1005261001
#Tanggal: 23 November 2026
#Praktikum Ekstrasi Data Terstruktur - Desain Penelitian dan Analisis Data

#Praktikum 1
#Persiapan Lingkungan
##Instalasi Packages
packages<-c("rvest", "dplyr", "purrr", "tibble", "stringr", "readr")
install.packages(packages)
##Memanggil Packages
lapply(packages, library, character.only = TRUE)

#Ekstraksi HTML
##Membuat Dokumen HTML Lokal
html <- '
<html>
  <head>
    <title>Katalog Produk</title>
  </head>
  
  <body>
    <h2>Daftar Produk</h2>
    <table class="product-table">
      <thead>
        <tr>
          <th>Produk</th>
          <th>Kategori</th>
          <th>Harga</th>
        </tr>
      </thead>
      <tbody>
        <tr>
          <td>Laptop ABC</td>
          <td>Elektronik</td>
          <td>8500000</td>
        </tr>
        <tr>
          <td>Mouse XYZ</td>
          <td>Aksesori</td>
          <td>150000</td>
        </tr>
        <tr>
          <td>Monitor DEF</td>
          <td>Elektronik</td>
          <td>2500000</td>
        </tr>
        <tr>
          <td>Keyboard GHI</td>
          <td>Aksesori</td>
          <td>275000</td>
        </tr>
      </tbody>
    </table>
  </body>
</html>
'

#Membaca dokumen HTML
page <- read_html(html)

#Mengekstrak tabel
##Mengambil seluruh elemen tabel
tables <- page |> html_elements("table")
##Memeriksa jumlah tabel
length(tables)
##Mengekstrak tabel pertama
produk_tabel <- tables[[1]] |>
  html_table(
    header = TRUE,
    trim = TRUE,
    convert = TRUE)
##Melihat hasil
print(produk_tabel)
write.csv(produk_tabel,"D:\\00. S2 SSD IPB\\Bahan Ajar\\MATRIKULASI\\STA2512 Desain Penelitian dan Analisis Data\\Praktikum\\produk_tabel.csv")

#Memeriksa hasil ekstraksi
##Dimensi data
dim(produk_tabel)
##Nama kolom
names(produk_tabel)
##Struktur tipe data
str(produk_tabel)
##Ringkasan statistik
summary(produk_tabel)
##Nilai kosong
colSums(is.na(produk_tabel))
##Jumlah duplikasi
sum(duplicated(produk_tabel))

#Tugas Praktikum 1 Ekstraksi Tabel#
#ada jawaban ada di file HTML

#Praktikum 2
#Membuat HTML List dan Card
html_card <- '
  <html>
    <body>
      <h2>Kategori Produk</h2>
      <ul class="categories">
        <li>Elektronik</li>
        <li>Aksesori</li>
        <li>Komputer</li>
      </ul>
      <h2>Katalog Produk</h2>
      <div class="products">
        <div class="product-card">
          <h3 class="name">Laptop ABC</h3>
          <p class="category">Elektronik</p>
          <span class="price">Rp 8.500.000</span>
          <a href="/produk/laptop-abc">Detail</a>
        </div>
        <div class="product-card">
          <h3 class="name">Mouse XYZ</h3>
          <p class="category">Aksesori</p>
          <span class="price">Rp 150.000</span>
          <a href="/produk/mouse-xyz">Detail</a>
        </div>
        <div class="product-card">
          <h3 class="name">Monitor DEF</h3>
          <p class="category">Elektronik</p>
          <span class="price">Rp 2.500.000</span>
          <a href="/produk/monitor-def">Detail</a>
        </div>
        <div class="product-card">
          <h3 class="name">Mouse XYZ</h3>
          <p class="category">Aksesori</p>
          <span class="price">Rp 150.000</span>
          <a href="/produk/mouse-xyz">Detail</a>
        </div>
        <div class="product-card">
          <h3 class="name">Keyboard GHI</h3>
          <p class="category">Aksesori</p>
          <a href="/produk/keyboard-ghi">Detail</a>
        </div>
      </div>
    </body>
  </html>
'
#Membaca dokumen
page_card <- read_html(html_card)

#Ekstraksi HTML List
kategori <- page_card |>
  html_elements("ul.categories > li") |>
  html_text2()
##Menampilkan hasil
kategori
##Jumlah kategori
length(kategori)

#Ekstraksi Satu Card
##Mengambil card pertama
card_pertama <- page_card |> html_element(".product-card")
##Mengambil nama
nama <- card_pertama |>
  html_element(".name") |>
  html_text2()
##Mengambil kategori
kategori_produk <- card_pertama |>
  html_element(".category") |>
  html_text2()
##Mengambil harga
harga <- card_pertama |>
  html_element(".price") |>
  html_text2()
##Mengambil URL
url <- card_pertama |>
  html_element("a") |>
  html_attr("href")
##Menampilkan hasil
nama
kategori_produk
harga
url

#Ekstraksi Seluruh Card
cards <- page_card |>
  html_elements(".product-card")
##Memeriksa jumlah card
length(cards)
##Membuat Fungsi Ekstrak Card
extract_card <- function(card) {
  tibble(
    nama = card |>
      html_element(".name") |>
      html_text2(),
    kategori = card |>
      html_element(".category") |>
      html_text2(),
    harga = card |>
      html_element(".price") |>
      html_text2(),
    url = card |>
      html_element("a") |>
      html_attr("href")
  )
}
##Terapkan fungsi Ekstrak Card pada seluruh card
produk_card <- map_dfr(
  cards,
  extract_card
)
##Melihat hasil
print(produk_card)
##Memeriksa struktur
glimpse(produk_card)

write.csv(produk_card,"D:\\00. S2 SSD IPB\\Bahan Ajar\\MATRIKULASI\\STA2512 Desain Penelitian dan Analisis Data\\Praktikum\\produk_card.csv")

#Tugas Praktikum 2 Ekstraksi Daftar dan Card#
#ada jawaban ada di file HTML

#Praktikum 3
#Praktik CSS Selector
##Mengambil seluruh nama produk
nama_css <- page_card |>
  html_elements(".product-card .name") |>
  html_text2()
##Mengambil seluruh harga
harga_css <- page_card |>
  html_elements(".product-card .price") |>
  html_text2()
##Mengambil seluruh URL
url_css <- page_card |>
  html_elements(".product-card a[href]") |>
  html_attr("href")
##Mengambil card pertama
card_pertama_css <- page_card |>
  html_element(".product-card:first-child") |>
  html_text2()
##Menampilkan hasil
nama_css
harga_css
url_css

#Praktik XPath
##Mengambil seluruh nama produk
nama_xpath <- page_card |>
  html_elements(
    xpath = "//div[@class='product-card']//h3") |>
  html_text2()
##Mengambil seluruh harga
harga_xpath <- page_card |>
  html_elements(
    xpath = "//div[@class='product-card']//span[@class='price']") |>
  html_text2()
##Mengambil seluruh URL
url_xpath <- page_card |>
  html_elements(
    xpath = "//div[@class='product-card']//a[@href]") |>
  html_attr("href")
##Menampilkan hasil
nama_xpath
harga_xpath
url_xpath

#Membandingkan CSS Selector dengan XPath
identical(
  nama_css,
  nama_xpath
)
#Membandingkan harga
identical(
  harga_css,
  harga_xpath
)
#Membandingkan URL
identical(
  url_css,
  url_xpath
)

#Tugas Praktikum 3 CSS Selector dan XPath#
#ada jawaban ada di file HTML

#Praktikum 4
#Menggabungkan hasil ekstraksi
##Melihat data awal
print(produk_card)
##Memeriksa struktur
str(produk_card)
##Memeriksa missing value
colSums(is.na(produk_card))
##Memeriksa duplikasi
sum(duplicated(produk_card))

#Membersihkan data
produk_bersih <- produk_card |>
  mutate(
  #Membersihkan nama produk
  nama = str_squish(nama),
  #Menyeragamkan kategori
  kategori = str_to_title(
    str_squish(kategori)),
  #Mengubah harga menjadi numerik
  harga = as.numeric(
    str_remove_all(harga, "[^0-9]")),
  #Membersihkan URL
  url = str_trim(url)
  )
#Melihat hasil cleaning
print(produk_bersih)
#Memeriksa tipe data
str(produk_bersih)

#Pembersihan data
#Missing
colSums(is.na(produk_bersih))

#Duplikasi
sum(duplicated(produk_bersih))
##Duplikasi berdasarkan URL
sum(duplicated(produk_bersih$url))

#Cleaning data
produk_bersih <- produk_bersih |>
##Menghapus duplikasi berdasarkan URL
  distinct(url, .keep_all = TRUE) |>
    ##Menghapus observasi yang tidak valid
    filter(
      !is.na(nama),
      nama != "",
      !is.na(harga),
      harga >= 0
    )
# Hasil akhir
print(produk_bersih)

#Validasi Dataset
##Struktur dataset
glimpse(produk_bersih)
##Ringkasan harga
summary(produk_bersih$harga)
##Nama kolom
names(produk_bersih)
##Jumlah observasi
nrow(produk_bersih)
##Jumlah variabel
ncol(produk_bersih)
##Missing value
colSums(is.na(produk_bersih))
##Duplikasi URL
sum(duplicated(produk_bersih$url))

#Validasi
stopifnot(
  ##Nama produk tidak boleh kosong
  all(!is.na(produk_bersih$nama)),
  all(produk_bersih$nama != ""),
  ##Harga harus tersedia
  all(!is.na(produk_bersih$harga)),
  ##Harga tidak boleh negatif
  all(produk_bersih$harga >= 0),
  ##URL harus unik
  !anyDuplicated(produk_bersih$url)
)

#Menyimpan Dataset
write_csv(
  produk_bersih,
  "D:\\00. S2 SSD IPB\\Bahan Ajar\\MATRIKULASI\\STA2512 Desain Penelitian dan Analisis Data\\Praktikum\\produk_bersih.csv"
)

#Membaca kembali dataset
data_final <- read_csv(
  "D:\\00. S2 SSD IPB\\Bahan Ajar\\MATRIKULASI\\STA2512 Desain Penelitian dan Analisis Data\\Praktikum\\produk_bersih.csv"
)

#Memeriksa hasil penyimpanan
print(data_final)
glimpse(data_final)

#Tugas Praktikum 4 Pengolahan Dataset#
#ada jawaban ada di file HTML

#Evaluasi dan Diskusi
#Jawaban Pertanyaan Diskusi dan pertanyaan-pertanyaan lainnya ada di html

