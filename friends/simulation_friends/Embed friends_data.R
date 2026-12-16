#--------------------------------------------------------------------------
# Embed the FRIENDS data (after the AI screening, 2615 records with an abstract)
#--------------------------------------------------------------------------
source("simulation/Simulation function.R")

# The object must be called friends_data: embed_corpus() names the files after it (friends_data_<model>.rds)
friends_data <- readRDS("friends/data/friends_FRIENDS_4_cleaned.rds")
stopifnot(attr(friends_data, "data_name") == "friends_data")

python_dir <- "C:/Users/B375477/AppData/Local/miniconda3/envs/positron-python/python.exe"
embedding_dir <- "friends/data/embeddings"

#--------------------------------------------------------------------------
# Embeddings (saved as friends_data_<model>.rds in the embedding folder)
#--------------------------------------------------------------------------
tictoc::tic()
embed_corpus(friends_data, "tfidf", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "all-MiniLM-L6-v2", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "BAAI/bge-m3", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "Alibaba-NLP/gte-base-en-v1.5", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "Alibaba-NLP/gte-large-en-v1.5", python_dir = python_dir, dir = embedding_dir)
tictoc::toc()

# Check: one row per record, named by eppi_id, in the same order as the data
emb <- readRDS(file.path(embedding_dir, "friends_data_tfidf.rds"))
dim(emb)
stopifnot(nrow(emb) == nrow(friends_data), identical(rownames(emb), as.character(friends_data$eppi_id)))
