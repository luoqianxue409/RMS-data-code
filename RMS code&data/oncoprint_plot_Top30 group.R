rm(list=ls())
############input file parameter#####################################
##############set dirctory#################
file_path <- 'C:\\Users\\Admin\\Desktop'
##############input name file##############
patient_file <- '127onco.xlsx'
########genelist file name################
####whether have genelist file###
own_gene <- 0
gene_list_file <- 'onco_gene_group.xlsx'

###################special parameter setting#########################
###########whether is common plot##########
common<-0
#############select group color############
color_order<-2
#########gene numbers###############
all_gene <- 0
num_gene <- 40
########whether is clustered##############
auto_cluster <- 0
#########whether show bottom name#########
show_name <- 1
######1:genelist order; 0:genelist frequency order
row_order <- 1

#################picture style######################################
####size of output figure#########
my_height <- 16
my_width <- 26
######no modify parameter#########
my_font <- 14
top_bar <- 50
right_bar <- 28
right_legend <- 6
bottom_bar <- 6

############library R packages#############
library(RColorBrewer)
library(stringr)
library(ComplexHeatmap)
library(openxlsx)

#########input file################
setwd(file_path)
df<-unique(read.xlsx(patient_file,colNames = T, sheet = 1))
if(dim(df)[2]==3){
  colnames(df)<-c("X1","X2","X3")
  df$X1<-str_trim(df$X1)
  df$X2<-str_trim(toupper(df$X2))
  df$X3 <- str_trim(toupper(df$X3))
  fourth_column<-0
}else if(dim(df)[2]==4){
  fourth_column<-1
  colnames(df)<-c("X1","X2","X3","X4")
  df$X1<-str_trim(df$X1)
  df$X2<-str_trim(toupper(df$X2))
  df$X3 <- str_trim(toupper(df$X3))
  df$X4<-str_trim(df$X4)
}

df <- as.data.frame(apply(df, 2, gsub, pattern = ' ', replacement = '_'))
if(common==1){
  df$X3 <- str_trim(toupper(df$X3))
  mutant<-sort(unique(df$X3))
  my_mu<-mutant
}else if(common==0){
  ########mutant type############################
  my_mu <- toupper(c('MISSENSE','FRAMESHIFT','INFRAME_INDEL','SPLICING','stop_gained','Fusion',"CN_AMP",'CN_DEL','Others','below10','above10','ERMS','ARMS','SSRMS','ERMSARMS','NOS','FP_RMS','FN_RMS','Pathway','Male','Female','I','II','III','IV','Low','Intermediate','High','Poor','Well'))
}

####caculate gene frequency###########
alldata<-df[,1:3]
data<-unique(alldata[,1:2])
samplenum<-length(unique(alldata[,1]))
genenumber<-sort(table(factor(data[,2])),decreasing=TRUE)
GeneNum<-data.frame(as.matrix(row.names(genenumber)),genenumber)
frequenc<-as.matrix(genenumber/samplenum)
frequencs<-data.frame(as.matrix(row.names(frequenc)),frequenc[,1])

if(own_gene == 1){
  gene_chr <- as.matrix(read.xlsx(gene_list_file,colNames = F, sheet = 1))
}else{
  gene_chr <- names(sort(table(df$X2), decreasing = T))
}

if(own_gene==0){
  gene_chr<-unlist(frequencs[,1])
}else if(own_gene==1){
  gene_chr<-unlist(str_trim(toupper(gene_chr)))
}


###########set mutant colors######################
my_col <- c(brewer.pal(8, 'Set1'), 'navajowhite3', 'midnightblue', 'khaki1', 'seagreen4', 'turquoise2', 'deeppink')
# my_col <- c('midnightblue', 'firebrick1', 'yellowgreen', 'lightslateblue', 'darkorange', 'deepskyblue', 'chocolate4', 'wheat3',
#             'deeppink', 'lightpink', 'khaki1', 'seagreen4', 'turquoise2',
#             'midnightblue', 'firebrick1', 'darkorange', 'yellowgreen', 'lightslateblue')


#########group colors#########################
if(common==0 & fourth_column==1){
  
  if(length(unique(df$X4))==1){
    if(fourth_column==1){
      col_group<-c('cadetblue1', 'brown1', 'deepskyblue', 'darkgoldenrod1', 'yellow', 'springgreen', 'royalblue1', 'slateblue1')
      col_group<-col_group[color_order]
    }
  }else{
    col_group <- c('cadetblue1', 'brown1', 'deepskyblue', 'darkgoldenrod1', 'yellow', 'springgreen', 'royalblue1', 'slateblue1')
  }
  
}else{
  col_group <- c('cadetblue1', 'brown1', 'deepskyblue', 'darkgoldenrod1', 'yellow', 'springgreen', 'royalblue1', 'slateblue1')
}


get_index <- function(each_mutation_chr, my_col, my_mu){
  print(each_mutation_chr)
  index <- which(each_mutation_chr == my_mu)
  print(index)
  return(my_col[index])
}

update_list <- function(x) {
  if(x[['X2']] %in% gene_chr & x[['X2']] != ''){
    final_list[[x[['X3']]]][x[['X2']], x[['X1']]] <<- 1
  }
}

if(show_name == 1){
  my_show_name = 'T'
}else{
  my_show_name = 'F'
}


if(fourth_column == 1){
  df <- df[order(df$X4), ]
  my_levels <- unique(df$X1)
  df$X1 <- factor(df$X1, levels = my_levels)
}
if(common==1){
  mutation_chr <- names(sort(table(df$X3), decreasing = T))
  mutation_chr <- sort(mutation_chr[mutation_chr != ''])
}else if(common==0){
  aa<-intersect(sort(my_mu),sort(unique(df$X3)))
  bb<-as.character(sort(unique(df$X3)))
  if(identical(aa,bb)){
    mutation_chr <-my_mu
    mutation_chr <- mutation_chr[mutation_chr != '']
  }else{
    mutation_chr <- names(sort(table(df$X3), decreasing = T))
    mutation_chr <- sort(mutation_chr[mutation_chr != ''])
  }
}

mutation_len <- length(mutation_chr)

gene_chr <- gene_chr[gene_chr != '']
gene_len <- length(gene_chr)

if(all_gene ==  0 & gene_len > num_gene){
  gene_len <- num_gene
  gene_chr <- gene_chr[1:num_gene]
}

patient_chr <- unique(df$X1)
patient_len <- length(patient_chr)
pre_matrix <- matrix(0, nrow = gene_len, ncol = patient_len,
                     dimnames = list(gene_chr, patient_chr))
final_list <- vector(mode = 'list', length = mutation_len)
names(final_list) <- mutation_chr
final_list <<- lapply(final_list, function(x) pre_matrix)
df$X1 <- as.character(df$X1)
if(mutation_len > 14){
  other_col <- sample(colours(), mutation_len - 14, replace = F)
  my_col <- c(my_col, other_col)
}

col <- sapply(mutation_chr, get_index, my_col, my_mu)

legend_order <- names(col)
ratio <- 1 / mutation_len
nnn <<- mutation_len
backgr_mutation <- c('background', mutation_chr)
generate_alter_fun <- function(x, col){
  if(x == 'background'){
    eval(parse(text = "function(x, y, w, h) {
               grid.rect(x, y, w-unit(0.5, 'mm'), h-unit(0.5, 'mm'),
               gp = gpar(fill = '#CCCCCC', col = 'NA'))}"))
}else{
  fun_command <- paste0("function(x, y, w, h) {
                        grid.rect(x, y, w-unit(0.5, 'mm'), h*", nnn, "*", ratio, "-unit(0.5, 'mm'),
                        gp = gpar(fill = '", col[x], "', col = 'NA'))}")
  nnn <<- nnn - 1
  eval(parse(text = fun_command))
  }
}
junk <- apply(df, 1, update_list)
alter_fun_str <- lapply(backgr_mutation, generate_alter_fun, col)
names(alter_fun_str) <- backgr_mutation

filename<-strsplit(basename(patient_file),split="[.]")[[1]][1]

if(all_gene ==0){
  out_name <- paste0(paste0(filename,".top",num_gene), '.pdf')
}else if(all_gene ==1){
  out_name <- paste0(paste0(filename,".all"), '.pdf')
}

if(own_gene==0){
  colnames(frequencs)<-c("GeneName","Frequency")
  write.xlsx(frequencs,paste0(filename,".all.frequency.xlsx"))
}else if(own_gene==1){
  colnames(frequencs)<-c("GeneName","Frequency")
  gene_subset<-frequencs[match(gene_chr,frequencs[,1],0L),]
  frequency<-gene_subset[order(gene_subset[,2],decreasing = T),]
  write.xlsx(frequencs,paste0(filename,".all.frequency.xlsx"))
  write.xlsx(frequency,paste0(filename,".genelist.frequency.xlsx"))
  out_name<-paste0(paste0(filename,".genelist"), '.pdf')
}
pdf(file = out_name, height = my_height, width = my_width)

basic_function_string = "oncoPrint(final_list,
alter_fun = alter_fun_str,
col = col,
pct_gp = gpar(fontsize = my_font),
top_annotation_height = unit(top_bar,'mm'),
row_names_gp = gpar(fontsize = my_font),
row_barplot_width = unit(right_bar, 'mm'),
show_column_names = as.logical(my_show_name),
pct_digits = 1,
heatmap_legend_param = list(title = 'Alterations',
title_gp = gpar(fontsize = my_font),
labels_gp = gpar(fontsize = my_font),
labels = legend_order,
grid_height = unit(right_legend, 'mm'),
grid_width = unit(right_legend, 'mm')),
"

last_function_string = "axis_gp = gpar(fontsize = my_font))"

if(row_order == 1){
  to_be_add <- "row_order = NULL,"
  basic_function_string <- paste0(basic_function_string, to_be_add)
}

if(auto_cluster == 0){
  to_be_add <- "column_order = NULL,"
  basic_function_string <- paste0(basic_function_string, to_be_add)
}

if(fourth_column == 0){
  whole_function_string <- paste0(basic_function_string, last_function_string)
}else{
  two_col <- unique(df[c('X1', 'X4')])
  fourth <- two_col$X4
  fourth_group <- unique(fourth)
  fourth_group_len <- length(fourth_group)
  col_group_list <- list(type = NULL)
  col_group_list$type <- col_group[1:fourth_group_len]
  names(col_group_list$type) <- fourth_group
  
  fourth_string = "bottom_annotation = HeatmapAnnotation(df = data.frame(type = fourth), col = col_group_list,
  annotation_legend_param = list(title = 'Groups',
  title_gp = gpar(fontsize = my_font),
  labels_gp = gpar(fontsize = my_font),
  grid_height = unit(bottom_bar, 'mm'),
  grid_width = unit(bottom_bar, 'mm')),
  annotation_height = unit(bottom_bar,'mm')),"
  
  whole_function_string <- paste0(basic_function_string, fourth_string, last_function_string)
}

print(whole_function_string)
eval(parse(text = whole_function_string))
dev.off()


print(paste0("numbers of gene:",gene_len, "; numbers of samples: ",patient_len))
print(paste0("Height of figure:", my_height,"; width of figure: ", my_width))
print(out_name)



