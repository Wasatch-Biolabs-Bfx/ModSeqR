# Compare streamed pilot outputs against the existing R archive converter.
# Usage: Rscript validate-stream-archive.R PILOT_TSV_DIRECTORY STREAM_OUTPUT_DIRECTORY REPORT_CSV
# Each pilot TSV has the same basename as its source BAM, with .tsv replacing .bam.
suppressPackageStartupMessages({library(ModSeqR);library(arrow);library(jsonlite)})
a<-commandArgs(TRUE);stopifnot(length(a)==3)
directories<-list.dirs(file.path(a[2],'samples'),recursive=FALSE,full.names=TRUE)
results<-list()
normalize<-function(x){
 x<-x[do.call(order,x[c('read_id','chrom','start','read_position')]),]
 rownames(x)<-NULL
 for(j in names(x))if(inherits(x[[j]],'integer64'))x[[j]]<-as.numeric(x[[j]])
 x
}
for(d in directories){
 done<-jsonlite::fromJSON(file.path(d,'complete.json'))
 sample<-done$settings$sample
 tsv<-file.path(a[1],sub('\\.bam$','.tsv',basename(done$settings$source$path)))
 stopifnot(file.exists(tsv))
 reference<-tempfile('modseqr-stream-reference-')
 make_mod_archive(tsv,sample,reference,short_ids=FALSE,row_group_size=1024,rows_per_file=4096)
 actual<-as.data.frame(arrow::open_dataset(file.path(d,done$files$file),format='parquet'))
 expected<-as.data.frame(arrow::open_dataset(list.files(reference,pattern='\\.ch3$',full.names=TRUE),format='parquet'))
 stopifnot(isTRUE(all.equal(normalize(actual[,names(expected)]),normalize(expected),
                           check.attributes=FALSE,tolerance=0)))
 results[[length(results)+1L]]<-data.frame(group=done$settings$source$group,
                                          rows=nrow(actual),exact_archive_match=TRUE)
 unlink(reference,recursive=TRUE)
}
stopifnot(length(results)>0)
write.csv(do.call(rbind,results),a[3],row.names=FALSE)
print(do.call(rbind,results))
