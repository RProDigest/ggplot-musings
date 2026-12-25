# Run in R 4.1+ with install.packages(c("dplyr", "ggplot2"))
library(dplyr)
library(ggplot2)

# Include 2029 to test the twin of 2027.
is_prime <- function(n) {
  if (n < 2) return(FALSE)
  if (n < 4) return(TRUE)
  all(n %% seq.int(2, floor(sqrt(n))) != 0)
}
numbers <- 1:2029
primes <- numbers[vapply(numbers, is_prime, logical(1))]
years <- tibble(year = primes) |>
  mutate(position = row_number(),
         safe = ((year - 1) / 2) %in% primes,
         super = position %in% primes,
         lower_twin = (year + 2) %in% primes) |>
  filter(year <= 2027)
hits <- years |>
  filter(safe, super, lower_twin) |>
  mutate(gap = year - lag(year))
print(hits)
stopifnot(identical(hits$year, c(5L,11L,59L,179L,2027L)),
          last(hits$gap) == 1848, last(hits$position) == 307)

ink <- "#102639"
teal <- "#006D64"
orange <- "#C44618"
paper <- "#FAF8F1"
muted <- "#5B6F78"

# Use Inter where it is installed; otherwise fall back to the default sans.
font <- if (requireNamespace("systemfonts", quietly=TRUE) &&
            "Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

pos <- function(year) 6 + 88 * (year - 1) / 2026
txt <- function(x,y,label,size,col=ink,bold=FALSE,h=0)
  annotate("text", x=x,y=y,label=label,size=size,colour=col,family=font,
           fontface=if(bold) "bold" else "plain", hjust=h, vjust=0)
line <- function(x,y,x2,y2,col,w=.5)
  annotate("segment",x=x,y=y,xend=x2,yend=y2,colour=col,linewidth=w,
           lineend="square")

left <- pos(hits$year[4])
right <- pos(last(hits$year))
early <- pos(hits$year[1:3])
axis_years <- c(500,1000,1500)  # 2027 labels the right-hand end

p <- ggplot() +
  coord_cartesian(xlim=c(0,100),ylim=c(0,80),expand=FALSE) +
  theme_void() +
  theme(plot.background=element_rect(fill=paper,colour=NA),
        plot.margin=margin(0,0,0,0)) +
  # Header
  txt(6,74.2,"NUMBER THEORY   /   R + TIDYVERSE",5,teal,TRUE) +
  txt(94,74.2,"@RProDigest",5.4,teal,TRUE,1) +
  txt(5.7,63.8,"2027 ends a 1,848-year wait",15,ink,TRUE) +
  txt(6,57,"Only five years from 1 to 2027 pass all three prime tests.",7) +
  # Every prime year, with the qualifying years drawn on top
  geom_segment(data=years,aes(x=pos(year),xend=pos(year),y=37,yend=42),
               colour="#95ACAF",linewidth=.33) +
  line(early,35.8,early,43.2,orange,.5) +
  # The gap: one continuous bracket from 179 to 2027
  line(left,46.5,right,46.5,orange,.8) +
  line(c(left,right),35.8,c(left,right),46.5,orange,.8) +
  txt(left,48,"179",7,orange,TRUE,.5) +
  txt((left+right)/2,48,paste(format(last(hits$gap),big.mark=","),"years"),7,orange,TRUE,.5) +
  txt(94,48,"2027",7,orange,TRUE,1) +
  # Time scale
  line(pos(axis_years),35.8,pos(axis_years),36.6,muted,.4) +
  txt(6,32.6,"5, 11, 59",5.6,orange,TRUE) +
  txt(pos(axis_years),32.6,axis_years,5.2,muted,FALSE,.5) +
  txt(94,28.2,"Each grey tick marks another prime year.",5.2,muted,FALSE,1) +
  line(6,25.6,94,25.6,"#A5B7B6") +
  # The three tests
  txt(6,19.6,"Why 2027 qualifies",7.4,teal,TRUE) +
  txt(6,c(14.2,9.4,4.6),c("Safe prime","Super-prime","Lower twin prime"),6.2,ink,TRUE) +
  txt(35,c(14.2,9.4,4.6),c("2027 = 2 \u00d7 1013 + 1, and 1013 is prime.",
                           "2027 is the 307th prime, and 307 is prime.",
                           "2027 and 2029 are both prime."),6.2)
ggsave("Prime2027.png",p,width=10,height=8,units="in",dpi=240,bg=paper)
