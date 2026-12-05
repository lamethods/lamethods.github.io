cd book1
quarto render .
cd ../book2
quarto render .
cd ..
quarto render index.qmd
sh add-dynalytics-ga.sh
