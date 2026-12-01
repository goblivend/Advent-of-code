sort|uniq -c|sort|cut -sd\  -f8|(tee >(tail -3|paste -sd* ->&3)|head -3|paste -sd* -)3>&1|bc
