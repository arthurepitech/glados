NAME = glados

all:
	stack build --copy-bins --local-bin-path .

clean:
	stack clean

fclean: clean
	rm -f $(NAME)
	rm -rf .stack-work
	

re: fclean all
