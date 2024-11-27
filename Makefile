NAME = glados

all:
	stack build --copy-bins --local-bin-path .

clean:
	stack clean

fclean: clean
	rm -f $(NAME)
	rm -f src/Main
	rm -rf .stack-work
	rm -rf docs
	rm -f Glados

re: fclean all
