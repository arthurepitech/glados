INTERPRETER = glados-interpreter
COMPILER = glados-compiler
VM = glados-vm

all: $(INTERPRETER) $(COMPILER) $(VM)

$(INTERPRETER):
	stack build --copy-bins --local-bin-path . Glados:glados-interpreter 

$(COMPILER):
	stack build --copy-bins --local-bin-path . Glados:glados-compiler

$(VM):
	stack build --copy-bins --local-bin-path . Glados:glados-vm

test:
	stack test

clean:
	stack clean

fclean: clean
	rm -f $(INTERPRETER)
	rm -f $(COMPILER)
	rm -f $(VM)
	rm -f test/files/*.pyc
	rm -rf .stack-work
	rm -f .glados_history

re: fclean all

lint:
	./lint.sh

.PHONY: all clean fclean re test lint
