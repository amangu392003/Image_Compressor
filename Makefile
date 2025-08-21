##
## EPITECH PROJECT, 2025
## B-FUN-400-BAR-4-1-compressor-oleg.semikopenko
## File description:
## Makefile
##

NAME = imageCompressor

build:
	stack clean
	stack build
	cp $(shell stack path --local-install-root)/bin/$(NAME)-exe ./$(NAME)

all: build

clean:
	stack clean

fclean: clean
	rm -f $(NAME)
	rm -rf .stack-work

test:
	./$(NAME)

re: fclean all

.PHONY: all clean fclean test re
