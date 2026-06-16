.PHONY: all test lint clean compile

all: lint test

test:
	eldev test

lint:
	eldev lint

compile:
	eldev compile --warnings-as-errors

clean:
	eldev clean all
