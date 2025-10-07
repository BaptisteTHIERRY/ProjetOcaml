# Projet Ocaml

Ce projet a été réalisé durant ma 2ème année de double-licence Mathématiques-Informatique, le but était de créer un jeu en Ocaml ressemblant à un pacman.

Au final, le jeu consiste en un labyrinthe dont le joueur doit sortir avant que l'ennemi ne le rattrape.

Il a fallu implémenter l'[algorithme de fusion aléatoire](https://fr.wikipedia.org/wiki/Modélisation_mathématique_d%27un_labyrinthe) pour créer un labyrinthe aléatoire, la gestion du personnage jouable, un algorithme de _path finding_ pour l'ennemi et il a fallu gérer deux processus : un pour la gestion d'événement pour le joueur et un pour les déplacements de l'ennemi. 