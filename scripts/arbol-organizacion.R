pacman::p_load(fs, here)

# Árbol completo del proyecto
fs::dir_tree(here::here())

# Árbol de una carpeta específica (tu caso)
fs::dir_tree(here::here("ARD", "CAV 2023-2024", "Adelia_2324"))

# Limitar profundidad (p. ej., 2 niveles)
fs::dir_tree(here::here(), recurse = 0)

# Incluir/ocultar archivos ocultos (dotfiles)
fs::dir_tree(here::here())
