\documentclass{article}
\begin{document}
A module written in code blocks keeps its prose and its delimiters as
written, and its code is formatted as a module of its own would be.
\begin{code}
module Loom.Frames (frames, size) where
import Data.List (sort)
\end{code}
Prose between two blocks stays between them, and a block loses the blank
lines at its edges.
\begin{code}

frames :: [Int]
frames = sort [ 3,1 , 2 ]
size = length frames

\end{code}
\end{document}
