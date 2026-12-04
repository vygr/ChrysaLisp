;with gratitude to
;http://www.paulbourke.net/geometry/polygonise/

(import "lib/math/matrix.inc")

;module
(env-push)

(enums +gridcell 0
	(enum p0 p1 p2 p3 p4 p5 p6 p7)
	(enum v0 v1 v2 v3 v4 v5 v6 v7))

(defq +edge_table (shorts
		0x0 0x109 0x203 0x30a 0x406 0x50f 0x605 0x70c
		0x80c 0x905 0xa0f 0xb06 0xc0a 0xd03 0xe09 0xf00
		0x190 0x99 0x393 0x29a 0x596 0x49f 0x795 0x69c
		0x99c 0x895 0xb9f 0xa96 0xd9a 0xc93 0xf99 0xe90
		0x230 0x339 0x33 0x13a 0x636 0x73f 0x435 0x53c
		0xa3c 0xb35 0x83f 0x936 0xe3a 0xf33 0xc39 0xd30
		0x3a0 0x2a9 0x1a3 0xaa 0x7a6 0x6af 0x5a5 0x4ac
		0xbac 0xaa5 0x9af 0x8a6 0xfaa 0xea3 0xda9 0xca0
		0x460 0x569 0x663 0x76a 0x66 0x16f 0x265 0x36c
		0xc6c 0xd65 0xe6f 0xf66 0x86a 0x963 0xa69 0xb60
		0x5f0 0x4f9 0x7f3 0x6fa 0x1f6 0xff 0x3f5 0x2fc
		0xdfc 0xcf5 0xfff 0xef6 0x9fa 0x8f3 0xbf9 0xaf0
		0x650 0x759 0x453 0x55a 0x256 0x35f 0x55 0x15c
		0xe5c 0xf55 0xc5f 0xd56 0xa5a 0xb53 0x859 0x950
		0x7c0 0x6c9 0x5c3 0x4ca 0x3c6 0x2cf 0x1c5 0xcc
		0xfcc 0xec5 0xdcf 0xcc6 0xbca 0xac3 0x9c9 0x8c0
		0x8c0 0x9c9 0xac3 0xbca 0xcc6 0xdcf 0xec5 0xfcc
		0xcc 0x1c5 0x2cf 0x3c6 0x4ca 0x5c3 0x6c9 0x7c0
		0x950 0x859 0xb53 0xa5a 0xd56 0xc5f 0xf55 0xe5c
		0x15c 0x55 0x35f 0x256 0x55a 0x453 0x759 0x650
		0xaf0 0xbf9 0x8f3 0x9fa 0xef6 0xfff 0xcf5 0xdfc
		0x2fc 0x3f5 0xff 0x1f6 0x6fa 0x7f3 0x4f9 0x5f0
		0xb60 0xa69 0x963 0x86a 0xf66 0xe6f 0xd65 0xc6c
		0x36c 0x265 0x16f 0x66 0x76a 0x663 0x569 0x460
		0xca0 0xda9 0xea3 0xfaa 0x8a6 0x9af 0xaa5 0xbac
		0x4ac 0x5a5 0x6af 0x7a6 0xaa 0x1a3 0x2a9 0x3a0
		0xd30 0xc39 0xf33 0xe3a 0x936 0x83f 0xb35 0xa3c
		0x53c 0x435 0x73f 0x636 0x13a 0x33 0x339 0x230
		0xe90 0xf99 0xc93 0xd9a 0xa96 0xb9f 0x895 0x99c
		0x69c 0x795 0x49f 0x596 0x29a 0x393 0x99 0x190
		0xf00 0xe09 0xd03 0xc0a 0xb06 0xa0f 0x905 0x80c
		0x70c 0x605 0x50f 0x406 0x30a 0x203 0x109 0x0)
	;the triangles of each case, three edges each, one after another, and
	;where each case's begin in them, the last the end of the last
	+tri_edges (bytes
		0 8 3 0 1 9 1 8 3 9 8 1 1 2 10 0 8 3 1 2 10 9 2 10
		0 2 9 2 8 3 2 10 8 10 9 8 3 11 2 0 11 2 8 11 0 1 9 0
		2 3 11 1 11 2 1 9 11 9 8 11 3 10 1 11 10 3 0 10 1 0 8 10
		8 11 10 3 9 0 3 11 9 11 10 9 9 8 10 10 8 11 4 7 8 4 3 0
		7 3 4 0 1 9 8 4 7 4 1 9 4 7 1 7 3 1 1 2 10 8 4 7
		3 4 7 3 0 4 1 2 10 9 2 10 9 0 2 8 4 7 2 10 9 2 9 7
		2 7 3 7 9 4 8 4 7 3 11 2 11 4 7 11 2 4 2 0 4 9 0 1
		8 4 7 2 3 11 4 7 11 9 4 11 9 11 2 9 2 1 3 10 1 3 11 10
		7 8 4 1 11 10 1 4 11 1 0 4 7 11 4 4 7 8 9 0 11 9 11 10
		11 0 3 4 7 11 4 11 9 9 11 10 9 5 4 9 5 4 0 8 3 0 5 4
		1 5 0 8 5 4 8 3 5 3 1 5 1 2 10 9 5 4 3 0 8 1 2 10
		4 9 5 5 2 10 5 4 2 4 0 2 2 10 5 3 2 5 3 5 4 3 4 8
		9 5 4 2 3 11 0 11 2 0 8 11 4 9 5 0 5 4 0 1 5 2 3 11
		2 1 5 2 5 8 2 8 11 4 8 5 10 3 11 10 1 3 9 5 4 4 9 5
		0 8 1 8 10 1 8 11 10 5 4 0 5 0 11 5 11 10 11 0 3 5 4 8
		5 8 10 10 8 11 9 7 8 5 7 9 9 3 0 9 5 3 5 7 3 0 7 8
		0 1 7 1 5 7 1 5 3 3 5 7 9 7 8 9 5 7 10 1 2 10 1 2
		9 5 0 5 3 0 5 7 3 8 0 2 8 2 5 8 5 7 10 5 2 2 10 5
		2 5 3 3 5 7 7 9 5 7 8 9 3 11 2 9 5 7 9 7 2 9 2 0
		2 7 11 2 3 11 0 1 8 1 7 8 1 5 7 11 2 1 11 1 7 7 1 5
		9 5 8 8 5 7 10 1 3 10 3 11 5 7 0 5 0 9 7 11 0 1 0 10
		11 10 0 11 10 0 11 0 3 10 5 0 8 0 7 5 7 0 11 10 5 7 11 5
		10 6 5 0 8 3 5 10 6 9 0 1 5 10 6 1 8 3 1 9 8 5 10 6
		1 6 5 2 6 1 1 6 5 1 2 6 3 0 8 9 6 5 9 0 6 0 2 6
		5 9 8 5 8 2 5 2 6 3 2 8 2 3 11 10 6 5 11 0 8 11 2 0
		10 6 5 0 1 9 2 3 11 5 10 6 5 10 6 1 9 2 9 11 2 9 8 11
		6 3 11 6 5 3 5 1 3 0 8 11 0 11 5 0 5 1 5 11 6 3 11 6
		0 3 6 0 6 5 0 5 9 6 5 9 6 9 11 11 9 8 5 10 6 4 7 8
		4 3 0 4 7 3 6 5 10 1 9 0 5 10 6 8 4 7 10 6 5 1 9 7
		1 7 3 7 9 4 6 1 2 6 5 1 4 7 8 1 2 5 5 2 6 3 0 4
		3 4 7 8 4 7 9 0 5 0 6 5 0 2 6 7 3 9 7 9 4 3 2 9
		5 9 6 2 6 9 3 11 2 7 8 4 10 6 5 5 10 6 4 7 2 4 2 0
		2 7 11 0 1 9 4 7 8 2 3 11 5 10 6 9 2 1 9 11 2 9 4 11
		7 11 4 5 10 6 8 4 7 3 11 5 3 5 1 5 11 6 5 1 11 5 11 6
		1 0 11 7 11 4 0 4 11 0 5 9 0 6 5 0 3 6 11 6 3 8 4 7
		6 5 9 6 9 11 4 7 9 7 11 9 10 4 9 6 4 10 4 10 6 4 9 10
		0 8 3 10 0 1 10 6 0 6 4 0 8 3 1 8 1 6 8 6 4 6 1 10
		1 4 9 1 2 4 2 6 4 3 0 8 1 2 9 2 4 9 2 6 4 0 2 4
		4 2 6 8 3 2 8 2 4 4 2 6 10 4 9 10 6 4 11 2 3 0 8 2
		2 8 11 4 9 10 4 10 6 3 11 2 0 1 6 0 6 4 6 1 10 6 4 1
		6 1 10 4 8 1 2 1 11 8 11 1 9 6 4 9 3 6 9 1 3 11 6 3
		8 11 1 8 1 0 11 6 1 9 1 4 6 4 1 3 11 6 3 6 0 0 6 4
		6 4 8 11 6 8 7 10 6 7 8 10 8 9 10 0 7 3 0 10 7 0 9 10
		6 7 10 10 6 7 1 10 7 1 7 8 1 8 0 10 6 7 10 7 1 1 7 3
		1 2 6 1 6 8 1 8 9 8 6 7 2 6 9 2 9 1 6 7 9 0 9 3
		7 3 9 7 8 0 7 0 6 6 0 2 7 3 2 6 7 2 2 3 11 10 6 8
		10 8 9 8 6 7 2 0 7 2 7 11 0 9 7 6 7 10 9 10 7 1 8 0
		1 7 8 1 10 7 6 7 10 2 3 11 11 2 1 11 1 7 10 6 1 6 7 1
		8 9 6 8 6 7 9 1 6 11 6 3 1 3 6 0 9 1 11 6 7 7 8 0
		7 0 6 3 11 0 11 6 0 7 11 6 7 6 11 3 0 8 11 7 6 0 1 9
		11 7 6 8 1 9 8 3 1 11 7 6 10 1 2 6 11 7 1 2 10 3 0 8
		6 11 7 2 9 0 2 10 9 6 11 7 6 11 7 2 10 3 10 8 3 10 9 8
		7 2 3 6 2 7 7 0 8 7 6 0 6 2 0 2 7 6 2 3 7 0 1 9
		1 6 2 1 8 6 1 9 8 8 7 6 10 7 6 10 1 7 1 3 7 10 7 6
		1 7 10 1 8 7 1 0 8 0 3 7 0 7 10 0 10 9 6 10 7 7 6 10
		7 10 8 8 10 9 6 8 4 11 8 6 3 6 11 3 0 6 0 4 6 8 6 11
		8 4 6 9 0 1 9 4 6 9 6 3 9 3 1 11 3 6 6 8 4 6 11 8
		2 10 1 1 2 10 3 0 11 0 6 11 0 4 6 4 11 8 4 6 11 0 2 9
		2 10 9 10 9 3 10 3 2 9 4 3 11 3 6 4 6 3 8 2 3 8 4 2
		4 6 2 0 4 2 4 6 2 1 9 0 2 3 4 2 4 6 4 3 8 1 9 4
		1 4 2 2 4 6 8 1 3 8 6 1 8 4 6 6 10 1 10 1 0 10 0 6
		6 0 4 4 6 3 4 3 8 6 10 3 0 3 9 10 9 3 10 9 4 6 10 4
		4 9 5 7 6 11 0 8 3 4 9 5 11 7 6 5 0 1 5 4 0 7 6 11
		11 7 6 8 3 4 3 5 4 3 1 5 9 5 4 10 1 2 7 6 11 6 11 7
		1 2 10 0 8 3 4 9 5 7 6 11 5 4 10 4 2 10 4 0 2 3 4 8
		3 5 4 3 2 5 10 5 2 11 7 6 7 2 3 7 6 2 5 4 9 9 5 4
		0 8 6 0 6 2 6 8 7 3 6 2 3 7 6 1 5 0 5 4 0 6 2 8
		6 8 7 2 1 8 4 8 5 1 5 8 9 5 4 10 1 6 1 7 6 1 3 7
		1 6 10 1 7 6 1 0 7 8 7 0 9 5 4 4 0 10 4 10 5 0 3 10
		6 10 7 3 7 10 7 6 10 7 10 8 5 4 10 4 8 10 6 9 5 6 11 9
		11 8 9 3 6 11 0 6 3 0 5 6 0 9 5 0 11 8 0 5 11 0 1 5
		5 6 11 6 11 3 6 3 5 5 3 1 1 2 10 9 5 11 9 11 8 11 5 6
		0 11 3 0 6 11 0 9 6 5 6 9 1 2 10 11 8 5 11 5 6 8 0 5
		10 5 2 0 2 5 6 11 3 6 3 5 2 10 3 10 5 3 5 8 9 5 2 8
		5 6 2 3 8 2 9 5 6 9 6 0 0 6 2 1 5 8 1 8 0 5 6 8
		3 8 2 6 2 8 1 5 6 2 1 6 1 3 6 1 6 10 3 8 6 5 6 9
		8 9 6 10 1 0 10 0 6 9 5 0 5 6 0 0 3 8 5 6 10 10 5 6
		11 5 10 7 5 11 11 5 10 11 7 5 8 3 0 5 11 7 5 10 11 1 9 0
		10 7 5 10 11 7 9 8 1 8 3 1 11 1 2 11 7 1 7 5 1 0 8 3
		1 2 7 1 7 5 7 2 11 9 7 5 9 2 7 9 0 2 2 11 7 7 5 2
		7 2 11 5 9 2 3 2 8 9 8 2 2 5 10 2 3 5 3 7 5 8 2 0
		8 5 2 8 7 5 10 2 5 9 0 1 5 10 3 5 3 7 3 10 2 9 8 2
		9 2 1 8 7 2 10 2 5 7 5 2 1 3 5 3 7 5 0 8 7 0 7 1
		1 7 5 9 0 3 9 3 5 5 3 7 9 8 7 5 9 7 5 8 4 5 10 8
		10 11 8 5 0 4 5 11 0 5 10 11 11 3 0 0 1 9 8 4 10 8 10 11
		10 4 5 10 11 4 10 4 5 11 3 4 9 4 1 3 1 4 2 5 1 2 8 5
		2 11 8 4 5 8 0 4 11 0 11 3 4 5 11 2 11 1 5 1 11 0 2 5
		0 5 9 2 11 5 4 5 8 11 8 5 9 4 5 2 11 3 2 5 10 3 5 2
		3 4 5 3 8 4 5 10 2 5 2 4 4 2 0 3 10 2 3 5 10 3 8 5
		4 5 8 0 1 9 5 10 2 5 2 4 1 9 2 9 4 2 8 4 5 8 5 3
		3 5 1 0 4 5 1 0 5 8 4 5 8 5 3 9 0 5 0 3 5 9 4 5
		4 11 7 4 9 11 9 10 11 0 8 3 4 9 7 9 11 7 9 10 11 1 10 11
		1 11 4 1 4 0 7 4 11 3 1 4 3 4 8 1 10 4 7 4 11 10 11 4
		4 11 7 9 11 4 9 2 11 9 1 2 9 7 4 9 11 7 9 1 11 2 11 1
		0 8 3 11 7 4 11 4 2 2 4 0 11 7 4 11 4 2 8 3 4 3 2 4
		2 9 10 2 7 9 2 3 7 7 4 9 9 10 7 9 7 4 10 2 7 8 7 0
		2 0 7 3 7 10 3 10 2 7 4 10 1 10 0 4 0 10 1 10 2 8 7 4
		4 9 1 4 1 7 7 1 3 4 9 1 4 1 7 0 8 1 8 7 1 4 0 3
		7 4 3 4 8 7 9 10 8 10 11 8 3 0 9 3 9 11 11 9 10 0 1 10
		0 10 8 8 10 11 3 1 10 11 3 10 1 2 11 1 11 9 9 11 8 3 0 9
		3 9 11 1 2 9 2 11 9 0 2 11 8 0 11 3 2 11 2 3 8 2 8 10
		10 8 9 9 10 2 0 9 2 2 3 8 2 8 10 0 1 8 1 10 8 1 10 2
		1 3 8 9 1 8 0 9 1 0 3 8)
	+tri_start (shorts
		0 0 3 6 12 15 21 27 36 39 45 51 60 66 75 84
		90 93 99 105 114 120 129 138 150 156 165 174 186 195 207 219
		228 231 237 243 252 258 267 276 288 294 303 312 324 333 345 357
		366 372 381 390 396 405 417 429 438 447 459 471 480 492 507 522
		528 531 537 543 552 558 567 576 588 594 603 612 624 633 645 657
		666 672 681 690 702 711 723 735 750 759 771 783 798 810 825 840
		852 858 867 876 888 897 909 915 924 933 945 957 972 984 999 1008
		1014 1023 1035 1047 1056 1068 1083 1092 1098 1110 1125 1140 1152 1167 1173 1185
		1188 1191 1197 1203 1212 1218 1227 1236 1248 1254 1263 1272 1284 1293 1305 1317
		1326 1332 1341 1350 1362 1371 1383 1395 1410 1419 1425 1437 1446 1458 1467 1482
		1488 1494 1503 1512 1524 1533 1545 1557 1572 1581 1593 1605 1620 1632 1647 1662
		1674 1683 1695 1707 1716 1728 1743 1758 1770 1782 1791 1806 1812 1827 1839 1845
		1848 1854 1863 1872 1884 1893 1905 1917 1932 1941 1953 1965 1980 1986 1995 2004
		2010 2019 2031 2043 2058 2070 2085 2100 2106 2118 2127 2142 2154 2163 2169 2181
		2184 2193 2205 2217 2232 2244 2259 2268 2280 2292 2307 2322 2328 2337 2349 2355
		2358 2364 2373 2382 2388 2397 2409 2415 2418 2427 2433 2445 2448 2454 2457 2460
		2460))

;linearly interpolate the position where an isosurface cuts
;an edge between two vertices, each with their own scalar value

;how near the isolevel is near enough
(defq +surface_epsilon (n2d 0.0001))

(defun vertex-interp (isolevel p1 p2 valp1 valp2)
	; (vertex-interp isolevel p1 p2 valp1 valp2) -> p
	(cond
		((< (abs (- isolevel valp1)) +surface_epsilon) p1)
		((< (abs (- isolevel valp2)) +surface_epsilon) p2)
		((< (abs (- valp1 valp2)) +surface_epsilon) p1)
		(:t (vector-add p1 (vector-scale (vector-sub p2 p1 +doubles_tmp3)
					(/ (- isolevel valp1) (- valp2 valp1)) +doubles_tmp3)))))

;given a grid cell and an isolevel, calculate the triangular
;facets required to represent the isosurface through the cell.
;return the list of triangular facets, at most 5 triangular facets.
;an empty list will be returned if the grid cell is either totally above
;or totally below the isolevel.

(defun iso-surface (grid isolevel)
	; (iso-surface grid isolevel) -> tris
	;determine the index into the edge table which
	;tells us which vertices are inside the surface
	(defq cubeindex (+
			(if (<= (elem-get grid +gridcell_v0) isolevel) 1 0)
			(if (<= (elem-get grid +gridcell_v1) isolevel) 2 0)
			(if (<= (elem-get grid +gridcell_v2) isolevel) 4 0)
			(if (<= (elem-get grid +gridcell_v3) isolevel) 8 0)
			(if (<= (elem-get grid +gridcell_v4) isolevel) 16 0)
			(if (<= (elem-get grid +gridcell_v5) isolevel) 32 0)
			(if (<= (elem-get grid +gridcell_v6) isolevel) 64 0)
			(if (<= (elem-get grid +gridcell_v7) isolevel) 128 0)))
	(cond
		((= (defq cube (elem-get +edge_table cubeindex)) 0)
			;cube is entirely in/out of the surface
			'())
		(:t ;find the vertices where the surface intersects the cube
			(defq vertlist (list
					(if (bits? cube 1) (vertex-interp isolevel (elem-get grid +gridcell_p0) (elem-get grid +gridcell_p1) (elem-get grid +gridcell_v0) (elem-get grid +gridcell_v1)) :nil)
					(if (bits? cube 2) (vertex-interp isolevel (elem-get grid +gridcell_p1) (elem-get grid +gridcell_p2) (elem-get grid +gridcell_v1) (elem-get grid +gridcell_v2)) :nil)
					(if (bits? cube 4) (vertex-interp isolevel (elem-get grid +gridcell_p2) (elem-get grid +gridcell_p3) (elem-get grid +gridcell_v2) (elem-get grid +gridcell_v3)) :nil)
					(if (bits? cube 8) (vertex-interp isolevel (elem-get grid +gridcell_p3) (elem-get grid +gridcell_p0) (elem-get grid +gridcell_v3) (elem-get grid +gridcell_v0)) :nil)
					(if (bits? cube 16) (vertex-interp isolevel (elem-get grid +gridcell_p4) (elem-get grid +gridcell_p5) (elem-get grid +gridcell_v4) (elem-get grid +gridcell_v5)) :nil)
					(if (bits? cube 32) (vertex-interp isolevel (elem-get grid +gridcell_p5) (elem-get grid +gridcell_p6) (elem-get grid +gridcell_v5) (elem-get grid +gridcell_v6)) :nil)
					(if (bits? cube 64) (vertex-interp isolevel (elem-get grid +gridcell_p6) (elem-get grid +gridcell_p7) (elem-get grid +gridcell_v6) (elem-get grid +gridcell_v7)) :nil)
					(if (bits? cube 128) (vertex-interp isolevel (elem-get grid +gridcell_p7) (elem-get grid +gridcell_p4) (elem-get grid +gridcell_v7) (elem-get grid +gridcell_v4)) :nil)
					(if (bits? cube 256) (vertex-interp isolevel (elem-get grid +gridcell_p0) (elem-get grid +gridcell_p4) (elem-get grid +gridcell_v0) (elem-get grid +gridcell_v4)) :nil)
					(if (bits? cube 512) (vertex-interp isolevel (elem-get grid +gridcell_p1) (elem-get grid +gridcell_p5) (elem-get grid +gridcell_v1) (elem-get grid +gridcell_v5)) :nil)
					(if (bits? cube 1024) (vertex-interp isolevel (elem-get grid +gridcell_p2) (elem-get grid +gridcell_p6) (elem-get grid +gridcell_v2) (elem-get grid +gridcell_v6)) :nil)
					(if (bits? cube 2048) (vertex-interp isolevel (elem-get grid +gridcell_p3) (elem-get grid +gridcell_p7) (elem-get grid +gridcell_v3) (elem-get grid +gridcell_v7)) :nil)))
			;return the triangles, three edges each of the case's span of them
			(defq te (elem-get +tri_start cubeindex) te_end (elem-get +tri_start (inc cubeindex)) out (list))
			(while (< te te_end)
				(push out (list (elem-get vertlist (elem-get +tri_edges te))
					(elem-get vertlist (elem-get +tri_edges (inc te)))
					(elem-get vertlist (elem-get +tri_edges (+ te 2)))))
				(setq te (+ te 3)))
			out)))

(defclass Iso (width height depth) :nil
	; (Iso) -> iso
	(def this :width width :height height :depth depth
		:center (vector-scale (Vec3-d (n2d (dec width)) (n2d (dec height)) (n2d (dec depth))) +double_1/2)
		:scale (vector-div (Vec3-d +double_2 +double_2 +double_2) (Vec3-d (n2d width) (n2d height) (n2d depth))))

	(defabstractmethod :get_scalar (this x y z))
	; (. iso :get_scalar x y z) -> scalar

	(defmethod :get_metrics ()
		; (. iso :get_metrics) -> (width height depth)
		(list (get :width this) (get :height this) (get :depth this))))

(defclass Iso-sphere (width height depth) (Iso width height depth)
	; (Iso-sphere width height depth) -> iso

	(defmethod :get_scalar (x y z)
		; (. iso :get_scalar x y z) -> scalar
		(raise :center :scale)
		(vector-length (vector-mul (vector-sub
					(Vec3-d (n2d x) (n2d y) (n2d z)) center +doubles_tmp3) scale +doubles_tmp3))))

(defclass Iso-cube (width height depth) (Iso width height depth)
	; (Iso-cube width height depth) -> iso

	(defmethod :get_scalar (x y z)
		; (. iso :get_scalar x y z) -> scalar
		(raise :center :scale)
		(reduce max (vector-abs (vector-mul (vector-sub
						(Vec3-d (n2d x) (n2d y) (n2d z)) center +doubles_tmp3) scale +doubles_tmp3) +doubles_tmp3))))

(defclass Iso-tetra (width height depth) (Iso width height depth)
	; (Iso-tetra width height depth) -> iso

	(defmethod :get_scalar (x y z)
		; (. iso :get_scalar x y z) -> scalar
		(raise :center :scale)
		(vector-sum (vector-abs (vector-mul (vector-sub
						(Vec3-d (n2d x) (n2d y) (n2d z)) center +doubles_tmp3) scale +doubles_tmp3) +doubles_tmp3))))

(defclass Iso-capsule (width height depth) (Iso width height depth)
	; (Iso-capsule width height depth) -> iso

	(defmethod :get_scalar (x y z)
		; (. iso :get_scalar x y z) -> scalar
		(raise :center :scale)
		(vector-dist-to-line (vector-mul (vector-sub
					(Vec3-d (n2d x) (n2d y) (n2d z)) center +doubles_tmp3) scale +doubles_tmp3)
			(const (Vec3-d (n2d -0.5) (n2d 0.0) (n2d 0.0)))
			(const (Vec3-d (n2d 0.5) (n2d 0.0) (n2d 0.0))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fields of shapes. A shape is a field in the cube -1 to 1, a near distance
; to its surface, less than 0 inside, made a mesh by (Mesh-iso) at 0. Its
; parts are run together by (iso-smooth-min), so a dome grows out of a hull
; and does not sit on it; a shape made at random is of (iso-picks) of a
; seed, the same on every node; lib/mesh/rock.inc is a rock.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the range of (iso-rnd)
(defq +iso_rnd_range (n2d 8388608))

(defclass Iso-field (size) (Iso size size size)
	; (Iso-field size) -> iso
	;a field of size cubed samples, each the place it is at in the cube -1
	;to 1, which the field of a shape is had of, (:field x y z)
	(defq k (/ +double_2 (n2d size)) c (* (n2d (dec size)) +double_1/2))
	(def this :points (map! (# (* (- (n2d (!)) c) k)) '() 0 size))

	(defabstractmethod :field (this x y z))
	; (. iso :field x y z) -> double

	(defmethod :get_scalar (x y z)
		; (. iso :get_scalar x y z) -> scalar
		(raise :points)
		(. this :field (elem-get points x) (elem-get points y) (elem-get points z))))

(defun iso-len2 (a b)
	; (iso-len2 a b) -> double
	(sqrt (+ (* a a) (* b b))))

(defun iso-len3 (a b c)
	; (iso-len3 a b c) -> double
	(sqrt (+ (* a a) (* b b) (* c c))))

(defun iso-smooth-min (a b k)
	; (iso-smooth-min a b k) -> double
	;the least of two distances, a and b, blended over k where they meet
	(defq h (max +double_0 (min +double_1 (+ +double_1/2 (/ (* +double_1/2 (- b a)) k)))))
	(- (+ b (* (- a b) h)) (* k h (- +double_1 h))))

(defun iso-segment (x y z ax ay az bx by bz)
	; (iso-segment x y z ax ay az bx by bz) -> double
	;how far a place is from the line from a to b
	(defq ux (- bx ax) uy (- by ay) uz (- bz az) px (- x ax) py (- y ay) pz (- z az)
		t (max +double_0 (min +double_1 (/ (+ (* px ux) (* py uy) (* pz uz)) (+ (* ux ux) (* uy uy) (* uz uz))))))
	(iso-len3 (- px (* ux t)) (- py (* uy t)) (- pz (* uz t))))

(defun iso-rnd (state)
	; (iso-rnd state) -> (number state)
	;a number from 0 to 1 of a state, and the next state: the same numbers
	;of the same seed, every time and on every node
	(setq state (logand (+ (* state 1103515245) 12345) 0x7fffffff))
	(list (/ (n2d (>> state 8)) +iso_rnd_range) state))

(defun iso-picks (seed n)
	; (iso-picks seed n) -> (number ...)
	;n numbers from 0 to 1 of a seed, (iso-rnd)
	(defq state seed)
	(map! (lambda () (bind '(r s) (iso-rnd state)) (setq state s) r) '() 0 n))

(defun iso-way (a b &optional r)
	; (iso-way a b [r]) -> (x y z)
	;a way out of two numbers from 0 to 1, of length 1, or r
	(defq a (* a +double_2pi) b (- (* b +double_2) +double_1) c (sqrt (- +double_1 (* b b))))
	(if r (list (* r c (cos a)) (* r b) (* r c (sin a)))
		(list (* c (cos a)) b (* c (sin a)))))

;module
(export-symbols '(iso-surface +edge_table +tri_edges +tri_start
	iso-len2 iso-len3 iso-smooth-min iso-segment iso-rnd iso-picks iso-way))
(export-classes '(Iso Iso-sphere Iso-tetra Iso-capsule Iso-cube Iso-field))
(env-pop)
