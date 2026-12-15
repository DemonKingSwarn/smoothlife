
WIDTH :: 100;
HEIGHT :: 100;

grid : [WIDTH][HEIGHT] float;
grid_diff : [WIDTH][HEIGHT] float;

level : string = " .-=coaA@#";

ra := 21;
alpha := 0.028;
b1 := 0.278;
b2 := 0.365;
d1 := 0.267;
d2 := 0.445;
dt := 0.01;

main :: () {
	init();

	render(grid);

	while true {
		compute_grid_diff();
		print("\n");
		for y: 0..HEIGHT-1 {
			for x: 0..WIDTH-1 {
				grid[x][y] += dt * grid_diff[x][y];
				clamp_man(*grid[x][y], 0, 1);
			}
		}
		render(grid);
	}
}

init :: () {
	random_seed(current_time_consensus().low);

	for y: 0..HEIGHT-1 {
		for x: 0..WIDTH-1 {
			grid[x][y] = random_float();
		}
	}
}

render :: (grid: [WIDTH][HEIGHT]float) {
	for y: 0..HEIGHT-1 {
		for x: 0..WIDTH-1 {
			v := (grid[x][y] + 1.0) / 2.0;
			c := level[cast(int)(v * (level.count - 1))];
			print("%", to_string(*c, 1));
		}
		print("\n");
	}
}

compute_grid_diff :: () {
	cx, cy := 0;
	for cy: 0..HEIGHT-1 {
		for cx: 0..WIDTH-1 {
			m, n, M, N := 0.0;
			ri := ra/3;

			for dy : -(ra - 1)..(ra - 1) {
				for dx : -(ra - 1)..(ra - 1) {
					x := danke(cx + dx, WIDTH);
					y := danke(cy + dy, HEIGHT);
					if (dx*dx + dy*dy) <= ri*ri {
						m += grid[x][y];
						M += 1;
					} else if (dx*dx + dy*dy) <= ra*ra {
						n += grid[x][y];
						N += 1;
					}
				}
			}
			m /= M;
			n /= N;
			q := s(n, m);
			grid_diff[cx][cy] = 2 * q - 1;
		}
	}
}

random_float :: () -> float {
    return cast(float)(random_get() >> 40) * cast(float)(1.0 / 16777216.0);
}

danke :: (a: int, b: int) -> int {
	return (a % b + b) % b;
}

clamp_man :: (x: *float, l: float, h: float) {
	if x.* < l then x.* = l;
	if x.* > h then x.* = h; 
}

sigma1 :: (x: float, a: float) -> float {
	return 1.0 / (1.0 + exp(-(x - a)*4/alpha));
}

sigma2 :: (x: float, a: float, b: float) -> float {
	return sigma1(x, a) * (1 - sigma1(x, b));
}

sigma_m :: (x: float, y: float, m: float) -> float {
	return x * (1 - sigma1(m, 0.5)) + y * sigma1(m, 0.5);
}

s :: (n: float,  m: float) -> float {
	return sigma2(n, sigma_m(b1, d1, m), sigma_m(b2, d2, m));
}



#import "Random";
#import "Basic";
#import "String";
#import "Math";
