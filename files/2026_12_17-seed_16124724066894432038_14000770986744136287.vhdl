-- Seed: 16124724066894432038,14000770986744136287

entity yuggvppsv is
  port (b : inout time; ultu : in time_vector(2 to 4); hpx : buffer time_vector(0 to 4));
end yuggvppsv;

architecture lwr of yuggvppsv is
  
begin
  -- Single-driven assignments
  b <= 4_2 ns;
  hpx <= hpx;
end lwr;

entity dsr is
  port (ma : out integer_vector(3 downto 2));
end dsr;

architecture yw of dsr is
  signal abwtrvvzp : time_vector(0 to 4);
  signal dlkdtmoyr : time_vector(2 to 4);
  signal paamf : time;
  signal i : time_vector(0 to 4);
  signal t : time;
  signal q : time_vector(0 to 4);
  signal dwpacsjcei : time;
  signal fsvkd : time_vector(0 to 4);
  signal g : time_vector(2 to 4);
  signal v : time;
begin
  lpeawwhuul : entity work.yuggvppsv
    port map (b => v, ultu => g, hpx => fsvkd);
  xe : entity work.yuggvppsv
    port map (b => dwpacsjcei, ultu => g, hpx => q);
  ieihyuv : entity work.yuggvppsv
    port map (b => t, ultu => g, hpx => i);
  orroulolm : entity work.yuggvppsv
    port map (b => paamf, ultu => dlkdtmoyr, hpx => abwtrvvzp);
end yw;



-- Seed after: 2121265250501511795,14000770986744136287
