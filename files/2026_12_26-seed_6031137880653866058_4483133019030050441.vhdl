-- Seed: 6031137880653866058,4483133019030050441

entity vel is
  port (qvwqn : inout real_vector(3 to 4));
end vel;

architecture ljj of vel is
  
begin
  -- Single-driven assignments
  qvwqn <= (2#0_0_1.0000#, 3.0_2_0);
end ljj;

entity yew is
  port (tghhzvp : out real);
end yew;

architecture ypyu of yew is
  signal qi : real_vector(3 to 4);
  signal lrdb : real_vector(3 to 4);
  signal sv : real_vector(3 to 4);
begin
  ttzcrfo : entity work.vel
    port map (qvwqn => sv);
  vfxkjrrc : entity work.vel
    port map (qvwqn => lrdb);
  vwrjzizfot : entity work.vel
    port map (qvwqn => qi);
  
  -- Single-driven assignments
  tghhzvp <= 1.3344;
end ypyu;

entity asneo is
  port (vetvqnwd : buffer time);
end asneo;

architecture nh of asneo is
  signal p : real_vector(3 to 4);
  signal cwdoukz : real_vector(3 to 4);
  signal ulvgduiij : real;
begin
  ebmmmx : entity work.yew
    port map (tghhzvp => ulvgduiij);
  xzvvdrirv : entity work.vel
    port map (qvwqn => cwdoukz);
  hsoxzx : entity work.vel
    port map (qvwqn => p);
  
  -- Single-driven assignments
  vetvqnwd <= 2_1 fs;
end nh;



-- Seed after: 8502747874965581763,4483133019030050441
