-- Seed: 7652577977643909176,10066901863146277547

entity q is
  port (ypzdqxlp : inout real);
end q;

architecture yjip of q is
  
begin
  -- Single-driven assignments
  ypzdqxlp <= 16#99.E_1_5#;
end yjip;

entity fmy is
  port (hmodt : out real; raq : out real; gzqtenk : inout real; ftyplxu : out real);
end fmy;

architecture mp of fmy is
  signal x : real;
begin
  tdbes : entity work.q
    port map (ypzdqxlp => x);
  lmbebpcumw : entity work.q
    port map (ypzdqxlp => hmodt);
  
  -- Single-driven assignments
  ftyplxu <= 1.1_3;
  gzqtenk <= x;
end mp;



-- Seed after: 5781215251655577941,10066901863146277547
