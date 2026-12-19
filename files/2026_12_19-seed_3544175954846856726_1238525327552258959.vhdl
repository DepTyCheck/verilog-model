-- Seed: 3544175954846856726,1238525327552258959

entity zjxpf is
  port (pn : inout real; ojs : out real; hr : linkage time);
end zjxpf;

architecture ctbqaut of zjxpf is
  
begin
  -- Single-driven assignments
  ojs <= ojs;
  pn <= ojs;
end ctbqaut;

entity dmtkxnrog is
  port (i : linkage time; kiynrhnt : in real);
end dmtkxnrog;

architecture zmqguyhv of dmtkxnrog is
  signal vj : real;
  signal mznanptyfl : real;
begin
  uymp : entity work.zjxpf
    port map (pn => mznanptyfl, ojs => vj, hr => i);
end zmqguyhv;

entity qkjkhnwltx is
  port (g : inout time; nyiwqwzjb : out integer; bm : in real; rhj : buffer real);
end qkjkhnwltx;

architecture tfsyplxl of qkjkhnwltx is
  signal zoctzfd : real;
begin
  qfdqkb : entity work.zjxpf
    port map (pn => rhj, ojs => zoctzfd, hr => g);
  
  -- Single-driven assignments
  nyiwqwzjb <= 16#C#;
end tfsyplxl;



-- Seed after: 12373504928446475796,1238525327552258959
