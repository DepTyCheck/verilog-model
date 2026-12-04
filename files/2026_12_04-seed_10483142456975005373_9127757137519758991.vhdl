-- Seed: 10483142456975005373,9127757137519758991

entity yrbpot is
  port (jv : out real_vector(3 to 1));
end yrbpot;

architecture en of yrbpot is
  
begin
  -- Single-driven assignments
  jv <= (others => 0.0);
end en;



-- Seed after: 8823031678536249159,9127757137519758991
