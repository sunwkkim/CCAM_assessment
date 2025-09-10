def is_season(month, season):
    ''' Determine if month is in season

        Inputs:
            month (int) - array of months
            season (str) - season
        Outputs:
            is_season (bool) - array of whether month is in season
    '''
    if season == 'annual':
        return month > 0
    elif season == 'ndjfma':
        return (month >= 11) | (month <= 4)
    elif season == 'mjjaso':
        return (month >= 5) & (month <= 10)
    elif season == 'djf':
        return (month >= 12) | (month <= 2)
    elif season == 'mam':
        return (month >= 3) & (month <= 5)
    elif season == 'jja':
        return (month >= 6) & (month <= 8)
    elif season == 'son':
        return (month >= 9) & (month <= 11)
    elif season == 'sondjfma':
        return (month >= 9) | (month <= 4)
    elif season == 'summer': # ocean summer
        return (month >= 1) & (month <= 3)
    elif season == 'autumn': # ocean autumn
        return (month >= 4) & (month <= 6)
    elif season == 'winter': # ocean winter
        return (month >= 7) & (month <= 9)
    elif season == 'spring': # ocean spring
        return (month >= 10) & (month <= 12)
    elif season == 'jan':
        return (month == 1)
    elif season == 'feb':
        return (month == 2)
    elif season == 'mar':
        return (month == 3)
    elif season == 'apr':
        return (month == 4)
    elif season == 'may':
        return (month == 5)
    elif season == 'jun':
        return (month == 6)
    elif season == 'jul':
        return (month == 7)
    elif season == 'aug':
        return (month == 8)
    elif season == 'sep':
        return (month == 9)
    elif season == 'oct':
        return (month == 10)
    elif season == 'nov':
        return (month == 11)
    elif season == 'dec':
        return (month == 12)
    else:
        return NotImplementedError()
